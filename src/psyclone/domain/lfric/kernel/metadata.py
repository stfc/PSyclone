# -----------------------------------------------------------------------------
# SPDX-FileCopyrightText: Copyright (c) 2026 Science and Technology
#                         Facilities Council
# SPDX-License-Identifier: BSD-3-Clause
# See the full LICENSE file in the project root for details.
# -----------------------------------------------------------------------------

"""
The LFRic kernel metadata is stored with the following immutable nested
dataclasses, built from language-level PSyIR:

.. code-block:: text

    LFRicKernelMetadata:
        name: str
        operates_on: str | None
        shapes: tuple[str, ...]
        evaluator_targets: tuple[str, ...]
        meta_args: tuple[LFRicArgumentMetadata, ...], each entry is one of:
            ScalarArgMetadata:
                datatype: str
                access: str
            ScalarArrayArgMetadata:
                datatype: str
                access: str
                array_ndims: int
            FieldArgMetadata:
                datatype: str
                access: str
                function_space: str
                stencil: str | None
                nlayers: str | None
                ndata: str | None
            FieldVectorArgMetadata:
                datatype: str
                access: str
                function_space: str
                vector_length: str
                stencil: str | None
                nlayers: str | None
                ndata: str | None
            InterGridArgMetadata:
                datatype: str
                access: str
                function_space: str
                mesh_arg: str
                stencil: str | None
                nlayers: str | None
                ndata: str | None
            InterGridVectorArgMetadata:
                datatype: str
                access: str
                function_space: str
                mesh_arg: str
                vector_length: str
                stencil: str | None
                nlayers: str | None
                ndata: str | None
            OperatorArgMetadata:
                datatype: str
                access: str
                function_space_to: str
                function_space_from: str
            ColumnwiseOperatorArgMetadata:
                datatype: str
                access: str
                function_space_to: str
                function_space_from: str
        meta_funcs: tuple[MetaFuncsArgMetadata:
            function_space: str
            basis_function: bool
            diff_basis_function: bool
        , ...]
        meta_ref_element: tuple[MetaRefElementArgMetadata:
            reference_element: str
        , ...]
        meta_mesh: tuple[MetaMeshArgMetadata:
            mesh: str
        , ...]
        procedure_name: str | None

"""

from __future__ import annotations

from abc import ABC, abstractmethod
from collections.abc import Iterator
from contextlib import contextmanager
from contextvars import ContextVar
from dataclasses import dataclass, field
from typing import TYPE_CHECKING, ClassVar

from psyclone.domain.common.kernel.metadata import KernelMetadata
from psyclone.domain.lfric.lfric_constants import LFRicConstants
from psyclone.errors import InternalError
from psyclone.parse.utils import ParseError
from psyclone.psyir.nodes import (
    ArrayConstructor,
    BinaryOperation,
    Call,
    Literal,
    Node,
    Reference,
)
from psyclone.psyir.symbols import (
    DataTypeSymbol,
    ScalarType,
    SymbolTable,
)

if TYPE_CHECKING:
    from psyclone.core import AccessType


_DEFER_ADJOINT_ACCESS_VALIDATION: ContextVar[bool] = ContextVar(
    "defer_adjoint_access_validation", default=False)


@contextmanager
def defer_adjoint_access_validation() -> Iterator[None]:
    """Allow PSyAD to represent accesses that need manual implementation.

    Only the restrictions on writable stencil fields and user-kernel scalar
    writes are deferred. All other metadata validation remains active.
    Use this scope when replacing already parsed metadata for an adjoint,
    not when parsing input kernels. The resulting metadata can be emitted
    for manual editing but may not be usable by LFRic code generation.

    :returns: a context manager that restores validation on exit, including
        exceptional exits. Nested scopes and concurrent contexts are isolated.
    """
    token = _DEFER_ADJOINT_ACCESS_VALIDATION.set(True)
    try:
        yield
    finally:
        _DEFER_ADJOINT_ACCESS_VALIDATION.reset(token)


class LFRicArgumentMetadata(ABC):
    """Common interface and parsing factory for LFRic argument metadata."""

    access: str

    @property
    def access_type(self) -> AccessType:
        """:returns: the access type for this argument."""
        return LFRicConstants().ACCESS_MAPPING[self.access]

    @abstractmethod
    def fortran_string(self) -> str:
        """:returns: this argument as a Fortran metadata string."""

    @classmethod
    def create_from_psyir(
        cls, node: Node,
    ) -> LFRicArgumentMetadata:
        """Convert one PSyIR ``arg_type`` constructor into argument metadata.
        This abstract implementation behaves as a factory, it will first perform common
        validation and figure out the subtype, then it will dispatch the
        subtype `create_from_psyir` for argument type-specific validations.

        :param node: the ``arg_type`` constructor to convert.

        :returns: the metadata for the argument.

        :raises ParseError: if the constructor structure is invalid.
        :raises NotImplementedError: if it specifies a fixed stencil extent.
        :raises ValueError: if a scalar-array dimension is not an integer.
        """
        # The dispatch covers all supported argument forms.
        # pylint: disable=too-many-branches
        if not isinstance(node, Call):
            raise ParseError(
                f"Expected a metadata constructor but found "
                f"'{type(node).__name__}'"
                f" in '{node.debug_string()}'."
            )
        if node.routine.symbol.name.lower() != "arg_type":
            raise ParseError(
                f"Each meta_args entry must use the arg_type constructor."
                f" Found: '{node.debug_string()}'."
            )
        arguments = tuple(node.arguments)
        names = tuple(node.argument_names)
        if len(arguments) < 3:
            raise ParseError(
                f"Each arg_type constructor must have at least three "
                f"arguments but found {len(arguments)} in "
                f"'{node.debug_string()}'."
            )
        if len(arguments) > 7:
            raise ParseError(
                f"each 'meta_arg' entry must have at most 7 arguments."
                f" Found: '{node.debug_string()}'."
            )
        label_node = arguments[0]
        is_vector = isinstance(label_node, BinaryOperation)
        if is_vector:
            if label_node.operator != BinaryOperation.Operator.MUL:
                raise ParseError(
                    f"Field vectors must use multiplication syntax "
                    f"'gh_field*n'."
                    f" Found: '{node.debug_string()}'.")
            label = KernelMetadata.get_value(label_node.children[0])
        else:
            label = KernelMetadata.get_value(label_node)
        if is_vector and label != "gh_field":
            raise ParseError(
                f"Vector notation is only supported for 'gh_field' metadata "
                f"but found '{label}'"
                f" in '{node.debug_string()}'.")
        named = {
            name.lower(): argument
            for name, argument in zip(names, arguments)
            if name is not None
        }
        unexpected_names = set(named) - {"mesh_arg", "ndata", "nlayers"}
        if unexpected_names:
            raise ParseError(
                f"Unexpected named arg_type metadata argument(s): "
                f"{sorted(unexpected_names)}."
                f" Found: '{node.debug_string()}'.")
        if label == "gh_field":
            if "mesh_arg" in named:
                metadata_type = (InterGridVectorArgMetadata if is_vector
                                 else InterGridArgMetadata)
            else:
                metadata_type = (FieldVectorArgMetadata if is_vector
                                 else FieldArgMetadata)
        else:
            metadata_type = {
                "gh_scalar": ScalarArgMetadata,
                "gh_scalar_array": ScalarArrayArgMetadata,
                "gh_operator": OperatorArgMetadata,
                "gh_columnwise_operator": ColumnwiseOperatorArgMetadata,
            }.get(label)
            if metadata_type is None:
                const = LFRicConstants()
                raise ParseError(
                    f"The first argument of arg_type must be one of "
                    f"{const.VALID_ARG_TYPE_NAMES}, but found '{label}'"
                    f" in '{node.debug_string()}'.")
        return metadata_type.create_from_psyir(node)


@dataclass(frozen=True)
class _FieldArgMetadataBase(LFRicArgumentMetadata):
    """Common fields and behaviour of all field metadata variants.

    :param datatype: the data type of the argument.
    :param access: the access mode of the argument.
    :param function_space: the function space on which the field is defined.
    :param stencil: the stencil shape, if the field uses a stencil.
    :param nlayers: the number of vertical layers or its symbolic name.
    :param ndata: the number of data values per degree of freedom or its
        symbolic name.

    :raises TypeError: if a value has the wrong type.
    :raises ValueError: if a value is invalid.
    :raises ParseError: if a stencilled field is not read-only.
    """

    datatype: str
    access: str
    function_space: str
    # The optional fields are keyword-only so that subclasses can add required
    # positional fields without violating dataclass argument ordering.
    stencil: str | None = field(default=None, kw_only=True)
    nlayers: str | None = field(default="", kw_only=True)
    ndata: str | None = field(default="1", kw_only=True)
    label: ClassVar[str] = "gh_field"

    @classmethod
    def create_from_psyir(cls, node: Call) -> _FieldArgMetadataBase:
        """Parse the shared field grammar and subclass-specific values.

        :param node: the ``arg_type`` constructor validated by
            LFRicArgumentMetadata.

        :returns: the concrete field metadata.

        :raises ParseError: if the argument values or structure are invalid.
        :raises ValueError: if a field metadata value is invalid.
        :raises NotImplementedError: for fixed stencil extents.
        """
        arguments = tuple(node.arguments)
        names = tuple(node.argument_names)
        positional_args = [
            argument
            for name, argument in zip(names, arguments)
            if name is None
        ]
        named_args = {name.lower(): argument
                      for name, argument in zip(names, arguments)
                      if name is not None}
        stencil = None
        if len(positional_args) > 4:
            if len(positional_args) > 5:
                raise ParseError(
                    f"Field metadata accepts at most 5 positional arguments "
                    f"but found {len(positional_args)} in "
                    f"'{node.debug_string()}'.")
            stencil_node = positional_args[4]
            if (not isinstance(stencil_node, Call) or
                    stencil_node.routine.symbol.name.lower() != "stencil"):
                raise ParseError(
                    f"Expected stencil(type[, extent]) as argument 5 of "
                    f"arg_type but found '{stencil_node.debug_string()}' "
                    f"in '{node.debug_string()}'.")
            if len(stencil_node.arguments) not in (1, 2):
                raise ParseError(
                    f"Expected stencil(type[, extent]) with 1 or 2 arguments "
                    f"but found {len(stencil_node.arguments)} in "
                    f"'{node.debug_string()}'.")
            stencil_type = stencil_node.arguments[0]
            valid_types = LFRicConstants().VALID_STENCIL_TYPES
            try:
                stencil = KernelMetadata.get_label(
                    KernelMetadata.get_value(stencil_type), "stencil type",
                    valid_types)
            except (ParseError, ValueError) as err:
                raise ParseError(
                    f"Expected a stencil type name from {valid_types} but "
                    f"found '{stencil_type.debug_string()}' in "
                    f"'{node.debug_string()}'.") from err
            if len(stencil_node.arguments) == 2:
                extent = stencil_node.arguments[1]
                if (not isinstance(extent, Literal) or
                        extent.datatype.intrinsic !=
                        ScalarType.Intrinsic.INTEGER or
                        not extent.value.isdecimal() or int(extent.value) < 1):
                    raise ParseError(
                        f"Stencil extent must be a positive integer literal "
                        f"but found '{extent.debug_string()}' in "
                        f"'{node.debug_string()}'.")
                raise NotImplementedError(
                    f"Kernels with fixed stencil extents are not currently "
                    f"supported. Found extent {extent.value} in "
                    f"'{node.debug_string()}'.")
        nlayers = (KernelMetadata.get_value(named_args["nlayers"])
           if "nlayers" in named_args else "")
        ndata = (KernelMetadata.get_value(named_args["ndata"])
         if "ndata" in named_args else "1")

        if len(positional_args) < 4:
            raise ParseError(
                f"Field metadata requires at least 4 positional arguments. "
                f"Expected a function space as argument 4 but found only "
                f"{len(positional_args)} positional arguments in "
                f"'{node.debug_string()}'.")
        try:
            return cls(
                datatype=KernelMetadata.get_value(arguments[1]),
                access=KernelMetadata.get_value(arguments[2]),
                function_space=KernelMetadata.get_value(positional_args[3]),
                stencil=stencil, nlayers=nlayers, ndata=ndata,
                **cls._parse_field_options(node, named_args))
        except ValueError as err:
            raise ValueError(
                f"Invalid field metadata in '{node.debug_string()}'. "
                f"{err}") from err

    @classmethod
    def _parse_field_options(cls, node: Call, named: dict) -> dict:
        """Extract options specific to a field variant.

        :param node: the validated ``arg_type`` constructor.
        :param named: the named constructor arguments.

        :returns: additional arguments for the metadata constructor.
        """
        # The base field has no variant-specific options.
        # pylint: disable=unused-argument
        return {}

    def __post_init__(self) -> None:
        const = LFRicConstants()
        object.__setattr__(
            self,
            "datatype",
            KernelMetadata.get_label(
                self.datatype,
                "field datatype descriptor (argument 2 of arg_type)",
                const.VALID_FIELD_DATA_TYPES,
            ),
        )
        object.__setattr__(
            self,
            "access",
            KernelMetadata.get_label(
                self.access,
                "field access descriptor (argument 3 of arg_type)",
                const.VALID_FIELD_ACCESS_TYPES,
            ),
        )
        object.__setattr__(
            self,
            "function_space",
            KernelMetadata.get_label(
                self.function_space,
                "field function space (argument 4 of arg_type)",
                const.VALID_FUNCTION_SPACE_NAMES,
            ),
        )
        if self.stencil is not None:
            object.__setattr__(
                self,
                "stencil",
                KernelMetadata.get_label(
                    self.stencil,
                    "stencil type",
                    const.VALID_STENCIL_TYPES,
                ),
            )
        if (self.stencil is not None and self.access != "gh_read"
                and not _DEFER_ADJOINT_ACCESS_VALIDATION.get()):
            raise ParseError(
                f"In the LFRic API a field with a stencil access must be "
                f"read-only ('gh_read'), but found "
                f"'{self.access}'"
                f" in '{self.fortran_string()}'.")
        object.__setattr__(
            self,
            "nlayers",
            "" if self.nlayers in (None, "") else KernelMetadata.get_label(
                self.nlayers, "nlayers", allow_positive_integer=True),
        )
        object.__setattr__(
            self,
            "ndata",
            KernelMetadata.get_label(
                "1" if self.ndata is None else self.ndata, "ndata",
                allow_positive_integer=True),
        )

    def validate_access(self, operates_on: str) -> None:
        """Validate field access against the kernel iteration space.

        :param operates_on: the normalised kernel iteration space.

        :raises ParseError: if the access is invalid for this iteration space.
        """
        const = LFRicConstants()
        discontinuous = self.function_space in const.VALID_DISCONTINUOUS_NAMES
        if operates_on == "dof" or discontinuous:
            valid_accesses = ("gh_read", "gh_write", "gh_readwrite")
        else:
            valid_accesses = ("gh_read", "gh_write", "gh_inc",
                              "gh_readinc")
        if self.access not in valid_accesses:
            space_type = "discontinuous" if discontinuous else "continuous"
            raise ParseError(
                f"For a kernel operating on '{operates_on}', fields on "
                f"function space '{self.function_space}' (treated as "
                f"{space_type}) must have one of the following accesses "
                f"{list(valid_accesses)} but found "
                f"'{self.access}'"
                f" in '{self.fortran_string()}'.")

    def _validate_read_only_space(self) -> None:
        """Reject writes to intrinsically read-only function spaces.

        Ordinary fields and vectors call this after normalisation;
        inter-grid fields retain their existing validation rules.

        :raises ParseError: if this field writes to a read-only space.
        """
        if (self.access != "gh_read" and self.function_space in
                LFRicConstants().READ_ONLY_FUNCTION_SPACES):
            raise ParseError(
                f"{self.fortran_string()} specifies writing to the read-only "
                f"function space '{self.function_space}'.")

    def fortran_string(self) -> str:
        """
        :returns: this descriptor as Fortran constructor syntax.
        """
        label = self.label
        vector_length = getattr(self, "vector_length", None)
        if vector_length is not None:
            label += f"*{vector_length}"
        result = (
            f"arg_type({label}, {self.datatype}, {self.access}, "
            f"{self.function_space}"
        )
        if self.stencil:
            result += f", stencil({self.stencil})"
        if self.nlayers:
            result += f", nlayers='{self.nlayers}'"
        if self.ndata != "1":
            result += f", ndata='{self.ndata}'"
        mesh_arg = getattr(self, "mesh_arg", None)
        if mesh_arg is not None:
            result += f", mesh_arg={mesh_arg}"
        return result + ")"


@dataclass(frozen=True)
class ScalarArgMetadata(LFRicArgumentMetadata):
    """Metadata for a scalar kernel argument.

    :param datatype: the data type of the argument.
    :param access: the access mode of the argument.

    :raises TypeError: if a value has the wrong type.
    :raises ValueError: if a value is invalid.
    """

    datatype: str
    access: str
    label: ClassVar[str] = "gh_scalar"

    @classmethod
    def create_from_psyir(cls, node: Call) -> ScalarArgMetadata:
        """Parse a scalar constructor.

        :param node: the ``arg_type`` constructor validated by
            LFRicArgumentMetadata.

        :returns: the concrete argument metadata.

        :raises ParseError: if the argument count is wrong or an argument
            is neither a name nor a literal.
        :raises ValueError: if the scalar datatype or access is invalid.
        """
        arguments = tuple(node.arguments)
        if len(arguments) != 3:
            raise ParseError(
                f"Scalar metadata must have three arguments but found "
                f"{len(arguments)} in '{node.debug_string()}'.")
        try:
            return cls(
                KernelMetadata.get_value(arguments[1]),
                KernelMetadata.get_value(arguments[2]))
        except ValueError as err:
            raise ValueError(
                f"Invalid scalar metadata in '{node.debug_string()}'. "
                f"{err}") from err

    def __post_init__(self) -> None:
        const = LFRicConstants()
        object.__setattr__(
            self,
            "datatype",
            KernelMetadata.get_label(
                self.datatype,
                "scalar datatype descriptor (argument 2 of arg_type)",
                const.VALID_SCALAR_DATA_TYPES,
            ),
        )
        object.__setattr__(
            self,
            "access",
            KernelMetadata.get_label(
                self.access,
                "scalar access descriptor (argument 3 of arg_type)",
                const.VALID_SCALAR_ACCESS_TYPES,
            ),
        )
        if self.access == "gh_reduction" and self.datatype != "gh_real":
            raise ValueError(
                f"Reduction access 'gh_reduction' requires a real scalar "
                f"('gh_real') but found '{self.datatype}'."
            )

    def fortran_string(self) -> str:
        """
        :returns: this descriptor as Fortran constructor syntax.
        """
        return f"arg_type({self.label}, {self.datatype}, {self.access})"


@dataclass(frozen=True)
class ScalarArrayArgMetadata(LFRicArgumentMetadata):
    """Metadata for a scalar-array kernel argument.

    :param datatype: the data type of the argument.
    :param access: the access mode of the argument.
    :param array_ndims: the number of array dimensions.

    :raises TypeError: if a value has the wrong type.
    :raises ValueError: if a value is invalid.
    """

    datatype: str
    access: str
    array_ndims: int
    label: ClassVar[str] = "gh_scalar_array"

    @classmethod
    def create_from_psyir(cls, node: Call) -> ScalarArrayArgMetadata:
        """Parse a scalar-array constructor.

        :param node: the ``arg_type`` constructor validated by
            LFRicArgumentMetadata.

        :returns: the concrete argument metadata.

        :raises ParseError: if the argument values or structure are invalid.
        :raises ValueError: if the array dimension is not an integer.
        """
        arguments = tuple(node.arguments)
        if len(arguments) != 4:
            raise ParseError(f"Scalar-array metadata must have four arguments."
                             f" Found: '{node.debug_string()}'.")
        return cls(
            KernelMetadata.get_value(arguments[1]),
            KernelMetadata.get_value(arguments[2]),
            int(KernelMetadata.get_value(arguments[3])))

    def __post_init__(self) -> None:
        const = LFRicConstants()
        object.__setattr__(
            self,
            "datatype",
            KernelMetadata.get_label(
                self.datatype,
                "scalar-array datatype descriptor",
                const.VALID_ARRAY_DATA_TYPES,
            ),
        )
        object.__setattr__(
            self,
            "access",
            KernelMetadata.get_label(
                self.access,
                "scalar-array access descriptor",
                const.VALID_ARRAY_ACCESS_TYPES,
            ),
        )
        if not isinstance(self.array_ndims, int) or self.array_ndims < 1:
            raise ValueError(
                "The number of scalar-array dimensions must be an integer "
                "greater than or equal to one."
            )

    def fortran_string(self) -> str:
        """
        :returns: this descriptor as Fortran constructor syntax.
        """
        return (
            f"arg_type({self.label}, {self.datatype}, {self.access}, "
            f"{self.array_ndims})"
        )


@dataclass(frozen=True)
class FieldArgMetadata(_FieldArgMetadataBase):
    """Metadata for a field kernel argument.

    :param datatype: the data type of the argument.
    :param access: the access mode of the argument.
    :param function_space: the function space on which the field is defined.
    :param stencil: the stencil shape, if the field uses a stencil.
    :param nlayers: the number of vertical layers or its symbolic name.
    :param ndata: the number of data values per degree of freedom or its
        symbolic name.

    :raises TypeError: if a field value has the wrong type.
    :raises ValueError: if a field value is invalid.
    :raises ParseError: if a stencil or read-only space is written.
    """

    def __post_init__(self) -> None:
        super().__post_init__()
        self._validate_read_only_space()


@dataclass(frozen=True)
class FieldVectorArgMetadata(_FieldArgMetadataBase):
    """Metadata for a field-vector kernel argument.

    :param datatype: the data type of the argument.
    :param access: the access mode of the argument.
    :param function_space: the function space on which the field is defined.
    :param vector_length: the number of fields in the vector.
    :param stencil: the stencil shape, if the field uses a stencil.
    :param nlayers: the number of vertical layers or its symbolic name.
    :param ndata: the number of data values per degree of freedom or its
        symbolic name.

    :raises TypeError: if a field value has the wrong type.
    :raises ValueError: if a value or vector length is invalid.
    :raises ParseError: if a stencil or read-only space is written.
    """

    vector_length: str

    @classmethod
    def _parse_field_options(cls, node: Call, named: dict) -> dict:
        """Extract the options specific to this field variant.

        :param node: the validated ``arg_type`` constructor.
        :param named: the named constructor arguments.

        :returns: additional arguments for the metadata constructor.
        """
        return {"vector_length": KernelMetadata.get_value(
            node.arguments[0].children[1])}

    def __post_init__(self) -> None:
        super().__post_init__()
        object.__setattr__(self, "vector_length",
                           FieldVectorArgMetadata._normalise_vector_length(
                               self.vector_length))
        self._validate_read_only_space()

    @staticmethod
    def _normalise_vector_length(value: str) -> str:
        """Validate and normalise a vector length for either vector variant.

        :param value: the vector length.

        :returns: the normalised integer string.

        :raises ValueError: if the length is not an integer greater than one.
        """
        try:
            length = int(value)
        except (TypeError, ValueError) as err:
            raise ValueError(
                f"Vector length must be an integer string but found "
                f"'{value}'."
            ) from err
        if length <= 1:
            raise ValueError(
                f"Vector length must be greater than one but found '{value}'.")
        return str(length)


@dataclass(frozen=True)
class InterGridArgMetadata(_FieldArgMetadataBase):
    """Metadata for an inter-grid field argument.

    :param datatype: the data type of the argument.
    :param access: the access mode of the argument.
    :param function_space: the function space on which the field is defined.
    :param mesh_arg: the mesh on which the field is defined.
    :param stencil: the stencil shape, if the field uses a stencil.
    :param nlayers: the number of vertical layers or its symbolic name.
    :param ndata: the number of data values per degree of freedom or its
        symbolic name.

    :raises TypeError: if a value has the wrong type.
    :raises ValueError: if a value is invalid.
    :raises ParseError: if a stencilled field is not read-only.
    """

    mesh_arg: str

    @classmethod
    def _parse_field_options(cls, node: Call, named: dict) -> dict:
        """Extract the options specific to this field variant.

        :param node: the validated ``arg_type`` constructor.
        :param named: the named constructor arguments.

        :returns: additional arguments for the metadata constructor.
        """
        return {"mesh_arg": KernelMetadata.get_value(
            named["mesh_arg"])}

    def __post_init__(self) -> None:
        super().__post_init__()
        object.__setattr__(
            self,
            "mesh_arg",
            KernelMetadata.get_label(
                self.mesh_arg,
                "mesh_arg",
                LFRicConstants().VALID_MESH_TYPES,
            ),
        )


@dataclass(frozen=True)
class InterGridVectorArgMetadata(_FieldArgMetadataBase):
    """Metadata for an inter-grid field-vector argument.

    :param datatype: the data type of the argument.
    :param access: the access mode of the argument.
    :param function_space: the function space on which the field is defined.
    :param mesh_arg: the mesh on which the field is defined.
    :param vector_length: the number of fields in the vector.
    :param stencil: the stencil shape, if the field uses a stencil.
    :param nlayers: the number of vertical layers or its symbolic name.
    :param ndata: the number of data values per degree of freedom or its
        symbolic name.

    :raises TypeError: if a value has the wrong type.
    :raises ValueError: if a value is invalid.
    :raises ParseError: if a stencilled field is not read-only.
    """

    # Reuse the implementations of the two constituent field variants.
    # pylint: disable=protected-access
    mesh_arg: str
    vector_length: str

    @classmethod
    def _parse_field_options(cls, node: Call, named: dict) -> dict:
        """Extract the options specific to this field variant.

        :param node: the validated ``arg_type`` constructor.
        :param named: the named constructor arguments.

        :returns: additional arguments for the metadata constructor.
        """
        return {**FieldVectorArgMetadata._parse_field_options(node, named),
                **InterGridArgMetadata._parse_field_options(node, named)}

    def __post_init__(self) -> None:
        super().__post_init__()
        object.__setattr__(self, "vector_length",
                           FieldVectorArgMetadata._normalise_vector_length(
                               self.vector_length))
        object.__setattr__(
            self,
            "mesh_arg",
            KernelMetadata.get_label(
                self.mesh_arg,
                "mesh_arg",
                LFRicConstants().VALID_MESH_TYPES,
            ),
        )


@dataclass(frozen=True)
class OperatorArgMetadata(LFRicArgumentMetadata):
    """Metadata for an LMA operator argument.

    :param datatype: the data type of the argument.
    :param access: the access mode of the argument.
    :param function_space_to: the target function space of the operator.
    :param function_space_from: the source function space of the operator.

    :raises TypeError: if a value has the wrong type.
    :raises ValueError: if a value is invalid.
    """

    datatype: str
    access: str
    function_space_to: str
    function_space_from: str
    label: ClassVar[str] = "gh_operator"

    @classmethod
    def create_from_psyir(cls, node: Call) -> OperatorArgMetadata:
        """Parse an operator constructor.

        :param node: the ``arg_type`` constructor validated by
            LFRicArgumentMetadata.

        :returns: the concrete argument metadata.

        :raises ParseError: if the argument values or structure are invalid.
        """
        arguments = tuple(node.arguments)
        if len(arguments) != 5:
            raise ParseError(f"Operator metadata must have five arguments."
                             f" Found: '{node.debug_string()}'.")
        return cls(
            KernelMetadata.get_value(arguments[1]),
            KernelMetadata.get_value(arguments[2]),
            KernelMetadata.get_value(arguments[3]),
            KernelMetadata.get_value(arguments[4]))

    def __post_init__(self) -> None:
        const = LFRicConstants()
        object.__setattr__(
            self,
            "datatype",
            KernelMetadata.get_label(
                self.datatype,
                "operator datatype descriptor",
                const.VALID_OPERATOR_DATA_TYPES,
            ),
        )
        object.__setattr__(
            self,
            "access",
            KernelMetadata.get_label(
                self.access,
                "operator access descriptor",
                const.VALID_OPERATOR_ACCESS_TYPES,
            ),
        )
        for name in ("function_space_to", "function_space_from"):
            object.__setattr__(
                self,
                name,
                KernelMetadata.get_label(
                    getattr(self, name),
                    name,
                    const.VALID_FUNCTION_SPACE_NAMES,
                ),
            )

    def fortran_string(self) -> str:
        """
        :returns: this descriptor as Fortran constructor syntax.
        """
        return (
            f"arg_type({self.label}, {self.datatype}, {self.access}, "
            f"{self.function_space_to}, {self.function_space_from})"
        )


@dataclass(frozen=True)
class ColumnwiseOperatorArgMetadata(OperatorArgMetadata):
    """Metadata for a columnwise operator argument.

    :param datatype: the data type of the argument.
    :param access: the access mode of the argument.
    :param function_space_to: the target function space of the operator.
    :param function_space_from: the source function space of the operator.

    :raises TypeError: if a value has the wrong type.
    :raises ValueError: if a value is invalid.
    """

    label: ClassVar[str] = "gh_columnwise_operator"


@dataclass(frozen=True)
class MetaFuncsArgMetadata:
    """Metadata describing basis functions on one function space.

    :param function_space: the function space whose basis functions are
        required.
    :param basis_function: whether basis functions are required.
    :param diff_basis_function: whether differential basis functions are
        required.

    :raises TypeError: if a value has the wrong type.
    :raises ValueError: if a value or flag combination is invalid.
    """

    function_space: str
    basis_function: bool = False
    diff_basis_function: bool = False

    @classmethod
    def create_from_psyir(cls, node: Node) -> MetaFuncsArgMetadata:
        """Convert one PSyIR ``func_type`` constructor.

        :param node: the ``func_type`` constructor to convert.

        :returns: the meta-functions metadata.

        :raises ParseError: if the constructor structure is invalid.
        """
        if not isinstance(node, Call):
            raise ParseError(
                f"Expected a metadata constructor but found "
                f"'{type(node).__name__}'"
                f" in '{node.debug_string()}'."
            )
        if node.routine.symbol.name.lower() != "func_type":
            raise ParseError(
                f"Each meta_funcs entry must use the func_type constructor."
                f" Found: '{node.debug_string()}'."
            )
        values = []
        for argument in node.arguments:
            if isinstance(argument, Reference):
                values.append(argument.symbol.name.lower())
            elif isinstance(argument, Literal):
                values.append(argument.value.lower())
            else:
                raise ParseError(
                    f"Expected a metadata name or literal but found "
                    f"'{type(argument).__name__}'"
                    f" in '{node.debug_string()}'."
                )
        values = tuple(values)
        if len(values) < 2 or len(values) > 3:
            raise ParseError(
                f"func_type requires a function space and one or two "
                f"operators."
                f" Found: '{node.debug_string()}'."
            )
        operators = values[1:]
        if len(set(operators)) != len(operators):
            raise ParseError(
                f"A basis-function name must not be repeated in func_type."
                f" Found: '{node.debug_string()}'."
            )
        const = LFRicConstants()
        invalid = set(operators) - set(const.VALID_METAFUNC_NAMES)
        if invalid:
            raise ParseError(
                f"Invalid meta_funcs operator(s): {sorted(invalid)}."
                f" Found: '{node.debug_string()}'."
            )
        return cls(
            values[0],
            basis_function="gh_basis" in operators,
            diff_basis_function="gh_diff_basis" in operators,
        )

    def __post_init__(self) -> None:
        const = LFRicConstants()
        object.__setattr__(
            self,
            "function_space",
            KernelMetadata.get_label(
                self.function_space,
                "meta_funcs function space",
                const.VALID_FUNCTION_SPACE_NAMES,
            ),
        )
        if not isinstance(self.basis_function, bool) or not isinstance(
            self.diff_basis_function, bool
        ):
            raise TypeError("Basis-function flags must be booleans.")
        if not self.basis_function and not self.diff_basis_function:
            raise ValueError(
                "meta_funcs must be associated with either basis or "
                "differential-basis functions but neither are set"
            )

    def fortran_string(self) -> str:
        """
        :returns: this descriptor as Fortran constructor syntax.
        """
        values = [self.function_space]
        if self.basis_function:
            values.append("gh_basis")
        if self.diff_basis_function:
            values.append("gh_diff_basis")
        return f"func_type({', '.join(values)})"


@dataclass(frozen=True)
class MetaRefElementArgMetadata:
    """One requested reference-element property.

    :param reference_element: the requested reference-element property.

    :raises TypeError: if the property is not a string.
    :raises ValueError: if the property is invalid.
    """

    reference_element: str

    def __post_init__(self) -> None:
        const = LFRicConstants()
        object.__setattr__(
            self,
            "reference_element",
            KernelMetadata.get_label(
                self.reference_element,
                "reference-element property",
                const.VALID_REF_ELEMENT_NAMES,
            ),
        )

    def fortran_string(self) -> str:
        """
        :returns: this descriptor as Fortran constructor syntax.
        """
        return (
            f"reference_element_data_type({self.reference_element})"
        )


@dataclass(frozen=True)
class MetaMeshArgMetadata:
    """One requested mesh property.

    :param mesh: the requested mesh property.

    :raises TypeError: if the property is not a string.
    :raises ValueError: if the property is invalid.
    """

    mesh: str

    def __post_init__(self) -> None:
        const = LFRicConstants()
        object.__setattr__(
            self,
            "mesh",
            KernelMetadata.get_label(
                self.mesh, "mesh property", const.VALID_MESH_NAMES
            ),
        )

    def fortran_string(self) -> str:
        """
        :returns: this descriptor as Fortran constructor syntax.
        """
        return f"mesh_data_type({self.mesh})"


@dataclass(frozen=True)
class LFRicKernelMetadata(KernelMetadata):
    """Metadata for an LFRic kernel.

    :param name: the name of the kernel metadata type.
    :param operates_on: the iteration space of the kernel.
    :param shapes: the quadrature or evaluator shapes required by the kernel.
    :param evaluator_targets: the function spaces on which to evaluate basis
        functions.
    :param meta_args: the argument descriptions in metadata order.
    :param meta_funcs: the basis functions required on each function space.
    :param meta_ref_element: the reference-element properties required by the
        kernel.
    :param meta_mesh: the mesh properties required by the kernel.
    :param procedure_name: the type-bound procedure name, if specified.

    :raises TypeError: if a collection, its entries or a name has the
        wrong type.
    :raises ValueError: if a value or Fortran name is invalid.
    :raises ParseError: if the kernel violates LFRic metadata constraints.
    """

    name: str
    operates_on: str | None = None
    shapes: tuple[str, ...] = ()
    evaluator_targets: tuple[str, ...] = ()
    meta_args: tuple[LFRicArgumentMetadata, ...] = ()
    meta_funcs: tuple[MetaFuncsArgMetadata, ...] = ()
    meta_ref_element: tuple[MetaRefElementArgMetadata, ...] = ()
    meta_mesh: tuple[MetaMeshArgMetadata, ...] = ()
    procedure_name: str | None = None
    _kernel_type: str = field(init=False, repr=False, compare=False)

    @property
    def algorithm_arg_count(self) -> int:
        """:returns: the number of algorithm-layer metadata arguments."""
        return len(self.meta_args)

    @property
    def iterates_over(self) -> str | None:
        """:returns: the iteration space consumed by the PSy layer."""
        return self.operates_on

    @property
    def eval_shapes(self) -> tuple[str, ...]:
        """:returns: evaluator shapes requested by this kernel."""
        return self.shapes

    @property
    def eval_targets(self) -> tuple[str, ...]:
        """:returns: explicit or inferred evaluator targets."""
        targets = list(self.evaluator_targets)
        if not targets and "gh_evaluator" in self.shapes:
            for argument in self.meta_args:
                spaces = self._argument_spaces(argument)
                if (argument.access != "gh_read" and spaces and
                        spaces[0] not in targets):
                    targets.append(spaces[0])
        return tuple(targets)

    @property
    def cma_operation(self) -> str | None:
        """:returns: the CMA operation, if this is a CMA kernel."""
        category = self._kernel_type
        return (category.removeprefix("cma-")
                if category.startswith("cma-") else None)

    @property
    def is_intergrid(self) -> bool:
        """:returns: whether this is an inter-grid kernel."""
        return self._kernel_type == "inter-grid"

    def __post_init__(self) -> None:
        const = LFRicConstants()
        for name in (
            "shapes",
            "evaluator_targets",
            "meta_args",
            "meta_funcs",
            "meta_ref_element",
            "meta_mesh",
        ):
            value = getattr(self, name)
            if not isinstance(value, (list, tuple)):
                raise TypeError(f"Expected {name} to be a list or tuple.")
            object.__setattr__(self, name, tuple(value))
        if self.operates_on is not None:
            object.__setattr__(
                self,
                "operates_on",
                KernelMetadata.get_label(
                    self.operates_on,
                    "operates_on",
                    const.VALID_ITERATION_SPACES,
                ),
            )
        object.__setattr__(
            self,
            "shapes",
            tuple(
                KernelMetadata.get_label(
                    value,
                    "evaluator shape",
                    const.VALID_EVALUATOR_SHAPES,
                )
                for value in self.shapes
            ),
        )
        object.__setattr__(
            self,
            "evaluator_targets",
            tuple(
                KernelMetadata.get_label(
                    value,
                    "evaluator target",
                    const.VALID_FUNCTION_SPACE_NAMES,
                )
                for value in self.evaluator_targets
            ),
        )
        for meta_arg in self.meta_args:
            if not isinstance(meta_arg, LFRicArgumentMetadata):
                raise TypeError(
                    f"Expected LFRicArgumentMetadata in meta_args "
                    f"but found {type(meta_arg).__name__}.")
        for meta_func in self.meta_funcs:
            if not isinstance(meta_func, MetaFuncsArgMetadata):
                raise TypeError(
                    f"Expected MetaFuncsArgMetadata in meta_funcs "
                    f"but found {type(meta_func).__name__}.")
        if self.procedure_name is not None:
            SymbolTable.validate_name(self.procedure_name)
            object.__setattr__(
                self, "procedure_name", self.procedure_name.lower())
        SymbolTable.validate_name(self.name)
        object.__setattr__(self, "name", self.name.lower())
        if self.operates_on is None:
            raise ValueError("operates_on is required.")

        kernel_type = self._validate_and_get_kernel_type()
        self._validate_field_accesses()
        self._validate_writes()
        needs_evaluator = self._validate_evaluators()
        self._validate_domain_dof(needs_evaluator)
        object.__setattr__(self, "_kernel_type", kernel_type)

    def _validate_and_get_kernel_type(self) -> str:
        """Validate and return the inferred LFRic kernel category.

        :returns: the kernel category.

        :raises ParseError: if constraints for that category are violated.
        """
        if any(
            isinstance(arg, (InterGridArgMetadata,
                             InterGridVectorArgMetadata))
            for arg in self.meta_args
        ):
            self._validate_intergrid()
            return "inter-grid"
        if any(
            isinstance(arg, ColumnwiseOperatorArgMetadata)
            for arg in self.meta_args
        ):
            return self._validate_cma()
        self._validate_generic()
        if self.operates_on == "domain":
            self._validate_domain()
            return "domain"
        return "general-purpose"

    def _validate_generic(self) -> None:
        """Validate constraints shared by ordinary kernels.

        :raises ParseError: if a generic constraint is violated.
        """
        field_types = (
            FieldArgMetadata,
            FieldVectorArgMetadata,
            InterGridArgMetadata,
            InterGridVectorArgMetadata,
        )
        operator_types = (
            OperatorArgMetadata,
            ColumnwiseOperatorArgMetadata,
        )
        if self.operates_on != "domain" and not any(
            isinstance(arg, field_types + operator_types)
            for arg in self.meta_args
        ):
            raise ParseError(
                f"Kernel metadata not operating on the domain must contain "
                f"at least one field or operator argument."
                f" Found: "
                f"'{[arg.fortran_string() for arg in self.meta_args]}'."
            )
        if any(isinstance(arg, operator_types) for arg in self.meta_args):
            for arg in self.meta_args:
                if isinstance(arg, field_types) and arg.datatype != "gh_real":
                    raise ParseError(
                        f"A kernel with an operator argument must only "
                        f"contain real-valued field arguments."
                        f" Found: '{arg.fortran_string()}'."
                    )

    def _validate_domain(self) -> None:
        """Validate domain-kernel constraints.

        :raises ParseError: if a domain-kernel constraint is violated.
        """
        valid_types = (
            ScalarArgMetadata,
            FieldArgMetadata,
            FieldVectorArgMetadata,
        )
        for arg in self.meta_args:
            if not isinstance(arg, valid_types):
                raise ParseError(
                    f"Domain kernels may only contain scalar or field "
                    f"arguments, but found: '{arg.fortran_string()}'.")
        if self.meta_funcs or self.meta_mesh:
            raise ParseError(
                "Domain kernels may not request basis functions or mesh "
                "properties."
            )
        const = LFRicConstants()
        for argument in self.meta_args:
            if not isinstance(argument, (FieldArgMetadata,
                                         FieldVectorArgMetadata)):
                continue
            if argument.function_space not in const.VALID_DISCONTINUOUS_NAMES:
                raise ParseError(
                    f"Domain kernels only accept fields on discontinuous "
                    f"function spaces but found '{argument.function_space}'"
                    f" in '{argument.fortran_string()}'."
                )

    def _validate_intergrid(self) -> None:
        """Validate inter-grid constraints.

        :raises ParseError: if an inter-grid constraint is violated.
        :raises InternalError: if the API defines other than two mesh types.
        """
        if self.operates_on != "cell_column":
            raise ParseError(
                "An inter-grid kernel must operate on cell_column."
            )
        valid_types = (
            InterGridArgMetadata,
            InterGridVectorArgMetadata,
        )
        if any(not isinstance(arg, valid_types) for arg in self.meta_args):
            raise ParseError(
                f"Inter-grid kernels may only contain inter-grid fields."
                f" Found: "
                f"'{[arg.fortran_string() for arg in self.meta_args]}'."
            )
        const = LFRicConstants()
        if len(const.VALID_MESH_TYPES) != 2:
            raise InternalError(
                f"Inter-grid support requires exactly two mesh types but "
                f"found {len(const.VALID_MESH_TYPES)}: "
                f"{const.VALID_MESH_TYPES}.")
        meshes = {arg.mesh_arg for arg in self.meta_args}
        if meshes != set(const.VALID_MESH_TYPES):
            raise ParseError(
                f"Inter-grid kernels must have arguments on both mesh types."
                f" Found: "
                f"'{[arg.fortran_string() for arg in self.meta_args]}'."
            )
        spaces = {
            mesh: {
                arg.function_space
                for arg in self.meta_args
                if arg.mesh_arg == mesh
            }
            for mesh in meshes
        }
        first, second = tuple(meshes)
        if spaces[first] & spaces[second]:
            raise ParseError(
                f"Inter-grid fields on different meshes must use different "
                f"function spaces."
                f" Found: "
                f"'{[arg.fortran_string() for arg in self.meta_args]}'."
            )

    def _validate_cma(self) -> str:
        """Validate and identify a CMA operation.

        :returns: the type of CMA operation.

        :raises ParseError: if a CMA constraint is violated.
        """
        # Exact concrete types distinguish LMA operators and scalar fields
        # from their specialised records.
        # pylint: disable=unidiomatic-typecheck
        cma_args = [
            arg
            for arg in self.meta_args
            if isinstance(arg, ColumnwiseOperatorArgMetadata)
        ]
        lma_args = [
            arg
            for arg in self.meta_args
            if type(arg) is OperatorArgMetadata
        ]
        field_args = [
            arg
            for arg in self.meta_args
            if type(arg) is FieldArgMetadata
        ]
        if self.operates_on != "cell_column":
            raise ParseError("CMA kernels must operate on cell_column.")
        for argument in self.meta_args:
            if (int(getattr(argument, "vector_length", 1)) > 1 or
                    getattr(argument, "stencil", None)):
                raise ParseError(
                    f"CMA kernels may not use vector or stencil arguments."
                    f" Found: '{argument.fortran_string()}'."
                )
            if (getattr(argument, "ndata", "1") != "1" or
                    getattr(argument, "nlayers", "")):
                raise ParseError(
                    f"CMA kernels require default NDATA and NLAYERS."
                    f" Found: '{argument.fortran_string()}'."
                )
        if any(argument.datatype != "gh_real"
               for argument in field_args):
            raise ParseError(
                f"CMA kernels may only contain real-valued fields."
                f" Found: "
                f"'{[arg.fortran_string() for arg in self.meta_args]}'."
            )
        writers = [arg for arg in cma_args if arg.access != "gh_read"]
        if lma_args:
            if len(cma_args) != 1 or len(writers) != 1:
                raise ParseError(
                    f"A CMA assembly kernel must write one CMA operator."
                    f" Found: "
                    f"'{[arg.fortran_string() for arg in self.meta_args]}'."
                )
            if any(argument.access != "gh_read" for argument in lma_args):
                raise ParseError(
                    f"A CMA assembly kernel may only read LMA operators."
                    f" Found: "
                    f"'{[arg.fortran_string() for arg in self.meta_args]}'."
                )
            return "cma-assembly"
        if field_args:
            if (
                len(cma_args) != 1
                or writers
                or len(field_args) != 2
            ):
                raise ParseError(
                    f"A CMA apply kernel requires one read-only CMA operator "
                    f"and two fields."
                    f" Found: "
                    f"'{[arg.fortran_string() for arg in self.meta_args]}'."
                )
            read_fields = [
                arg for arg in field_args if arg.access == "gh_read"
            ]
            write_fields = [
                arg for arg in field_args if arg.access != "gh_read"
            ]
            if len(read_fields) != 1 or len(write_fields) != 1:
                raise ParseError(
                    "A CMA apply kernel requires one read and one written "
                    "field."
                )
            cma = cma_args[0]
            if (
                read_fields[0].function_space != cma.function_space_from
                or write_fields[0].function_space != cma.function_space_to
            ):
                raise ParseError(
                    f"CMA apply field spaces must match the operator spaces."
                    f" Found: "
                    f"'{[arg.fortran_string() for arg in self.meta_args]}'."
                )
            return "cma-apply"
        readers = [arg for arg in cma_args if arg.access == "gh_read"]
        if len(writers) != 1 or not readers or any(
            not isinstance(
                arg, (ColumnwiseOperatorArgMetadata, ScalarArgMetadata)
            )
            for arg in self.meta_args
        ):
            raise ParseError(
                f"A CMA matrix-matrix kernel must write exactly one CMA "
                f"operator and contain only CMA operators and scalars."
                f" Found: "
                f"'{[arg.fortran_string() for arg in self.meta_args]}'."
            )
        return "cma-matrix-matrix"

    def _validate_field_accesses(self) -> None:
        """Validate ordinary field access against the kernel iteration space.

        :raises ParseError: if a field access is invalid for this iteration
            space.
        """
        for argument in self.meta_args:
            if isinstance(argument, (FieldArgMetadata,
                                     FieldVectorArgMetadata)):
                argument.validate_access(self.operates_on)

    @staticmethod
    def _argument_spaces(argument: LFRicArgumentMetadata) -> tuple[str, ...]:
        """Return the function spaces used by a given argument.

        :param argument: the argument metadata whose function spaces are
            required.

        :returns: the field or operator spaces, or an empty tuple for a scalar.
        """
        if isinstance(argument, (OperatorArgMetadata,
                                 ColumnwiseOperatorArgMetadata)):
            return (argument.function_space_to,
                    argument.function_space_from)
        function_space = getattr(argument, "function_space", None)
        return (function_space,) if function_space else ()

    def _validate_writes(self) -> None:
        """Validate that the kernel has a permitted written argument.

        :raises ParseError: if a user-kernel scalar is written or no
            argument is updated.
        """
        # Avoid a circular import with the built-in metadata definitions.
        # pylint: disable-next=import-outside-toplevel
        from psyclone.domain.lfric.lfric_builtins import BUILTIN_MAP

        writes = 0
        for argument in self.meta_args:
            if argument.access == "gh_read":
                continue
            writes += 1
            if (not _DEFER_ADJOINT_ACCESS_VALIDATION.get() and
                    self.name not in BUILTIN_MAP and
                    isinstance(argument,
                               (ScalarArgMetadata,
                                ScalarArrayArgMetadata))):
                raise ParseError(
                    f"A user-supplied LFRic kernel must not write/update a "
                    f"scalar argument but kernel '{self.name}' does."
                    f" Found: '{argument.fortran_string()}'."
                )
        if not writes:
            raise ParseError(
                f"An LFRic kernel must have at least one argument that is "
                f"updated (written to) but found none for kernel "
                f"'{self.name}'"
                f" in "
                f"'{[arg.fortran_string() for arg in self.meta_args]}'."
            )

    def _validate_evaluators(self) -> bool:
        """Validate evaluator metadata and return whether it is needed.

        :returns: whether any argument requires basis or differential basis
            data.

        :raises ParseError: if function spaces, shapes or evaluator targets are
            missing, repeated or inconsistent with the arguments.
        """
        spaces = {
            space for argument in self.meta_args
            for space in self._argument_spaces(argument)
        }
        used = set()
        need = False
        for metadata in self.meta_funcs:
            if metadata.function_space not in spaces:
                raise ParseError(
                    f"Function space '{metadata.function_space}' in "
                    f"meta_funcs does not exist in meta_args."
                    f" Found: '{metadata.fortran_string()}'."
                )
            if metadata.function_space in used:
                raise ParseError(
                    f"Function space '{metadata.function_space}' is "
                    f"repeated in meta_funcs."
                    f" Found: '{metadata.fortran_string()}'."
                )
            used.add(metadata.function_space)
            need |= metadata.basis_function or metadata.diff_basis_function
        if need and not self.shapes:
            raise ParseError(
                f"A kernel requiring quadrature or an evaluator must also "
                f"supply gh_shape, but this is missing for kernel "
                f"'{self.name}'."
            )
        if not need and self.shapes:
            raise ParseError(
                f"Kernel '{self.name}' specifies gh_shape but does not need "
                f"an evaluator."
            )
        if self.evaluator_targets:
            if not need or "gh_evaluator" not in self.shapes:
                raise ParseError(
                    "gh_evaluator_targets requires gh_shape=gh_evaluator."
                )
            missing = set(self.evaluator_targets) - spaces
            if missing:
                raise ParseError(
                    f"Evaluator targets are not present in meta_args: "
                    f"{sorted(missing)}."
                )
        return need

    def _validate_domain_dof(self, need: bool) -> None:
        """Validate domain and degree-of-freedom kernel restrictions.

        :param need: whether the kernel requires evaluator data.

        :raises ParseError: if the iteration space has unsupported argument
            types,
            evaluator or mesh data, or inconsistent function spaces.
        """
        if self.operates_on not in ("domain", "dof"):
            return
        # Avoid a circular import with the built-in metadata definitions.
        # pylint: disable-next=import-outside-toplevel
        from psyclone.domain.lfric.lfric_builtins import BUILTIN_MAP
        if self.operates_on == "dof" and self.name in BUILTIN_MAP:
            return
        valid = (ScalarArgMetadata, ScalarArrayArgMetadata,
                 FieldArgMetadata, FieldVectorArgMetadata)
        if any(not isinstance(argument, valid)
               for argument in self.meta_args):
            raise ParseError(
                f"Kernels operating on '{self.operates_on}' may only "
                f"contain scalar and field arguments."
                f" Found: "
                f"'{[arg.fortran_string() for arg in self.meta_args]}'."
            )
        if need or self.meta_ref_element or self.meta_mesh:
            raise ParseError(
                f"Kernels operating on '{self.operates_on}' may not "
                f"request evaluator, reference-element or mesh data."
            )
        if self.operates_on == "dof":
            spaces = {
                space for argument in self.meta_args
                for space in self._argument_spaces(argument)
            }
            if len(spaces) > 1:
                raise ParseError(
                    f"A dof kernel must use one function space."
                    f" Found: "
                    f"'{[arg.fortran_string() for arg in self.meta_args]}'.")

    @classmethod
    def create_from_psyir(
        cls, symbol: DataTypeSymbol
    ) -> LFRicKernelMetadata:
        """Create metadata object from a PSyIR derived type declaration.

        :param symbol: the PSyIR symbol containing the metadata declaration.

        :returns: the LFRic kernel metadata object.

        :raises TypeError: if the PSyIR or its datatype is invalid.
        :raises ParseError: if the metadata declaration is invalid.
        """
        # pylint: disable=too-many-branches,too-many-locals
        try:
            datatype = cls.get_structure(symbol)

            # Validate that it have the expected fields
            components = datatype.components
            valid_components = {
                "meta_args",
                "meta_funcs",
                "meta_reference_element",
                "meta_mesh",
                "operates_on",
                "gh_shape",
                "gh_evaluator_targets",
            }
            unexpected = set(components) - valid_components
            if unexpected:
                raise ParseError(
                    f"Unexpected LFRic metadata component(s): "
                    f"{sorted(unexpected)}.")
            if "meta_args" not in components:
                raise ParseError(
                    f"No meta_args found in kernel metadata '{symbol.name}'."
                )

            # Get the meta_args and meta_funcs
            meta_args = tuple(
                LFRicArgumentMetadata.create_from_psyir(node)
                for node in cls.get_array_values(components["meta_args"])
            )
            meta_funcs = ()
            if "meta_funcs" in components:
                meta_funcs = tuple(
                    MetaFuncsArgMetadata.create_from_psyir(node)
                    for node in cls.get_array_values(components["meta_funcs"])
                )

            ref_element = ()
            if "meta_reference_element" in components:
                ref_element_values = []
                for node in cls.get_array_values(
                        components["meta_reference_element"]):
                    if not isinstance(node, Call):
                        raise ParseError(
                            f"Expected a metadata constructor but found "
                            f"'{type(node).__name__}'."
                        )
                    if (node.routine.symbol.name.lower() !=
                            "reference_element_data_type"):
                        raise ParseError(
                            "meta_reference_element entries must use the "
                            "reference_element_data_type constructor.")
                    ref_element_values.append(MetaRefElementArgMetadata(
                        cls.get_value(node.arguments[0])))
                ref_element = tuple(ref_element_values)
                if (len({item.reference_element for item in ref_element}) !=
                        len(ref_element)):
                    raise ParseError(
                        "meta_reference_element must not contain duplicates.")

            mesh = ()
            if "meta_mesh" in components:
                mesh_values = []
                for node in cls.get_array_values(components["meta_mesh"]):
                    if not isinstance(node, Call):
                        raise ParseError(
                            f"Expected a metadata constructor but found "
                            f"'{type(node).__name__}'."
                        )
                    if node.routine.symbol.name.lower() != "mesh_data_type":
                        raise ParseError(
                            "meta_mesh entries must use the mesh_data_type "
                            "constructor.")
                    mesh_values.append(MetaMeshArgMetadata(
                        cls.get_value(node.arguments[0])))
                mesh = tuple(mesh_values)
                if len({item.mesh for item in mesh}) != len(mesh):
                    raise ParseError("meta_mesh must not contain duplicates.")

            procedure_name = None
            if datatype.procedure_components:
                procedure = next(iter(datatype.procedure_components.values()))
                procedure_name = (
                    cls.get_value(procedure.initial_value)
                    if procedure.initial_value else procedure.name
                )

            def names(component_name: str) -> tuple[str, ...]:
                """Return scalar names from an optional component.

                :param component_name: the optional metadata component to read.

                :returns: the component's lower-case values, or an empty
                    tuple if absent.

                :raises ParseError: if the values or array declaration are
                    invalid.
                """
                if component_name not in components:
                    return ()
                initial_value = components[component_name].initial_value
                values = (
                    cls.get_array_values(components[component_name])
                    if isinstance(initial_value, ArrayConstructor)
                    else (initial_value,)
                )
                return tuple(cls.get_value(value)
                             for value in values)

            return cls(
                operates_on=(names("operates_on")[0]
                             if "operates_on" in components else None),
                shapes=names("gh_shape"),
                evaluator_targets=names("gh_evaluator_targets"),
                meta_args=meta_args,
                meta_funcs=meta_funcs,
                meta_ref_element=ref_element,
                meta_mesh=mesh,
                procedure_name=procedure_name,
                name=symbol.name,
            )
        except ParseError as err:
            raise ParseError(
                f"In '{symbol.name}': {err.args[0]}") from err

    @property
    def kernel_type(self) -> str:
        """:returns: the validated LFRic kernel category."""

        return self._kernel_type

    def meta_args_get(
        self, types: type | list[type]
    ) -> list[LFRicArgumentMetadata]:
        """Return meta_args entries whose concrete types match.

        :param types: the concrete type or types to match.

        :returns: the matching metadata arguments.
        """
        requested = tuple(types) if isinstance(types, list) else (types,)
        return [
            arg for arg in self.meta_args if type(arg) in requested
        ]

    def field_meta_args_on_fs(
        self, types: type | list[type], function_space: str
    ) -> list[LFRicArgumentMetadata]:
        """Return field arguments of the requested types on a space.

        :param types: the concrete field type or types to match.
        :param function_space: the function space to match.

        :returns: the matching field metadata arguments.
        """
        requested = tuple(types) if isinstance(types, list) else (types,)
        return [
            argument
            for argument in self.meta_args
            if type(argument) in requested
            and argument.function_space == function_space
        ]

    def operator_meta_args_on_fs(
        self, types: type | list[type], function_space: str
    ) -> list[LFRicArgumentMetadata]:
        """Return operators connected to the supplied function space.

        :param types: the concrete operator type or types to match.
        :param function_space: the function space to match.

        :returns: the matching operator metadata arguments.
        """
        requested = tuple(types) if isinstance(types, list) else (types,)
        return [
            argument
            for argument in self.meta_args
            if type(argument) in requested
            and function_space in (
                argument.function_space_to,
                argument.function_space_from,
            )
        ]

    def fortran_string(self) -> str:
        """Return this metadata as a Fortran derived-type declaration.

        :returns: this metadata as Fortran source.

        :raises ValueError: if required metadata is missing.
        """
        if not self.operates_on or not self.meta_args:
            raise ValueError(
                "operates_on and meta_args are required."
            )

        def array_declaration(
            type_name: str, name: str, entries: tuple[object, ...]
        ) -> str:
            """Create one Fortran metadata-array declaration.

            :param type_name: the Fortran type of each entry.
            :param name: the metadata component name.
            :param entries: the metadata entries to serialise.

            :returns: the Fortran array declaration.
            """
            values = ", ".join(entry.fortran_string() for entry in entries)
            return (
                f"  TYPE({type_name}), DIMENSION({len(entries)}) :: "
                f"{name} = (/{values}/)\n"
            )

        result = (
            f"TYPE, PUBLIC, EXTENDS(kernel_type) :: {self.name}\n"
            f"{array_declaration('arg_type', 'meta_args', self.meta_args)}"
        )
        if self.meta_funcs:
            result += array_declaration(
                "func_type", "meta_funcs", self.meta_funcs
            )
        if self.meta_ref_element:
            result += array_declaration(
                "reference_element_data_type",
                "meta_reference_element",
                self.meta_ref_element,
            )
        if self.meta_mesh:
            result += array_declaration(
                "mesh_data_type", "meta_mesh", self.meta_mesh
            )
        if self.shapes:
            if len(self.shapes) == 1:
                result += f"  INTEGER :: gh_shape = {self.shapes[0]}\n"
            else:
                values = ", ".join(self.shapes)
                result += (
                    f"  INTEGER, DIMENSION({len(self.shapes)}) :: "
                    f"gh_shape = (/{values}/)\n"
                )
        if self.evaluator_targets:
            values = ", ".join(self.evaluator_targets)
            result += (
                f"  INTEGER, DIMENSION({len(self.evaluator_targets)}) :: "
                f"gh_evaluator_targets = (/{values}/)\n"
            )
        result += f"  INTEGER :: operates_on = {self.operates_on}\n"
        if self.procedure_name:
            result += (
                f"  CONTAINS\n"
                f"  PROCEDURE, NOPASS :: code => {self.procedure_name}\n"
            )
        return result + f"END TYPE {self.name}\n"
