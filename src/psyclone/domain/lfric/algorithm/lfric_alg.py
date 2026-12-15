# -----------------------------------------------------------------------------
# SPDX-FileCopyrightText: Copyright (c) 2022-2026 Science and Technology
#                         Facilities Council
# SPDX-License-Identifier: BSD-3-Clause
# See the full LICENSE file in the project root for details.
# -----------------------------------------------------------------------------

'''This module contains the LFRicAlg class which encapsulates tools for
   creating standalone LFRic algorithm-layer code.

'''

from __future__ import annotations

from typing import TYPE_CHECKING

from psyclone.domain.common.kernel import Kernel
from psyclone.domain.lfric import (
    KernCallInvokeArgList,
    LFRicConstants,
    LFRicKern,
    LFRicTypes,
)
from psyclone.domain.lfric.algorithm.psyir import (
    LFRicAlgorithmInvokeCall,
    LFRicBuiltinFunctorFactory,
    LFRicKernelFunctor,
)
from psyclone.domain.lfric.kernel import LFRicKernelMetadata
from psyclone.domain.lfric.utils import find_container
from psyclone.errors import GenerationError, InternalError
from psyclone.parse.utils import ParseError
from psyclone.psyir.frontend.fortran import FortranReader
from psyclone.psyir.nodes import (
    Assignment,
    Container,
    Literal,
    Reference,
    Routine,
)
from psyclone.psyir.symbols import (
    ArgumentInterface,
    ArrayType,
    ContainerSymbol,
    DataSymbol,
    DataTypeSymbol,
    ImportInterface,
    RoutineSymbol,
    ScalarType,
    UnresolvedType,
    UnsupportedFortranType,
)

if TYPE_CHECKING:
    from psyclone.psyir.nodes import Node


class LFRicAlg:
    '''
    Encapsulates the functionality for generating an LFRic Algorithm
    layer from Kernel metadata.

    '''
    def create_from_kernel(self, name: str, kernel_path: str) -> Container:
        """Generate an LFRic algorithm calling the kernel in an invoke.

        All of the arguments required by the kernel are
        constructed and initialised appropriately. Fields and scalars are all
        set to unity.

        :param name: name to use for the algorithm subroutine.
        :param kernel_path: location of Kernel source code.

        :returns: the LFRic algorithm PSyIR.

        :raises NotImplementedError: if the specified kernel file does not
            follow the LFRic naming convention by having a module with a name
            ending in '_mod'.
        :raises ParseError: if the source does not contain exactly one module.
        :raises ValueError: if the kernel metadata cannot be loaded.
        """
        # pylint: disable=too-many-locals

        # Create PSyIR for an algorithm routine.
        cont = self.create_alg_routine(name)
        sub = cont.walk(Routine)[0]
        table = sub.symbol_table

        kernel_psyir = FortranReader().psyir_from_file(kernel_path)

        try:
            kernel = Kernel.create_from_psyir(
                LFRicKernelMetadata, kernel_psyir)
        except ParseError as err:
            # The algorithm generator also supports metadata-only sources.
            # Preserve its file-specific diagnostics for invalid modules.
            try:
                module = find_container(kernel_psyir)
            except (GenerationError, InternalError) as module_error:
                raise ParseError(
                    f"The supplied kernel ({kernel_path}) must contain "
                    f"exactly one module.") from module_error
            kernel_mod_name = module.name
            if not kernel_mod_name.lower().endswith("_mod"):
                raise NotImplementedError(
                    f"The supplied kernel ({kernel_path}) contains a module "
                    f"named '{kernel_mod_name}' which does not follow the "
                    f"LFRic naming convention of ending in '_mod'.") from err
            kernel_name = kernel_mod_name[:-4] + "_type"
            kern = self.kernel_from_metadata(module, kernel_name)
        else:
            kernel_mod_name = kernel.container.name
            kernel_name = kernel.metadata.name
            kern = LFRicKern()
            kern.load_meta(kernel.metadata)

        kernel_mod = table.new_symbol(kernel_mod_name,
                                      symbol_type=ContainerSymbol)
        kernel_routine = table.new_symbol(
            kernel_name,
            symbol_type=DataTypeSymbol,
            datatype=UnresolvedType(),
            interface=ImportInterface(kernel_mod))

        # Declare and initialise the data structures required by the kernel
        # arguments. Appropriate symbols are added to the symbol table
        # associated with the routine we are constructing.
        kern_args = self.construct_kernel_args(sub, kern)

        # Initialise argument values to unity (or True for bools). Since we
        # are using this somewhat arbitrary value, we use an *integer* literal
        # for numerical literals, irrespective of the actual type of the scalar
        # argument (including whether or not it is an array). The compiler/
        # run-time will take care of appropriate type casting.
        LFRicTypes.add_precision_symbol(table, "i_def")
        for sym in kern_args.scalars:
            if sym.datatype.intrinsic == ScalarType.Intrinsic.BOOLEAN:
                literal = Literal("true",
                                  LFRicTypes("LFRicLogicalScalarDataType")())
            else:
                literal = Literal("1",
                                  LFRicTypes("LFRicIntegerScalarDataType")())
            sub.addchild(Assignment.create(Reference(sym),
                                           literal))
            if sym.is_array:
                sub.children[-1].append_preceding_comment(
                    "Since kernel metadata only specifies the *rank* of "
                    "this 'scalar array' argument, each dimension has been "
                    "given the arbitrary extent of 3 in order to create "
                    "compilable code.")

        # We use the setval_c builtin to initialise all fields to unity.
        # As with the scalar initialisation, we don't worry about precision
        # here since we are just setting the field values to unity. If the
        # field itself is of a precision other than r_def (or is perhaps
        # integer rather than real) we rely on type casting by the
        # compiler/run-time.
        factory = LFRicBuiltinFunctorFactory.get()
        LFRicTypes.add_precision_symbol(table, "r_def")
        kernel_list = []
        for sym, _ in kern_args.fields:
            kernel_list.append(
                factory.create(
                    "setval_c", table,
                    [Reference(sym),
                     Literal("1.0",
                             LFRicTypes("LFRicRealScalarDataType")())]))

        # Finally, add the kernel itself to the list for the invoke().
        arg_nodes = []
        for arg in kern_args.arglist:
            arg_nodes.append(Reference(table.lookup(arg)))
        kern = LFRicKernelFunctor.create(kernel_routine, arg_nodes)
        kernel_list.append(kern)

        # Create the 'call invoke(...)' for the list of kernels.
        invoke_sym = table.new_symbol("invoke", symbol_type=RoutineSymbol)
        sub.addchild(LFRicAlgorithmInvokeCall.create(invoke_sym,
                                                     kernel_list, 0))
        return cont

    @staticmethod
    def create_alg_routine(name: str) -> Container:
        '''
        Creates an LFRic algorithm subroutine within a module. The
        generated subroutine has three arguments:

         * mesh: pointer to the LFRic mesh object.
         * chi: coordinate field (optional).
         * panel_id: field mapping cells to panel IDs (optional).

        :param str name: the name to give the created routine. The associated
                         container will have "_mod" appended to this name.

        :returns: a container.

        :raises TypeError: if the 'name' argument is of the wrong type.

        '''
        if not isinstance(name, str):
            raise TypeError(f"Supplied routine name must be a str but got "
                            f"'{type(name).__name__}'")
        alg_sub = Routine.create(name)
        table = alg_sub.symbol_table

        # Create Container and Type Symbols for each of the modules/types that
        # we will need.
        for root in ["field", "function_space", "mesh"]:
            csym = table.new_symbol(root + "_mod", symbol_type=ContainerSymbol)

            table.new_symbol(root + "_type", symbol_type=DataTypeSymbol,
                             datatype=UnresolvedType(),
                             interface=ImportInterface(csym))

        fsc_mod = table.new_symbol("function_space_collection_mod",
                                   symbol_type=ContainerSymbol)
        table.new_symbol("function_space_collection",
                         symbol_type=DataSymbol,
                         datatype=UnresolvedType(),
                         interface=ImportInterface(fsc_mod))

        # Declare the three arguments to the subroutine. All of them have to be
        # of UnsupportedFortranType - the mesh because it is a pointer and chi
        # and panel_id because they are optional.
        mesh_ptr_type = UnsupportedFortranType(
            "type(mesh_type), pointer, intent(in) :: mesh")
        mesh_ptr = DataSymbol("mesh", mesh_ptr_type,
                              interface=ArgumentInterface())
        table.add(mesh_ptr)

        chi_type = UnsupportedFortranType(
            "type(field_type), dimension(3), intent(in), optional :: chi")
        chi = DataSymbol("chi", chi_type, interface=ArgumentInterface())
        table.add(chi, tag="coord_field")

        pid_type = UnsupportedFortranType(
            "type(field_type), intent(in), optional :: panel_id")
        pid = DataSymbol("panel_id", pid_type, interface=ArgumentInterface())
        table.add(pid, tag="panel_id_field")
        table.specify_argument_list([mesh_ptr, chi, pid])

        # Create top-level Container and put the new Subroutine inside it.
        container = Container(name+"_mod")
        container.addchild(alg_sub)

        return container

    def _create_function_spaces(self, prog, fspaces):
        '''
        Adds PSyIR to the supplied Routine that declares and initialises
        the specified function spaces. The order of these spaces is
        set by the element_order_<h,v> variables which are provided by the
        LFRic finite_element_config_mod module.

        :param prog: the routine to which to add declarations and \
                     initialisation.
        :type prog: :py:class:`psyclone.psyir.nodes.Routine`
        :param fspaces: the names of the required function spaces.
        :type fspaces: list[str]

        :raises InternalError: if a function space is supplied that is not a \
                               recognised LFRic function space.

        '''
        table = prog.symbol_table

        reader = FortranReader()

        # The order of the finite-element scheme.
        fe_config_mod = table.new_symbol(
            "finite_element_config_mod", symbol_type=ContainerSymbol)
        order_h = table.new_symbol(
            "element_order_h", tag="element_order_h",
            symbol_type=DataSymbol, datatype=UnresolvedType(),
            interface=ImportInterface(fe_config_mod))
        order_v = table.new_symbol(
            "element_order_v", tag="element_order_v",
            symbol_type=DataSymbol, datatype=UnresolvedType(),
            interface=ImportInterface(fe_config_mod))

        fs_cont_mod = table.new_symbol("fs_continuity_mod",
                                       symbol_type=ContainerSymbol)

        # Initialise the function spaces required by the kernel arguments.
        const = LFRicConstants()

        for space in sorted(fspaces):

            if space.lower() not in const.VALID_FUNCTION_SPACE_NAMES:
                raise InternalError(
                    f"Function space '{space}' is not a valid LFRic function "
                    f"space (one of {const.VALID_FUNCTION_SPACE_NAMES})")

            table.new_symbol(f"{space}", tag=f"{space}",
                             symbol_type=DataSymbol,
                             datatype=UnresolvedType(),
                             interface=ImportInterface(fs_cont_mod))

            vsym_ptr = table.new_symbol(
                f"vector_space_{space}_ptr", symbol_type=DataSymbol,
                tag=f"{space}_ptr",
                datatype=UnsupportedFortranType(
                    f"TYPE(function_space_type), POINTER :: "
                    f"vector_space_{space}_ptr"))

            cblock = reader.psyir_from_statement(
                f"{vsym_ptr.name} => function_space_collection%get_fs( mesh, "
                f"{order_h.name}, {order_v.name}, {space})", table)

            prog.addchild(cblock)

    @staticmethod
    def initialise_field(prog: Routine, sym: DataSymbol, space: str) -> None:
        '''
        Creates the PSyIR for initialisation of the field or field vector
        represented by the supplied symbol and adds it to the supplied
        routine.

        :param prog: the routine to which to add initialisation code.
        :param sym: the symbol representing the LFRic field.
        :param space: the function space of the field.

        :raises InternalError: if the supplied symbol is of the wrong type.

        '''
        reader = FortranReader()

        LFRicTypes.add_precision_symbol(prog.symbol_table, "i_def")

        if isinstance(sym.datatype, DataTypeSymbol):
            # Single field argument.
            prog.addchild(
                reader.psyir_from_statement(
                    f"CALL {sym.name} % initialise(vector_space = "
                    f"vector_space_{space}_ptr, name = '{sym.name}')",
                    prog.symbol_table))

        elif isinstance(sym.datatype, ArrayType):
            # Field vector argument.
            for dim in range(int(sym.datatype.shape[0].lower.value),
                             int(sym.datatype.shape[0].upper.value)+1):
                prog.addchild(
                    reader.psyir_from_statement(
                        f"CALL {sym.name}({dim}_i_def) % initialise("
                        f"vector_space = vector_space_{space}_ptr, "
                        f"name = '{sym.name}')", prog.symbol_table))
        else:
            raise InternalError(
                f"Expected a field symbol to either be of ArrayType or have "
                f"a type specified by a DataTypeSymbol but found "
                f"{sym.datatype} for field '{sym.name}'")

    @staticmethod
    def initialise_operator(prog, sym, from_space, to_space):
        '''
        Creates the PSyIR for initialisation of the operator
        represented by the supplied symbol and adds it to the supplied
        routine.

        :param prog: the routine to which to add initialisation code.
        :type prog: :py:class:`psyclone.psyir.nodes.Routine`
        :param sym: the symbol representing the LFRic operator.
        :type sym: :py:class:`psyclone.psyir.symbols.DataSymbol`
        :param str from_space: the function space that the operator maps from.
        :param str to_space: the function space that the operator maps to.

        :raises InternalError: if the supplied symbol is of the wrong type.

        '''
        reader = FortranReader()

        prog.addchild(
            reader.psyir_from_statement(
                f"CALL {sym.name} % initialise("
                f"vector_space_{to_space}_ptr, vector_space_{from_space}_ptr)",
                prog.symbol_table))

    @staticmethod
    def initialise_quadrature(prog, qr_sym, shape):
        '''
        Adds the necessary declarations and initialisation for the supplied
        quadrature to the supplied routine.

        :param prog: the routine to which to add suitable declarations etc.
        :type prog: :py:class:`psyclone.psyir.nodes.Routine`
        :param qr_sym: the symbol representing a quadrature object.
        :type qr_sym: :py:class:`psyclone.psyir.symbols.DataSymbol`
        :param str shape: the shape of the quadrature.

        :raises NotImplementedError: if the quadrature shape is anything \
                                     other than gh_quadrature_xyoz.
        '''
        reader = FortranReader()
        table = prog.symbol_table
        try:
            qr_rule_sym = table.lookup("quadrature_rule")
        except KeyError:
            qr_gaussian_mod = table.new_symbol(
                "quadrature_rule_gaussian_mod", symbol_type=ContainerSymbol)
            qr_gaussian_type = table.new_symbol(
                "quadrature_rule_gaussian_type", symbol_type=DataTypeSymbol,
                datatype=UnresolvedType(),
                interface=ImportInterface(qr_gaussian_mod))
            qr_rule_sym = table.new_symbol("quadrature_rule",
                                           symbol_type=DataSymbol,
                                           datatype=qr_gaussian_type)

        if shape == "gh_quadrature_xyoz":
            order_h = table.lookup_with_tag("element_order_h")
            order_v = table.lookup_with_tag("element_order_v")
            expr = reader.psyir_from_expression(
                f"quadrature_xyoz_type({order_h.name}+3,{order_h.name}+3,"
                f"{order_v.name}+3,{qr_rule_sym.name})",
                table)
            prog.addchild(Assignment.create(Reference(qr_sym), expr))

        else:
            raise NotImplementedError(f"Initialisation for quadrature of type "
                                      f"'{shape}' is not yet implemented.")

    @staticmethod
    def kernel_from_metadata(psyir: Node, kernel_name: str) -> LFRicKern:
        '''
        Given language-level PSyIR for an LFRic kernel, create and return an
        LFRicKern object.

        :param psyir: language-level PSyIR for the LFRic kernel.
        :param kernel_name: the name of the kernel metadata type to load.

        :returns: an LFRicKern object describing the LFRic kernel.

        :raises ValueError: if an LFRic kernel with the specified name cannot
            be found in the supplied parse tree.
        '''
        try:
            container = find_container(psyir)
            symbol = container.symbol_table.lookup(
                kernel_name, scope_limit=container)
            ktype = LFRicKernelMetadata.create_from_psyir(symbol)
        except (GenerationError, InternalError, KeyError, ParseError,
                TypeError, ValueError) as err:
            raise ValueError(
                f"Failed to find kernel '{kernel_name}' in supplied "
                f"PSyIR: '{psyir}'. Is it a valid LFRic kernel? Original "
                f"error was '{err}'.") from err
        # Construct an LFRicKern using the metadata.
        kern = LFRicKern()
        kern.load_meta(ktype)
        return kern

    def construct_kernel_args(self, prog, kern):
        '''
        Extends the supplied routine with all the declarations and
        initialisation required for the arguments of the supplied kernel.

        :param prog: the routine to which to add the declarations etc.
        :type prog: :py:class:`psyclone.psyir.nodes.Routine`
        :param kern: the kernel for which we are to create arguments.
        :type kern: :py:class:`psyclone.domain.lfric.LFRicKern`

        :returns: object capturing all of the kernel arguments.
        :rtype: :py:class:`psyclone.domain.lfric.KernCallInvokeArgList`

        '''
        const = LFRicConstants()
        # Construct a list of the names of the function spaces that the field
        # argument(s) are on and any operators map between. We use
        # LFRicConstants.specific_function_space()
        # to ensure that any 'wildcard' names in the meta-data are converted to
        # an appropriate, specific function space.
        function_spaces = []
        for fspace in kern.arguments.unique_fss:
            name = fspace.orig_name.lower()
            function_spaces.append(const.specific_function_space(name))
        self._create_function_spaces(prog, set(function_spaces))

        # Construct the argument list and add suitable symbols to the table.
        kern_args = KernCallInvokeArgList(kern, prog.symbol_table)
        kern_args.generate()

        # Initialise field datastructures using the symbols added to the table
        # when setting up the kernel arguments and the information on their
        # respective function spaces extracted from the kernel metadata.
        for sym, space in kern_args.fields:
            self.initialise_field(prog, sym, space)

        for sym, from_space, to_space in kern_args.operators:
            self.initialise_operator(prog, sym, from_space, to_space)

        for qr_sym, shape in kern_args.quadrature_objects:
            self.initialise_quadrature(prog, qr_sym, shape)

        return kern_args
