# -----------------------------------------------------------------------------
# SPDX-FileCopyrightText: Copyright (c) 2022-2026 Science and Technology
#                         Facilities Council
# SPDX-License-Identifier: BSD-3-Clause
# See the full LICENSE file in the project root for details.
# -----------------------------------------------------------------------------

'''Module containing the InterGridArgMetadata class which captures the metadata
associated with an intergrid argument. Supports the creation, modification
and Fortran output of an intergrid argument.

'''
from fparser.two import Fortran2003

from psyclone.domain.lfric import LFRicConstants
from psyclone.domain.lfric.kernel.field_arg_metadata import FieldArgMetadata


class InterGridArgMetadata(FieldArgMetadata):
    '''Class to capture LFRic kernel metadata information for an intergrid
    argument.

    :param datatype: the datatype of this InterGrid argument (GH_INTEGER, ...).
    :param access: the way the kernel accesses this intergrid
        argument (GH_WRITE, ...).
    :param function_space: the function space that this
        InterGrid is on (W0, ...).
    :param mesh_arg: the type of mesh that this InterGrid arg
        is on (coarse or fine).
    :param stencil: the type of stencil used by the
        kernel when accessing this InterGrid arg.
    :param nlayers: the number of vertical layers for this field argument (if
        it differs from that of the first field argument to the Kernel).
    :param ndata: the number of data values at each DoF. (Default is 1.)

    '''
    # The name to use for any exceptions.
    check_name = "inter-grid"
    # The number of arguments in the language-level metadata (min and
    # max values).
    nargs = (5, 8)

    # The fparser2 class that captures this metadata.
    fparser2_class = Fortran2003.Structure_Constructor

    def __init__(self,
                 datatype: str,
                 access: str,
                 function_space: str,
                 mesh_arg: str,
                 stencil: str | None = None,
                 nlayers: str | None = None,
                 ndata: str = "1"):
        super().__init__(datatype, access, function_space, stencil=stencil,
                         nlayers=nlayers, ndata=ndata)
        self.mesh_arg = mesh_arg

    @classmethod
    def _get_metadata(
            cls,
            fparser2_tree: Fortran2003.Structure_Constructor
    ) -> tuple[str, str, str, str,
               str | None, str | None, str | None]:
        '''Extract the required metadata from the fparser2 tree and return it
        as strings. Also check that the metadata is in the expected form (but
        do not check the metadata values as that is done separately).

        :param fparser2_tree: fparser2 tree containing the metadata
            for this argument.

        :returns: a tuple containing the datatype, access, function
            space, mesh, stencil, nlayers and ndata metadata.

        '''
        datatype, access = cls._get_datatype_access_metadata(fparser2_tree)
        function_space = cls.get_arg(fparser2_tree,
                                     cls.function_space_arg_index)

        cls._validate_named_args(fparser2_tree, ["mesh_arg", "nlayers",
                                                 "ndata"])
        stencil = cls.get_stencil(fparser2_tree)

        mesh_arg = cls.get_named_arg(fparser2_tree, "mesh_arg")
        nlayers = cls.get_named_arg(fparser2_tree, "nlayers")
        ndata = cls.get_named_arg(fparser2_tree, "ndata")

        return (datatype, access, function_space, mesh_arg, stencil, nlayers,
                ndata)

    def fortran_string(self) -> str:
        '''
        :returns: the metadata represented by this class as Fortran.
        '''
        result = super().fortran_string()
        # Have to remove closing ')' before adding mesh_arg info.
        return (f"{result[:-1]}, mesh_arg={self.mesh_arg})")

    @property
    def mesh_arg(self) -> str:
        '''
        :returns: the mesh type for this intergrid argument.
        '''
        return self._mesh_arg

    @mesh_arg.setter
    def mesh_arg(self, value: str) -> None:
        '''
        :param value: set the mesh type to the specified value.
        '''
        const = LFRicConstants()
        InterGridArgMetadata.validate_scalar_value(
            value, const.VALID_MESH_TYPES, "mesh_arg")
        self._mesh_arg = value.lower()


__all__ = ["InterGridArgMetadata"]
