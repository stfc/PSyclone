# -----------------------------------------------------------------------------
# SPDX-FileCopyrightText: Copyright (c) 2017-2026 Science and Technology
#                         Facilities Council
# SPDX-License-Identifier: BSD-3-Clause
# See the full LICENSE file in the project root for details.
# -----------------------------------------------------------------------------

''' This module implements the LFRic-specific implementation of the Invoke
    base class from psyGen.py. '''

from typing import TYPE_CHECKING

from psyclone.configuration import Config
from psyclone.domain.lfric.function_space import FunctionSpace
from psyclone.domain.lfric.lfric_builtins import LFRicBuiltIn
from psyclone.domain.lfric.lfric_constants import LFRicConstants
from psyclone.domain.lfric.lfric_loop import LFRicLoop
from psyclone.domain.lfric.lfric_meshes import LFRicMeshes
from psyclone.domain.lfric.metadata_to_arguments_rules import MetadataToArgumentsRules
from psyclone.errors import FieldNotFoundError, GenerationError, InternalError
from psyclone.parse.algorithm import InvokeCall
from psyclone.psyGen import Invoke, Kern
from psyclone.psyir.nodes import Assignment, Call, Literal, Reference
from psyclone.psyir.symbols import (
    ContainerSymbol,
    DataSymbol,
    ImportInterface,
    RoutineSymbol,
    ScalarType,
)

if TYPE_CHECKING:
    from psyclone.domain.common.psylayer import GlobalReduction
    from psyclone.domain.lfric.lfric_invokes import LFRicInvokes
    from psyclone.lfric import LFRicKernelArgument


class LFRicInvoke(Invoke):
    '''
    The LFRic-specific Invoke class. This passes the LFRic-specific
    InvokeSchedule class to the base class so it creates the one we
    require.

    :param alg_invocation: object containing the invoke call information.
    :param idx: the position of the invoke in the list of invokes
                contained in the Algorithm.
    :param invokes: the Invokes object containing this LFRicInvoke.

    :raises GenerationError: if integer reductions are required in the
                             PSy-layer.
    :raises InternalError: if an unrecognised global reduction operation
                           is encountered.
    '''
    # pylint: disable=too-many-instance-attributes
    # pylint: disable=too-many-locals
    def __init__(self,
                 alg_invocation: InvokeCall,
                 idx: int,
                 invokes: "LFRicInvokes"):
        # Import here to avoid circular dependency
        # pylint: disable=import-outside-toplevel
        from psyclone.domain.lfric import LFRicInvokeSchedule
        super().__init__(alg_invocation, idx, LFRicInvokeSchedule, invokes)

        self._resolve_function_spaces()

        # The base class works out the algorithm code's unique argument
        # list and stores it in the 'self._alg_unique_args'
        # list. However, the base class currently ignores any stencil,
        # quadrature and halo-depth arguments so we need to add them in.

        # Import here to avoid circular dependency
        # pylint: disable=import-outside-toplevel
        from psyclone.domain.lfric import (
            LFRicCellIterators,
            LFRicDofmaps,
            LFRicFields,
            LFRicHaloDepths,
            LFRicLoopBounds,
            LFRicRunTimeChecks,
            LFRicScalarArgs,
            LFRicScalarArrayArgs,
            LFRicStencils,
        )
        from psyclone.lfric import (
            LFRicBasisFunctions,
            LFRicBoundaryConditions,
            LFRicCMAOperators,
            LFRicFunctionSpaces,
            LFRicLMAOperators,
            LFRicMeshProperties,
            LFRicProxies,
            LFRicReferenceElement,
        )

        self.scalar_args = LFRicScalarArgs(self)

        self.scalar_array_args = LFRicScalarArrayArgs(self)

        # Initialise our Invoke stencil information
        self.stencil = LFRicStencils(self)

        # Initialise our information on the function spaces used by this Invoke
        self.function_spaces = LFRicFunctionSpaces(self)

        # Initialise the object holding all information on the dofmaps
        # required by this Invoke
        self.dofmaps = LFRicDofmaps(self)

        # Initialise information on all of the fields accessed in this Invoke
        self.fields = LFRicFields(self)

        # Initialise info on all of the LMA operators used in this Invoke
        self.lma_ops = LFRicLMAOperators(self)

        # Initialise the object holding all information on the column-
        # -matrix assembly operators required by this Invoke
        self.cma_ops = LFRicCMAOperators(self)

        self.halo_depths = LFRicHaloDepths(self)

        # Initialise the object holding all information on the quadrature
        # and/or evaluators required by this Invoke
        self.evaluators = LFRicBasisFunctions(self)

        # Initialise the object holding all information related to meshes
        # and inter-grid operations
        self.meshes = LFRicMeshes(self, self.psy_unique_vars)

        # Initialise the object holding information on any boundary-condition
        # kernel calls
        self.boundary_conditions = LFRicBoundaryConditions(self)

        # Information on all proxies required by this Invoke
        self.proxies = LFRicProxies(self)

        # Run-time checks for this Invoke
        self.run_time_checks = LFRicRunTimeChecks(self)

        # Information required by kernels that operate on cell-columns
        self.cell_iterators = LFRicCellIterators(self)

        # Information on the required properties of the reference element
        self.reference_element_properties = LFRicReferenceElement(self)

        # Properties of the mesh
        self.mesh_properties = LFRicMeshProperties(self)

        # Manage the variables used to store the upper and lower limits of
        # all loops in this Invoke
        self.loop_bounds = LFRicLoopBounds(self)

        # Extend argument list with stencil information
        self._alg_unique_args.extend(self.stencil.unique_alg_vars)

        # Adding in qr arguments
        self._alg_unique_qr_args: list[str] = []
        for call in self.schedule.kernels():
            for rule in call.qr_rules.values():
                if rule.alg_name not in self._alg_unique_qr_args:
                    self._alg_unique_qr_args.append(rule.alg_name)
        self._alg_unique_args.extend(self._alg_unique_qr_args)
        # We also need to work out the names to use for the qr
        # arguments within the PSy-layer. These are stored in the
        # '_psy_unique_qr_vars' list.
        self._psy_unique_qr_vars: list[str] = []
        for call in self.schedule.kernels():
            for rule in call.qr_rules.values():
                if rule.psy_name not in self._psy_unique_qr_vars:
                    self._psy_unique_qr_vars.append(rule.psy_name)

        # Lastly, add in halo exchange calls and global sums if
        # required. We only need to add halo exchange calls for fields
        # since operators are assembled in place and scalars don't
        # have halos. We only need to add global reduction calls for scalars
        # which have a 'gh_reduction' access.
        if Config.get().distributed_memory:
            # Halo exchange calls
            for loop in self.schedule.loops():
                loop.create_halo_exchanges()
            # Global reductions
            from psyclone.domain.lfric.lfric_global_reductions import (
                LFRicGlobalMax,
                LFRicGlobalMin,
                LFRicGlobalSum,
            )
            for kern in self.schedule.walk(LFRicBuiltIn):
                if not kern.is_reduction:
                    continue
                loop = kern.ancestor(LFRicLoop)
                global_red: GlobalReduction
                if kern.reduction_type == LFRicBuiltIn.ReductionType.SUM:
                    global_red = LFRicGlobalSum(kern.reduction_arg,
                                                parent=loop.parent)
                elif kern.reduction_type == LFRicBuiltIn.ReductionType.MIN:
                    global_red = LFRicGlobalMin(kern.reduction_arg,
                                                parent=loop.parent)
                elif kern.reduction_type == LFRicBuiltIn.ReductionType.MAX:
                    global_red = LFRicGlobalMax(kern.reduction_arg,
                                                parent=loop.parent)
                else:
                    raise InternalError(
                        f"Unrecognised reduction '{kern.reduction_type}' "
                        f"found for kernel '{kern.name}'.")
                loop.parent.children.insert(loop.position+1, global_red)

        # Add the halo depth(s) for any kernel(s) that operate in the halos
        self._alg_unique_halo_depth_args: list[str] = []
        if Config.get().distributed_memory:
            for call in self.schedule.kernels():
                if ("halo" in call.iterates_over and not
                        isinstance(call.halo_depth, Literal)):
                    sym = call.halo_depth.symbol
                    if sym.name not in self._alg_unique_halo_depth_args:
                        self._alg_unique_halo_depth_args.append(sym.name)

            self._alg_unique_args.extend(self._alg_unique_halo_depth_args)

        # Declare all quantities required by this Invoke
        for entities in [self.scalar_args, self. scalar_array_args,
                         self.fields, self.lma_ops,
                         self.stencil, self.meshes,
                         self.function_spaces, self.dofmaps, self.cma_ops,
                         self.boundary_conditions, self.evaluators,
                         self.halo_depths,
                         self.proxies, self.cell_iterators,
                         self.reference_element_properties,
                         self.mesh_properties, self.loop_bounds,
                         self.run_time_checks]:
            entities.invoke_declarations()

    def _resolve_function_spaces(self) -> None:
        '''
        Examines the function spaces of all kernel arguments in this invoke
        and attempts to resolve those which the kernel metadata says are
        any space.

        :raises GenerationError: if an argument is shared by more than one
            kernel and declared to be on incompatible function spaces in their
            respective metadata.
        :raises GenerationError: if an inter-grid kernel does not have arguments
            on exactly two function spaces.

        '''
        const = LFRicConstants()
        kerns = self.schedule.walk(Kern)
        # Find all arguments whose space we don't know (any space)
        all_args: dict[str, list[LFRicKernelArgument]] = {}
        for kern in kerns:
            if MetadataToArgumentsRules.bc_kern_regex.match(kern.name):
                # TODO #487 - remove this once we have proper support
                # for boundary-condition kernels.
                # We do not want to update function spaces on the special
                # boundary-condition kernel because there are checks that
                # it has an argument on any_space.
                continue
            for arg in kern.arguments.args:
                if not arg.function_space:
                    # Not all arguments are on a function space.
                    continue
                if arg.name in all_args:
                    all_args[arg.name].append(arg)
                else:
                    all_args[arg.name] = [arg]

        for arg_name in all_args:
            if any(arg.function_space.orig_name in const.VALID_ANY_SPACE_NAMES
                   for arg in all_args[arg_name]):
                # Find any specific function spaces
                fspaces = [arg.function_space for arg in all_args[arg_name]
                           if arg.function_space.orig_name not
                           in const.VALID_ANY_SPACE_NAMES]
                if not fspaces:
                    # Every occurrence is specified as any-space so we can't
                    # resolve the space.
                    continue
                # These *should* all be the same
                unique = set(fspace.orig_name for fspace in fspaces)
                if len(unique) != 1:
                    raise GenerationError(
                        f"Argument '{arg_name}' is listed as being on more "
                        f"than one space: {sorted(list(unique))}")

                for arg in all_args[arg_name]:
                    if (arg.function_space.orig_name in
                            const.VALID_ANY_SPACE_NAMES):
                        arg._function_spaces[0] = fspaces[0]

        # Check that any rules for kernel arguments are still obeyed.
        for kern in kerns:
            # An intergrid kernel must have arguments on exactly two function spaces.
            if kern.is_intergrid and len(kern.arguments.unique_fss) != 2:
                raise GenerationError(
                    f"After resolving any-space function spaces, inter-grid Kernel "
                    f"'{kern.name}' has arguments on "
                    f"{[fs.orig_name for fs in kern.arguments.unique_fss]} rather "
                    f"than the expected two.")

    def arg_for_funcspace(self, fspace: FunctionSpace) -> LFRicKernelArgument:
        '''
        Returns an argument object which is on the requested function space. Searches
        through all Kernel calls in this Invoke. Currently the first argument object
        that is found is used. Throws an exception if no argument exists.

        :param fspace: function space of the argument.

        :returns: an argument object which is on the requested function space.

        :raises GenerationError: if the argument object does not exist.

        '''
        for kern_call in self.schedule.kernels():
            try:
                return kern_call.arguments.get_arg_on_space(fspace)
            except FieldNotFoundError:
                pass
        raise GenerationError(
            f"No argument found on '{fspace.tag_name}' space")

    def unique_fss(self):
        '''

        :returns: the unique function space *objects* over all kernel
                  calls in this Invoke.
        :rtype: list of :py:class:`psyclone.domain.lfric.FunctionSpace`

        '''
        unique_fs = []
        unique_fs_names = []
        for kern_call in self.schedule.kernels():
            kern_fss = kern_call.arguments.unique_fss
            for fspace in kern_fss:
                if fspace.tag_name not in unique_fs_names:
                    unique_fs.append(fspace)
                    unique_fs_names.append(fspace.tag_name)
        return unique_fs

    @property
    def operates_on_dofs_only(self):
        '''
        :returns: whether or not this Invoke consists only of kernels that \
                  operate on DoFs.
        :rtype: bool

        '''
        return all(call.iterates_over.lower() == "dof" for call in
                   self.schedule.kernels())

    def field_on_space(self, func_space):
        '''
        If a field exists on this space for any kernel in this
        Invoke then return that field. Otherwise return 'None'.

        :param func_space: the function space for which to find an argument.
        :type func_space: :py:class:`psyclone.domain.lfric.FunctionSpace`

        '''
        for kern_call in self.schedule.kernels():
            field = func_space.field_on_space(kern_call.arguments)
            if field:
                return field
        return None

    def setup_psy_layer_symbols(self):
        ''' Initialise and deallocate all symbols required by the
        PSy-layer Invoke subroutine (the symbols are created in the
        constructor).

        '''
        cursor = 0
        for entities in [self.proxies, self.run_time_checks,
                         self.cell_iterators, self.meshes,
                         self.stencil, self.dofmaps,
                         self.cma_ops, self.boundary_conditions,
                         self.function_spaces, self.evaluators,
                         self.reference_element_properties,
                         self.mesh_properties, self.loop_bounds,
                         self.scalar_array_args]:
            cursor = entities.initialise(cursor)

        if self.schedule.reductions(reprod=True):
            # We have at least one reproducible reduction so we need
            # to know the number of OpenMP threads
            symtab = self.schedule.symbol_table
            nthreads = symtab.find_or_create_tag(
                            "omp_num_threads",
                            root_name="nthreads",
                            symbol_type=DataSymbol,
                            datatype=ScalarType.integer_type())
            omp_lib = symtab.find_or_create("omp_lib",
                                            symbol_type=ContainerSymbol)
            omp_get_max_threads = symtab.find_or_create(
                "omp_get_max_threads", symbol_type=RoutineSymbol,
                interface=ImportInterface(omp_lib))

            assignment = Assignment.create(
                lhs=Reference(nthreads),
                rhs=Call.create(omp_get_max_threads))
            assignment.append_preceding_comment(
                "Determine the number of OpenMP threads")
            self.schedule.addchild(assignment, 0)
            cursor += 1

        # Now that all initialisation is done, add the comment before
        # the start of the kernels
        if Config.get().distributed_memory:
            self.schedule[cursor].preceding_comment = (
                "Call kernels and communication routines")
        else:
            self.schedule[cursor].preceding_comment = (
                "Call kernels")

        # Deallocate any basis arrays
        self.evaluators.deallocate()
