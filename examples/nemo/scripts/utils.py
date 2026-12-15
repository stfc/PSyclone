# -----------------------------------------------------------------------------
# SPDX-FileCopyrightText: Copyright (c) 2022-2026 Science and Technology
#                         Facilities Council
# SPDX-License-Identifier: BSD-3-Clause
# See the full LICENSE file in the project root for details.
# -----------------------------------------------------------------------------

''' Utilities file to parallelise Nemo code. '''


from psyclone.domain.common.transformations import KernelModuleInlineTrans
from psyclone.psyir.nodes import (
    Assignment,
    BinaryOperation,
    Call,
    CodeBlock,
    Directive,
    IfBlock,
    IntrinsicCall,
    Loop,
    Node,
    Operation,
    Reference,
    Routine,
    Schedule,
    StructureReference,
)
from psyclone.psyir.symbols import ArrayType
from psyclone.psyir.transformations import (
    ArrayAssignment2LoopsTrans,
    ArrayIntrinsic2LoopTrans,
    DataNodeToTempTrans,
    HoistLocalArraysTrans,
    HoistLoopBoundExprTrans,
    HoistTrans,
    IncreaseRankLoopArraysTrans,
    InlineTrans,
    MaximalRegionTrans,
    OMPMinimiseSyncTrans,
    ProfileTrans,
    Reference2ArrayRangeTrans,
    ScalarisationTrans,
    TransformationError,
)

# USE statements to chase to gather additional symbol information.
NEMO_MODULES_TO_IMPORT = [
    "oce", "par_oce", "par_kind", "dom_oce", "phycst", "ice", "sbc_oce", "trc",
    "obs_fbm", "flo_oce", "sbc_ice", "wet_dry", "ldfslp", "zdfiwm", "zdfmxl",
    "bdy_oce", "zdf_oce", "zdfdrg", "ldftra", "crs", "sbcapr", "tideini",
    "ldfdyn", "sbcapr", "sbctide", "zdfgls", "sbcrnf", "sbcisf", "dynldf_iso",
    "stopts", "icb_oce", "domvvl", "sms_pisces", "zdfmfc", "abl", "ice1d",
    "sed", "p2zlim", "oce_trc", "p4zpoc", "tide_mod", "sbcwave", "isf_oce",
    "step_oce", "bdyice", "lbcnfd", "dynvor"
]

# Files that PSyclone could process but would reduce the performance.
NOT_PERFORMANT = [
    "bdydta.f90", "bdyvol.f90", "fldread.f90", "icbclv.f90", "icbthm.f90",
    "icbdia.f90", "icbini.f90", "icbstp.f90", "iom.f90", "iom_nf90.f90",
    "obs_grid.f90", "obs_averg_h2d.f90", "obs_profiles_def.f90",
    "obs_types.f90", "obs_read_prof.f90", "obs_write.f90", "tide_mod.f90",
    "zdfosm.f90", "obs_read_surf.f90",
]

# If routine names contain these substrings then we do not profile them
PROFILING_IGNORE = ["flo_dom", "macho", "mpp_", "nemo_gcm", "dyn_ldf"
                    # These are small functions that the addition of profiling
                    # prevents from being in-lined (and then breaks any attempt
                    # to create OpenACC regions with calls to them)
                    "interp1", "interp2", "interp3", "integ_spline", "sbc_dcy",
                    "sum", "sign_", "ddpdd", "solfrac", "psyclone_cmp_int",
                    "psyclone_cmp_char", "psyclone_cmp_logical"]

# Currently fparser has no way of distinguishing array accesses from statement
# functions, the following subroutines contains known statement functions
CONTAINS_STMT_FUNCTIONS = ["sbc_dcy", "eos_rprof"]

# Follow the same envvar knobs as insert_loop_parallelism.py


def inline_calls(schedule):
    '''
    Looks for all Calls within the supplied Schedule and attempts to:

      1. Find the source of the routine being called.
      2. Insert that source into the same Container as the call site.

    where each step is dependent upon the success of the previous one.

    Ideally (#924), this would then be followed by:

      3. Replace the call to the routine with the body of the routine.

    but currently this functionality is not robust enough for use here.

    TODO #924 - this could be InlineAllCallsTrans.apply(schedule,
                                                        excluding={})

    :param schedule: the schedule in which to search for Calls.
    :type schedule: :py:class:`psyclone.psyir.nodes.Schedule`

    '''
    excluding = ["ctl_nam", "ctl_stop", "ctl_warn", "prt_ctl", "eos",
                 "iom_", "hist", "mpi_", "timing_", "oasis_"]
    ignore_codeblocks = ["bdy_dyn3d_frs", "bdy_dyn3d_spe", "bdy_dyn3d_zro",
                         "bdy_dyn3d_zgrad"]
    mod_inline_trans = KernelModuleInlineTrans()
    inline_trans = InlineTrans()
    for call in schedule.walk(Call):
        if isinstance(call, IntrinsicCall):
            continue
        rsym = call.routine.symbol
        name = rsym.name.lower()
        if any(name.startswith(excl_name) for excl_name in excluding):
            print(f"Inlining of routine '{name}' is disabled.")
            continue
        if rsym.is_import or rsym.is_unresolved:
            try:
                mod_inline_trans.apply(call)
                print(f"Module-inlined routine '{name}'")
            except TransformationError as err:
                print(f"Module inline of '{name}' failed:\n{err}")
                continue

        # TODO #924 - SKIP ACTUAL INLINING FOR NOW. Currently this causes
        # failures when processing NEMO and this needs further work.
        continue

        try:
            options = {}
            if name in ignore_codeblocks:
                options["force"] = True
                print(f"Forcing inlining of '{name}'")
            inline_trans.apply(call, options=options)
            print(f"Inlined routine '{name}'")
        except TransformationError as err:
            print(f"Inlining of '{name}' failed:\n{err}")
            continue


def normalise_loops(
        schedule,
        hoist_local_arrays: bool = True,
        convert_array_notation: bool = True,
        loopify_array_intrinsics: bool = True,
        convert_range_loops: bool = True,
        scalarise_loops: bool = False,
        increase_array_ranks: bool = False,
        hoist_expressions: bool = True,
        hoist_argument_expressions: bool = True,
        hoist_cdtype_expressions: bool = True,
        reproducible: bool = False,
        nemov4: bool = False,
        ):
    ''' Normalise all loops in the given schedule so that they are in an
    appropriate form for the Parallelisation transformations to analyse
    them.

    :param schedule: the PSyIR Schedule to transform.
    :type schedule: :py:class:`psyclone.psyir.nodes.node`
    :param bool hoist_local_arrays: whether to hoist local arrays.
    :param bool convert_array_notation: whether to convert array notation
        to explicit loops.
    :param bool loopify_array_intrinsics: whether to convert intrinsics that
        operate on arrays to explicit loops (currently only maxval).
    :param bool convert_range_loops: whether to convert ranges to explicit
        loops.
    :param scalarise_loops: whether to attempt to convert arrays to scalars
        where possible, default is False.
    :param increase_array_ranks: whether to increase the rank of selected
        arrays.
    :param hoist_expressions: whether to hoist bounds and loop invariant
        statements out of the loop nest.
    :param hoist_argument_expressions: whether to hoist array expressions
        out of the containing Call.
    :param hoist_cdtype_expressions: whether to hoist character cdtype
        comparison expressions.
    :param reproducible: whether reproducible results are required.
    :param nemov4: whether the code targets NEMOv4.
    '''

    if hoist_local_arrays and schedule.name not in CONTAINS_STMT_FUNCTIONS:
        # Apply the HoistLocalArraysTrans when possible, it cannot be applied
        # to files with statement functions because it will attempt to put the
        # allocate above it, which is not valid Fortran.
        try:
            HoistLocalArraysTrans().apply(schedule)
        except TransformationError:
            pass

    if convert_array_notation:
        for reference in schedule.walk(Reference):
            try:
                Reference2ArrayRangeTrans().apply(reference)
            except TransformationError:
                pass

    if loopify_array_intrinsics:
        for intr in schedule.walk(IntrinsicCall):
            try:
                ArrayIntrinsic2LoopTrans().apply(intr, verbose=True)
            except TransformationError as err:
                print(err.value)

    if convert_range_loops:
        # Convert all array implicit loops to explicit loops
        explicit_loops = ArrayAssignment2LoopsTrans()
        for assignment in schedule.walk(Assignment):
            if reproducible and nemov4:
                if isinstance(assignment.lhs, Reference):
                    if assignment.lhs.name.lower() == "zsshp2_e":
                        # TODO #3642: Both the Fortran and the psyclone
                        # transformation seem semantically correct, the
                        # different value could be NVFortran evaluating the
                        # multi-term floating-point expression differently
                        continue
            try:
                explicit_loops.apply(
                    assignment, options={'verbose': True})
            except TransformationError:
                pass

    if scalarise_loops:
        # Apply scalarisation to every loop. Execute this in reverse order
        # as sometimes we can scalarise earlier loops if following loops
        # have already been scalarised.
        loops = schedule.walk(Loop)
        loops.reverse()
        scalartrans = ScalarisationTrans()
        for loop in loops:
            scalartrans.apply(loop)

    if increase_array_ranks:
        increase_rank_and_reorder_nemov5_loops(schedule)

    if hoist_expressions:
        # First hoist all possible expressions
        for loop in schedule.walk(Loop):
            try:
                HoistLoopBoundExprTrans().apply(loop)
            except TransformationError:
                pass

        # Hoist all possible assignments (in reverse order so the inner loop
        # constants are hoisted all the way out if possible)
        for loop in reversed(schedule.walk(Loop)):
            for statement in list(loop.loop_body):
                try:
                    HoistTrans().apply(statement)
                except TransformationError:
                    pass

    if hoist_argument_expressions:
        hoist_arguments_to_temporaries(schedule.walk(Call))
        normalise_loops(
            schedule,
            hoist_local_arrays=hoist_local_arrays,
            convert_array_notation=convert_array_notation,
            loopify_array_intrinsics=loopify_array_intrinsics,
            convert_range_loops=convert_range_loops,
            scalarise_loops=scalarise_loops,
            increase_array_ranks=False,
            hoist_expressions=hoist_expressions,
            # Make sure we never repeat this step.
            hoist_argument_expressions=False,
            hoist_cdtype_expressions=False,
            reproducible=reproducible,
            nemov4=nemov4
        )

    if hoist_cdtype_expressions:
        # Any cdtype character comparison can be hoisted to the top of the
        # routine as we know their values do not change in any routine but
        # comparing values inside loops prevents offloading them.
        name = "hoisted_cdtype"
        cdtypes = [ref.parent for ref in schedule.walk(Reference)
                   if ref.name == "cdtype"]
        for expr in cdtypes:
            if isinstance(expr, BinaryOperation):
                DataNodeToTempTrans().apply(expr, storage_name=name)
                # After DataNodeToTempTrans expr is the rhs of a new assignment
                # inserted immediately before the statement that originally
                # contained it. Knowing that it is runtime constant, we also
                # bring it at the top of the schedule.
                assignment = expr.parent
                assignment.detach()
                schedule.addchild(assignment, 0)


def increase_rank_and_reorder_nemov5_loops(routine: Routine):
    ''' This method increases the rank of temporary arrays used inside selected
    loops (in order to parallelise the outer loop without overlapping them)
    and then rearranges the outer loop next to the inner ones (in order to
    collapse them), so that more parallelism can be leverage. This is useful
    in GPU contexts, but it increases the memory footprint and may not be
    beneficial for caching-architectures.

    :param routine: the target routine.

    '''
    irlatrans = IncreaseRankLoopArraysTrans()

    # Map of routines and arrays
    selection = {
        "dyn_zdf": ['zwd', 'zwi', 'zws'],
        "tra_zdf_imp": ['zwd', 'zwi', 'zws', 'zwt'],
        "tke_tke": ['zice_fra', 'zd_lw', 'zd_up', 'zdiag', 'zwlc2', 'zpelc',
                    'imlc', 'zhlc', 'zus3'],
        "tke_avn": ['zmxlm', 'zmxld']
    }

    if routine.name not in selection:
        return

    for outer_loop in routine.walk(Loop, stop_type=Loop):
        if outer_loop.variable.name == "jj":
            # Increase the rank of the temporary arrays in this loop
            irlatrans.apply(outer_loop, arrays=selection[routine.name])
            # Now reorder the code
            for child in outer_loop.loop_body[:]:
                # Move the contents of the jj loop outside it
                outer_loop.parent.addchild(child.detach(),
                                           index=outer_loop.position)
                # Add a new jj loop around each inner loop that is not 'jn'
                target_loop = []
                for inner_loop in child.walk(Loop, stop_type=Loop):
                    if inner_loop.variable.name != "jn":
                        target_loop.append(inner_loop)
                    else:
                        for next_loop in inner_loop.loop_body.walk(
                                            Loop, stop_type=Loop):
                            target_loop.append(next_loop)
                for inner_loop in target_loop:
                    if isinstance(inner_loop.loop_body[0], Loop):
                        inner_loop = inner_loop.loop_body[0]
                    inner_loop.replace_with(
                        Loop.create(
                            outer_loop.variable,
                            outer_loop.start_expr.copy(),
                            outer_loop.stop_expr.copy(),
                            outer_loop.step_expr.copy(),
                            children=[inner_loop.copy()]
                        )
                    )
            # Remove the now empty jj loop
            outer_loop.detach()


def insert_explicit_loop_parallelism(
        schedule,
        region_directive_trans=None,
        loop_directive_trans=None,
        collapse: bool = True,
        privatise_arrays: bool = False,
        asynchronous_parallelism: bool = False,
        uniform_intrinsics_only: bool = False,
        enable_reductions: bool = False,
        nemov4: bool = False,
        ):
    ''' For each loop in the schedule that doesn't already have a Directive
    as an ancestor, attempt to insert the given region and loop directives.

    :param schedule: the PSyIR Schedule to transform.
    :type schedule: :py:class:`psyclone.psyir.nodes.node`
    :param region_directive_trans: PSyclone transformation that inserts the
        region directive.
    :type region_directive_trans: \
        :py:class:`psyclone.transformation.Transformation`
    :param loop_directive_trans: PSyclone transformation that inserts the
        loop parallelisation directive.
    :type loop_directive_trans: \
        :py:class:`psyclone.transformation.Transformation`
    :param collapse: whether to attempt to insert the collapse clause to as
        many nested loops as possible.
    :param privatise_arrays: whether to attempt to privatise arrays that cause
        write-write race conditions.
    :param asynchronous_parallelism: whether to attempt to add asynchronocity
    to the parallel sections.
    :param uniform_intrinsics_only: if True it prevent offloading loops
        with non-reproducible device intrinsics.
    :param enable_reductions: whether to enable generation of reduction
        clauses automatically.
    :param nemov4: whether the code targets NEMOv4.

    '''
    # TODO #2937: These are both in "dynspg_ts.f90", they have a WaW dependency
    # but we currently ignore these.
    if schedule.name in ("ts_wgt", "ts_rst"):
        return

    enable_nowaits = False
    if asynchronous_parallelism and not schedule.walk(StructureReference):
        # TODO #3220: Explore the cause of the async issues
        enable_nowaits = True

    # Add the parallel directives in each loop
    for loop in schedule.walk(Loop):
        if loop.ancestor(Directive):
            continue  # Skip if an outer loop is already parallelised

        opts = {"collapse": collapse, "privatise_arrays": privatise_arrays,
                "verbose": True, "nowait": enable_nowaits,
                "enable_reductions": enable_reductions}

        if uniform_intrinsics_only:
            opts["device_string"] = "nvfortran-uniform"

        routine_name = loop.ancestor(Routine).name

        if ('dyn_spg' in routine_name and len(loop.walk(Loop)) > 2):
            loop.append_preceding_comment(
                "PSyclone: Loop not parallelised because it is in 'dyn_spg' "
                "and is not the inner loop")
            continue

        if nemov4:
            # Skip if it is an array operation loop on an ice routine if along
            # the third dim or higher or if the loop nests a loop over ice
            # points (npti) or if the loop and array dims do not match.
            # In addition, they often nest ice linearised loops (npti)
            # which we'd rather parallelise
            if ('ice' in routine_name
                and isinstance(loop.stop_expr, IntrinsicCall)
                and (loop.stop_expr.intrinsic in (
                        IntrinsicCall.Intrinsic.UBOUND,
                        IntrinsicCall.Intrinsic.SIZE))
                and (len(loop.walk(Loop)) > 2
                     or any(ref.symbol.name in ('npti',)
                            for lp in loop.loop_body.walk(Loop)
                            for ref in lp.stop_expr.walk(Reference))
                     or (str(len(loop.walk(Loop))) !=
                         loop.stop_expr.arguments[1].value))):
                loop.append_preceding_comment(
                    "PSyclone: ICE Loop not parallelised for performance"
                    "reasons")
                continue

            # Skip if looping over ice categories, ice or snow layers as these
            # have small trip counts if they are not collapsed
            if not collapse and any(
                    ref.symbol.name in ('jpl', 'nlay_i', 'nlay_s')
                    for ref in loop.stop_expr.walk(Reference)
            ):
                loop.append_preceding_comment(
                    "PSyclone: Loop not parallelised because stops at 'jpl',"
                    " 'nlay_i' or 'nlay_s' and is not collapsed.")
                continue

        else:
            # In NEMOv5 add the necessary explicit private symbols in icethd
            # in order to parallelise the outer loop
            if routine_name == "ice_thd_zdf_BL99":
                if isinstance(loop.stop_expr, Reference):
                    if loop.stop_expr.symbol.name == "npti":
                        for variable in ['zdiagbis', 'zindtbis', 'zindterm',
                                         'ztib', 'ztrid', 'ztsb']:
                            st = loop.scope.symbol_table
                            sym = st.lookup(variable, otherwise=None)
                            if sym is not None:
                                loop.explicitly_private_symbols.add(sym)

        try:
            # First check that the region_directive is feasible for this region
            if region_directive_trans:
                region_directive_trans.validate(loop, options=opts)

            # If it is, apply the parallelisation directive
            loop_directive_trans.apply(loop, options=opts)

            # And if successful, the region directive on top.
            if region_directive_trans:
                region_directive_trans.apply(loop.parent.parent, options=opts)
        except TransformationError:
            # This loop cannot be transformed, proceed to next loop.
            # The parallelisation restrictions will be explained with a comment
            # associated to the loop in the generated output.
            continue

    # If we are adding asynchronous parallelism then we now try to minimise
    # the number of barriers.
    if enable_nowaits:
        minsync_trans = OMPMinimiseSyncTrans()
        minsync_trans.apply(schedule)


def add_profiling(children: list[Node] | Schedule):
    '''
    Walks down the PSyIR and inserts the largest possible profiling regions
    in place. Code inside functions or that contains directives is excluded.

    :param children: a Schedule or sibling nodes in the PSyIR to which to
        attempt to add profiling regions.

    '''
    class MaximalProfilingOutsideDirectivesTrans(MaximalRegionTrans):
        '''Applies Profiling to the largest possible region outside of
        directive regions.

        :param routine_name: The name of the Routine being profiled.
        '''
        # We purposely don't encompass Directive, or Return statements
        # (which would create unclosed hooks).
        _allowed_contiguous_statements = (Assignment, Call, CodeBlock)
        _transformation = ProfileTrans
        _SUB_TRANSFORMATIONS = [ProfileTrans]

        def _satisfies_minimum_region_rules(self, region: list[Node]) -> bool:
            '''Returns whether the provided node list satisfies the
            requirements to create a region for the ProfileTrans.

            :param region: The candidate region to have the transformation
                applied.
            :returns: whether the provided node list should have profiling
                applied.
            '''
            if len(region) == 1:
                if (isinstance(region[0], CodeBlock) and
                        len(region[0].parse_tree_nodes) == 1):
                    # Don't create profiling regions for CodeBlocks consisting
                    # of a single statement.
                    return False
                if (isinstance(region[0], IfBlock) and
                    "was_single_stmt" in region[0].annotations and
                        isinstance(region[0].if_body[0], CodeBlock)):
                    # We also don't put single statements consisting of
                    # 'If(condition) call blah()' inside profiling regions.
                    return False
            return super()._satisfies_minimum_region_rules(region)

    if children and isinstance(children, Schedule):
        # If we are given a Schedule, we look at its children.
        children = children.children

    if not children:
        return

    # We do not want profiling calipers inside functions (such as the
    # PSyclone-generated comparison functions).
    parent_routine = children[0].ancestor(Routine)
    if parent_routine and parent_routine.return_symbol:
        return
    routine_name = parent_routine.name if parent_routine else ""
    if routine_name not in PROFILING_IGNORE:
        MaximalProfilingOutsideDirectivesTrans().apply(children)


def hoist_arguments_to_temporaries(calls: list[Call]):
    '''Extracts the arguments of all calls and puts them
     in a temporary result if they are an Operation with an array datatype.

    :param calls: The list of calls in a subroutine whose arguments
        may be moved into temporary storage to allow additional potential
        parallelisation.

     '''
    for call in calls:
        for arg in call.arguments:
            dtype = arg.datatype
            # Only extract expressions that can potentially be loopfied,
            # i.e. operations over arrays.
            if (isinstance(dtype, ArrayType) and
                (isinstance(arg, Operation) or
                    isinstance(arg, IntrinsicCall))):
                try:
                    DataNodeToTempTrans().apply(arg, verbose=True)
                except TransformationError:
                    pass
