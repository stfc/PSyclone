# -----------------------------------------------------------------------------
# SPDX-FileCopyrightText: Copyright (c) 2017-2026 Science and Technology
#                         Facilities Council
# SPDX-License-Identifier: BSD-3-Clause
# See the full LICENSE file in the project root for details.
# -----------------------------------------------------------------------------

''' This module provides the CopyRoutineToLocalContainerTrans transformation.
'''
import warnings
from typing import Any

from psyclone.psyGen import CodedKern, Transformation
from psyclone.psyir.nodes import (
    Call,
    Container,
    FileContainer,
    IntrinsicCall,
    Reference,
    Routine,
    ScopingNode,
)
from psyclone.psyir.symbols import (
    ContainerSymbol,
    DataSymbol,
    GenericInterfaceSymbol,
    ImportInterface,
    RoutineSymbol,
    Symbol,
    SymbolError,
)
from psyclone.psyir.transformations import TransformationError
from psyclone.utils import transformation_documentation_wrapper


@transformation_documentation_wrapper
class CopyRoutineToLocalContainerTrans(Transformation):
    ''' Brings the routine being called into the same Container as the call
    site. For example:

    >>> from psyclone.psyir.transformations import \\
    ...     CopyRoutineToLocalContainerTrans
    >>> from psyclone.psyGen import CodedKern
    >>> from psyclone.psyir.frontend.fortran import FortranReader
    >>> from psyclone.psyir.nodes import Call
    >>>
    >>> psyir = FortranReader().psyir_from_source("""
    ...     module one
    ...       contains
    ...       subroutine my_subroutine()
    ...         integer, dimension(10, 10) :: A
    ...         A(:,:) = 0
    ...       end subroutine my_subroutine
    ...     end module one
    ...     module two
    ...       use one, only: my_subroutine
    ...       contains
    ...       subroutine call_it()
    ...         call my_subroutine()
    ...         call my_subroutine()
    ...       end subroutine call_it
    ...     end module two
    ...     """)
    >>> call = psyir.walk(Call)[-1]
    >>> inline_trans = CopyRoutineToLocalContainerTrans()
    >>> inline_trans.apply(call)
    >>>
    >>> print(call.parent.parent.debug_string())
    module two
      use one, only : my_subroutine
      implicit none
      public
    <BLANKLINE>
      private :: my_subroutine_inlined_
    <BLANKLINE>
      contains
      subroutine call_it()
    <BLANKLINE>
        call my_subroutine_inlined_()
        call my_subroutine_inlined_()
    <BLANKLINE>
      end subroutine call_it
      subroutine my_subroutine_inlined_()
        integer, dimension(10,10) :: a
    <BLANKLINE>
        a(:,:) = 0
    <BLANKLINE>
      end subroutine my_subroutine_inlined_
    <BLANKLINE>
    end module two
    <BLANKLINE>

    .. warning ::
        Not all Routines can be moved. This transformation will reject
        attempts to move routines that access private data in the
        original Container.

    If the target routine itself contains calls to other routines within
    the same module, this transformation will first copy those
    routines into the caller scope in order to permit the target one to be
    copied also.

    '''
    def __str__(self):
        return ("Copy the routine associated with a (Kernel) call into the "
                "Container of the call site.")

    # pylint: disable=too-many-branches
    def validate(self,
                 node: CodedKern | Call,
                 options: dict[str, Any] | None = None,
                 **kwargs) -> None:
        '''
        Checks that the supplied node is a Kernel or Call and that it is
        possible to copy its PSyIR into the parent Container.

        If the target of the supplied (Kernel) Call is already in local
        scope then further checks are skipped.

        :param node: the kernel or call which is the target of the
                     transformation.
        :param options: a dictionary with options for transformations.

        :raises TransformationError: if the target node is not a sub-class of
            psyGen.CodedKern or psyir.nodes.Call or is an IntrinsicCall.
        :raises TransformationError: if the call is to a polymorphic routine
            and there's no Container at the call site to which to add the
            interface definition.
        :raises TransformationError: if the kernel cannot be safely inlined.

        '''

        super().validate(node, options=options, **kwargs)
        if not options:
            self.validate_options(**kwargs)

        if isinstance(node, CodedKern):
            kern_or_call = "Kernel"
        elif isinstance(node, Call):
            if isinstance(node, IntrinsicCall):
                raise TransformationError(
                    f"Cannot module-inline a call to an intrinsic (got "
                    f"'{node.debug_string()}')")
            kern_or_call = "routine"
        else:
            raise TransformationError(
                f"Target of a {self.name} must be a sub-class of "
                f"psyGen.CodedKern or psyir.nodes.Call but got "
                f"'{type(node).__name__}'")

        # Check that the PSyIR of the routine/kernel can be retrieved.
        kname = node.routine.symbol.name
        try:
            # TODO #3646 - we could potentially just use `get_callee()` here
            # once we have improved the interface-matching implementation.
            routines = node.get_callees()
        except Exception as error:
            raise TransformationError(
                f"{self.name} failed to retrieve PSyIR for {kern_or_call} "
                f"'{kname}' due to: {error}"
            ) from error

        # Return early if the target of the (Kernel) Call is already local.
        if self._target_is_local(node):
            return

        # We can't bring the target of a call to an interface into local
        # scope if there's no Container in which to put the interface.
        interfaces_permitted = False
        cntr = node
        while cntr:
            cntr = cntr.ancestor(Container)
            if cntr and not isinstance(cntr, FileContainer):
                interfaces_permitted = True
                break

        # TODO #3646 - this check is duplicated with that in
        # _validate_routine(). Can we call that routine earlier and remove
        # this duplication?
        if (not interfaces_permitted and
                len(routines) > 1 or isinstance(node.routine.symbol,
                                                GenericInterfaceSymbol)):
            raise TransformationError(
                f"Cannot copy the target of the call to '{kname}' since "
                f"it is a polymorphic routine (i.e. an interface) and the "
                f"call-site is not within a module.")

        # Validate the PSyIR of each routine/kernel.
        for routine in routines:
            self._validate_routine(node, kname, kern_or_call, routine,
                                   interfaces_permitted, set())

    def _validate_routine(self,
                          node: CodedKern | Call,
                          kname: str,
                          kern_or_call: str,
                          routine: Routine,
                          interfaces_permitted: bool,
                          visited_routines: set[Symbol]):
        '''
        Validates (recursively) that the supplied Routine can be
        module-inlined.

        :param node: the candidate kernel/routine call to inline.
        :param kname: the name of the kernel/routine.
        :param kern_or_call: text for readable error messages.
        :param routine: the routine to inline.
        :param interfaces_permitted: whether calls to generic interfaces are
            permitted (i.e. whether the call-site has a Container to put
            them in).
        :param visited_routines: the set of Symbols (representing routines)
            that have already been visited.

        :raises TransformationError: if the schedule contains accesses
            to data declared in the same module scope or of unknown origin.
        :raises TransformationError: if the schedule contains static Symbols.
        :raises TransformationError: if the schedule contains a call to a
            generic interface that includes routines external to the scope.
        :raises TransformationError: if the schedule contains a local
            Symbol that shadows a module name in its outer scope (or
            that it may need to import).

        '''
        # Prevent indefinite recursion.
        if routine.symbol in visited_routines:
            return
        visited_routines.add(routine.symbol)

        # We do not support routines that use unresolved symbols or those
        # representing private data declared in their own parent module
        try:
            routine.check_call_site_symbol_compatibility(
                node, kern_or_call, permit_unresolved=False,
                permit_public_module_vars=True)
        except SymbolError as err:
            raise TransformationError(
                f"Cannot apply {self.name} to {kern_or_call} '{kname}' "
                f"because: "
                f"{err.value}") from err

        # Check for any static Symbols that are not compile-time constants. We
        # can't permit these because if the target routine is called from other
        # places then we'll change the results.
        static_syms = [sym for sym in routine.symbol_table.datasymbols
                       if (sym.is_static and not sym.is_constant)]
        if static_syms:
            names = ", ".join(f"'{sym.name}'" for sym in static_syms)
            raise TransformationError(
                f"Cannot apply {self.name} to {kern_or_call} '{kname}' "
                f"because it contains static data symbol(s): {names}")

        # If this Routine itself contains Calls to local routines then
        # we can only ModuleInline it if the targets of those Calls
        # can also be ModuleInlined.
        container = routine.ancestor(Container)
        for call in routine.walk(Call):
            symbol = call.routine.symbol
            if symbol.is_import:
                continue
            # Allow for calls to interfaces.
            routine_names = container.resolve_routine(symbol.name)
            if not interfaces_permitted and (
                    isinstance(symbol, GenericInterfaceSymbol) or
                     len(routine_names) > 1):
                raise TransformationError(
                    f"Cannot apply {self.name} to {kern_or_call} '{kname}' "
                    f"because it is an interface and the call-site lacks a "
                    f"module to which it could be added.")
            # If an interface includes one or more external routines then we
            # reject it. (This is done to keep the implementation simple -
            # since interfaces must be added at Container scope, we *could*
            # make such external routines available in Container scope at the
            # call site but this is an edge case.)
            for rt_name in routine_names:
                rt_psyir = container.find_routine_psyir(
                    rt_name, allow_private=True)
                if not rt_psyir:
                    # This is not a local Routine.
                    raise TransformationError(
                        f"Cannot apply {self.name} to {kern_or_call} '{kname}'"
                        f" because it contains a call to generic interface "
                        f"'{symbol.name}' and that interface includes external"
                        f" routine '{rt_name}'")
                # Recursively check the target routine.
                self._validate_routine(node, f"{kname}->{rt_name}",
                                       "routine", rt_psyir,
                                       interfaces_permitted, visited_routines)

        # We handle cases where the target routine accesses symbols that are
        # imported into an outer scope by bringing those imports inside the
        # target routine. However, if the target routine already contains a
        # symbol that shadows the name of the source module of such an import
        # then we cannot do this (we could attempt to rename the local symbol).
        #
        # As the target routine may access a public module variable
        # in its parent module, for which an import will need to be added,
        # we also include the routine's container name in the list
        # of containers names to avoid a name clash with.
        #
        # In both cases, the check could be made more precise by ignoring
        # modules that do not stricly need to be imported (when there
        # are no actual accesses to the symbols it provides).
        routine_ctr = routine.ancestor(Container)
        symtab = routine_ctr.symbol_table
        ctr_names = [sym.name.lower() for sym in symtab.containersymbols]
        ctr_names.append(routine_ctr.name.lower())
        for scope in routine.walk(ScopingNode):
            for symbol in scope.symbol_table.symbols:
                if (symbol.name.lower() in ctr_names and
                        not isinstance(symbol, ContainerSymbol)):
                    raise TransformationError(
                        f"{kern_or_call} '{kname}' cannot be module-"
                        f"inlined because the subroutine contains a symbol "
                        f"'{symbol.name}' which shadows the name of a module "
                        f"that it may need to import.")

    @staticmethod
    def _prepare_code_to_inline(
            routines_to_inline: list[Routine]) -> tuple[list[Routine],
                                                        dict[str, list[str]]]:
        '''Prepare the PSyIR tree(s) for copying to the call site by bringing
        into each subroutine all referenced symbols so that the implementation
        is self contained.

        The supplied routines are copied so that the original PSyIR is left
        unmodified. Any other local routines that are called by the supplied
        routines are included in the preparation.

        :param routines_to_inline: the routine(s) to module-inline.

        :returns: a tuple holding the updated routine(s) plus any interfaces
                  to add to the call-site scope.

        '''
        # pylint: disable=too-many-branches
        orig_container = routines_to_inline[0].ancestor(Container)
        # Since we will be detaching Routines, we work with a copy of
        # the Container that encapsulates them.
        source_container = orig_container.copy()
        # Make a dict containing *all* Routines in the Container, keyed by
        # lower-cased routine name.
        new_routines = {routine.name.lower(): routine for routine in
                        source_container.walk(Routine)}

        # Recursively collect any local routines and generic interfaces that
        # the target routines themselves call.
        all_routines_to_inline: dict[str, Routine] = {}
        all_interfaces: dict[str, list[str]] = {}
        CopyRoutineToLocalContainerTrans._get_all_routines_to_inline(
            all_routines_to_inline, all_interfaces,
            source_container, new_routines, routines_to_inline)

        # Loop through all the routines we've found and copy them over.
        copied_routines: list[Routine] = []

        for orig_routine in all_routines_to_inline.values():
            code_to_inline = new_routines[orig_routine.name.lower()]
            copied_routines.append(code_to_inline)

            vam = code_to_inline.reference_accesses()

            # First make a set with all symbols used inside the subroutine
            all_symbols = set()
            for sig in vam.all_signatures:
                all_symbols.add(
                    code_to_inline.symbol_table.lookup(sig.var_name))

            # Decide which symbols need to be brought inside the subroutine
            symbols_to_bring_in = set()
            for symbol in all_symbols:
                # Determine whether or not the symbol represents a local
                # (non-imported) module variable. Such a symbol
                # will either satisfy is_modulevar (if it is not initialised)
                # or is_static (if it is). In the latter case, we need
                # to check that it is indeed declared in the module's symbol
                # table as local routine variables can also be static.
                is_module_var = isinstance(symbol, DataSymbol) and (
                    symbol.is_modulevar or (
                        symbol.is_static and
                        any(s is symbol for s in
                                source_container.symbol_table.datasymbols)))
                if is_module_var:
                    # We have a reference to a local module variable.
                    # The validate method has already checked that this
                    # variable has public visibility. Therefore, we
                    # update the symbol's interface to an ImportInterface.
                    csym = ContainerSymbol(source_container.name)
                    symbol.interface = ImportInterface(csym)
                if (symbol.is_unresolved or
                        symbol.is_import or
                        is_module_var):
                    # This symbol may already be in the local symbol table,
                    # but adding it to the 'symbols_to_bring_in' will make the
                    # next step bring into the subroutine all modules that it
                    # could come from.
                    symbols_to_bring_in.add(symbol)

            # Bring the selected symbols inside the subroutine
            for symbol in symbols_to_bring_in:
                if symbol.name not in code_to_inline.symbol_table:
                    if symbol.is_import:
                        # We must update its import interface (to ensure it
                        # references a ContainerSymbol in the correct scope)
                        # before it can be added to the table.
                        code_to_inline.symbol_table.\
                            localise_import_interface_of(symbol)
                    code_to_inline.symbol_table.add(symbol)
                # And when necessary the modules where they come from
                if symbol.is_unresolved:
                    # We don't know where this comes from, we need to bring
                    # in all top-level imports with wildcard imports
                    for mod in source_container.symbol_table.containersymbols:
                        if mod.wildcard_import:
                            if mod.name not in code_to_inline.symbol_table:
                                code_to_inline.symbol_table.add(mod)
                            else:
                                code_to_inline.symbol_table.lookup(mod.name).\
                                    wildcard_import = True
                elif symbol.is_import:
                    module_symbol = symbol.interface.container_symbol
                    if module_symbol.name not in code_to_inline.symbol_table:
                        code_to_inline.symbol_table.add(module_symbol)
                    else:
                        # If it already exists, we know it's a container (from
                        # the validation) so we just need to point to it
                        symbol.interface.container_symbol = \
                            code_to_inline.symbol_table.lookup(
                                module_symbol.name)
        return copied_routines, all_interfaces

    @staticmethod
    def _get_all_routines_to_inline(
            routines_to_copy: dict[str, Routine],
            interfaces_to_copy: dict[str, list[str]],
            container: Container,
            routine_map: dict[str, Routine],
            routines_to_examine: list[Routine]
    ) -> None:
        '''
        Recursively examine each Routine in the supplied list
        `routines_to_examine` and add the *local* targets of any Calls to the
        list of routines/interfaces to copy into the Container of the call
        site.

        :param routines_to_copy: the Routines that need to be copied to the
            call site. Keys are routine names, values are the Routine objects.
        :param interfaces_to_copy: the generic interfaces that need to be
            copied to the call site. Keys are lower-cased interface names,
            values are a list of the routine names in the interface.
        :param container: the Container holding the routines.
        :param routine_map: dict holding all of the Routines in the current
            Container, indexed by lower-cased name.
        :param routines_to_examine: the list of Routines to check for calls to
                                    local Routines.
        '''
        for routine in routines_to_examine:

            # Add this routine to the dict of routines to be copied.
            routines_to_copy[routine.symbol.name.lower()] = routine

            for call in routine.walk(Call):
                if isinstance(call, IntrinsicCall):
                    continue
                # Is this a Call of a 'local' routine? (Allow for interface
                # symbols which will have an 'automatic' interface.)
                if ((call.symbol.is_modulevar or call.symbol.is_automatic) and
                        not call.symbol.is_import):
                    names = container.resolve_routine(call.symbol.name)
                    if isinstance(call.symbol, GenericInterfaceSymbol):
                        # This is a call to an interface. Add its name and
                        # constituent routine (names) to the dict.
                        interfaces_to_copy[call.symbol.name.lower()] = names
                    # Add any local routines called by the target(s) of this
                    # call. It's possible for an interface to include routines
                    # that are not local (i.e. imported) so we skip those.
                    # We also skip any (recursive) calls to routines we've
                    # already seen.
                    local_routines: list[Routine] = []
                    for name in names:
                        lname = name.lower()
                        if (lname in routine_map and
                                lname not in routines_to_copy):
                            local_routines.append(routine_map[lname])
                    if local_routines:
                        # Recurse into these routines.
                        (CopyRoutineToLocalContainerTrans
                         ._get_all_routines_to_inline(
                             routines_to_copy,
                             interfaces_to_copy,
                             container,
                             routine_map,
                             local_routines))

    def _target_is_local(self, node: Call | CodedKern) -> bool:
        '''
        :returns: whether or not the target of the supplied call/kernel
                  is already in local scope.
        '''
        kname = node.routine.symbol.name

        routines = node.get_callees()

        if len(routines) > 1:
            iface_sym = node.scope.symbol_table.lookup(kname, otherwise=None)
            if (not iface_sym or (iface_sym.is_import or
                                  iface_sym.is_unresolved)):
                return False

        for routine in routines:
            rt_sym = node.scope.symbol_table.lookup(routine.name,
                                                    otherwise=None)
            if (not rt_sym or (rt_sym is not routine.symbol) or
                    (node.ancestor(Container) is not
                     routine.ancestor(Container)) or
                    (rt_sym.is_import or rt_sym.is_unresolved)):
                return False

        return True

    def apply(self,
              node: CodedKern | Call,
              options: dict[str, Any] = None,
              update_all: bool = True,
              **kwargs):
        ''' Bring the implementation of this kernel/call into this Container.

        NOTE: when applying this transformation to a Kernel in a PSyKAl invoke,
        by default *all* calls to that Kernel are updated.
        Similarly, when applied to a Call to a Routine in a particular scope,
        *all* such Calls are updated. This behaviour may be changed using the
        `update_all=False` option.

        :param node: the Kernel or Call to module-inline.
        :param options: a dictionary with options for transformations.
        :param update_all: whether or not to update *all* (kernel) calls to the
           target Kernel/routine within the program unit.

        '''
        if options:
            # TODO 2668 - options dict is deprecated.
            warnings.warn(self._deprecation_warning, DeprecationWarning, 2)
        if not options:
            options = {}

        self.validate(node, options, **kwargs)

        external_callee_name = None
        if isinstance(node, CodedKern):
            caller_name = node.name
        else:
            caller_sym = node.routine.symbol
            caller_name = caller_sym.name
            if caller_sym.is_import and caller_sym.interface.orig_name:
                external_callee_name = caller_sym.interface.orig_name
        if not external_callee_name:
            external_callee_name = caller_name

        # Get the PSyIR of the routine(s) to module inline.
        codes_to_inline = node.get_callees()

        # We will construct a dict of interfaces to copy in. Keys are the
        # interface names, values are a list of procedure names.
        # TODO #3646 - once the implementation that matches interfaces is
        # improved, we may be able to just copy in the one, resolved,
        # routine implementation.
        inlined_interfaces: dict[str, list[str]] = {}
        if len(codes_to_inline) > 1:
            # If there are multiple routines then the target of the call must
            # be an interface.
            inlined_interfaces[external_callee_name.lower()] = [
                rt.symbol.name for rt in codes_to_inline]

        if self._target_is_local(node):
            return

        # Prepare the routines to be copied into the local scope (take copies,
        # move imports inside them). Also collect any interfaces that have to
        # be copied over.
        updated_routines, interfaces = self._prepare_code_to_inline(
            codes_to_inline)
        inlined_interfaces.update(interfaces)

        # The Container into which we will inline the Routine(s).
        container = node.ancestor(Container)

        # Mapping from original name to new RoutineSymbol.
        name_map: dict[str, RoutineSymbol] = {}

        for code_to_inline in updated_routines:
            # Create a new name for the routine.
            new_name = f"{code_to_inline.name}_inlined_"
            new_sym = container.symbol_table.new_symbol(
                new_name, symbol_type=RoutineSymbol)
            new_sym.copy_properties(code_to_inline.symbol,
                                    exclude_interface=True)
            # Do not expose the new symbol externally to prevent unexpected
            # collisions.
            new_sym.visibility = Symbol.Visibility.PRIVATE
            # Add the new symbol to the map.
            name_map[code_to_inline.name.lower()] = new_sym
            # Add the routine code into this Container
            code_to_inline = code_to_inline.detach()
            code_to_inline.symbol = new_sym
            container.addchild(code_to_inline)

        # TODO #3142 - once we have support for giving Symbols an 'EXTERNAL'
        # interface then we should do this if `container` is a FileContainer.

        # We have to create new interface symbols for any interfaces that we
        # are bringing into this Container.
        for iface_name, member_names in inlined_interfaces.items():
            # Create a new name for the interface
            new_name = f"{iface_name}_inlined_"
            new_sym = container.symbol_table.new_symbol(
                new_name, symbol_type=GenericInterfaceSymbol,
                routines=[(name_map[name.lower()], True) for
                          name in member_names],
                visibility=Symbol.Visibility.PRIVATE)
            name_map[iface_name.lower()] = new_sym

        # Update any calls to other routines inside the routines we have moved
        # into this Container as they may now also point to local copies
        # (renamed) of the routines.
        for code_to_inline in updated_routines:
            for call in code_to_inline.walk(Call):
                if isinstance(call, IntrinsicCall):
                    continue
                sym = call.symbol
                call_name = sym.name.lower()
                # If the target of the call is an import then we leave it
                # unchanged as it shadows. (Any unresolved symbols will have
                # been rejected during validation.)
                if call_name in name_map and not sym.is_import:
                    call.routine.symbol = name_map[call_name]

        if update_all:
            # We will update all Calls/Kernels associated with the
            # target routine.
            all_calls = container.walk(type(node))
        else:
            # Only update the supplied Call/Kernel.
            all_calls = [node]

        target_sym = name_map.get(caller_name.lower(), None)
        if not target_sym:
            # If we haven't copied in a routine of 'caller_name' then it must
            # be because the target of the call is renamed on import.
            target_sym = name_map.get(external_callee_name.lower())

        for call in all_calls:
            name = call.routine.symbol.name.lower()
            if name == caller_name:
                if isinstance(node, Call):
                    call.routine.symbol = target_sym
                else:
                    # Otherwise node is a CodedKern.
                    call.routine = Reference(target_sym)
                    call._schedules = updated_routines

        # In theory we could remove the import of the original routine but
        # that is dangerous (e.g. if it's a subroutine-scoped or
        # module-private symbol) and unnecessary so we don't.
