# -----------------------------------------------------------------------------
# BSD 3-Clause License
#
# Copyright (c) 2026, University of Cambridge, UK.
# All rights reserved.
#
# Redistribution and use in source and binary forms, with or without
# modification, are permitted provided that the following conditions are met:
#
# * Redistributions of source code must retain the above copyright notice, this
#   list of conditions and the following disclaimer.
#
# * Redistributions in binary form must reproduce the above copyright notice,
#   this list of conditions and the following disclaimer in the documentation
#   and/or other materials provided with the distribution.
#
# * Neither the name of the copyright holder nor the names of its
#   contributors may be used to endorse or promote products derived from
#   this software without specific prior written permission.
#
# THIS SOFTWARE IS PROVIDED BY THE COPYRIGHT HOLDERS AND CONTRIBUTORS
# "AS IS" AND ANY EXPRESS OR IMPLIED WARRANTIES, INCLUDING, BUT NOT
# LIMITED TO, THE IMPLIED WARRANTIES OF MERCHANTABILITY AND FITNESS
# FOR A PARTICULAR PURPOSE ARE DISCLAIMED. IN NO EVENT SHALL THE
# COPYRIGHT HOLDER OR CONTRIBUTORS BE LIABLE FOR ANY DIRECT, INDIRECT,
# INCIDENTAL, SPECIAL, EXEMPLARY, OR CONSEQUENTIAL DAMAGES (INCLUDING,
# BUT NOT LIMITED TO, PROCUREMENT OF SUBSTITUTE GOODS OR SERVICES;
# LOSS OF USE, DATA, OR PROFITS; OR BUSINESS INTERRUPTION) HOWEVER
# CAUSED AND ON ANY THEORY OF LIABILITY, WHETHER IN CONTRACT, STRICT
# LIABILITY, OR TORT (INCLUDING NEGLIGENCE OR OTHERWISE) ARISING IN
# ANY WAY OUT OF THE USE OF THIS SOFTWARE, EVEN IF ADVISED OF THE
# POSSIBILITY OF SUCH DAMAGE.
# -----------------------------------------------------------------------------
# Author: M. Naylor, University of Cambridge, UK
# -----------------------------------------------------------------------------

'''This module provides a class that tracks the current value of scalar
variables as a piece of code is traversed. Each time a variable is assigned,
a new "version" of that variable is created and the mapping from the variable
to its current version is updated. This is the bookkeeping needed to give
each assignment to a scalar variable a unique value, for example when
translating code to SMT constraints.'''

from enum import Enum
from typing import Optional

from psyclone.core import Signature, VariablesAccessMap
from psyclone.psyir.nodes import Assignment, Loop, Node, Reference
from psyclone.psyir.nodes.array_mixin import ArrayMixin
from psyclone.psyir.symbols import ArrayType, DataType, ScalarType


class ScalarKind(Enum):
    '''The kinds of scalar variable supported by the tracker.'''
    INTEGER = "integer"
    LOGICAL = "logical"


def scalar_kind(datatype: DataType) -> Optional[ScalarKind]:
    '''Return the ScalarKind corresponding to the supplied datatype, or
    None if the datatype is not a supported scalar type.

    :param datatype: the datatype to check.
    :returns: the corresponding ScalarKind or None.
    '''
    if (isinstance(datatype, ScalarType) and
            datatype.intrinsic == ScalarType.Intrinsic.INTEGER and
            datatype.precision == ScalarType.Precision.UNDEFINED):
        return ScalarKind.INTEGER
    if (isinstance(datatype, ScalarType) and
            datatype.intrinsic == ScalarType.Intrinsic.BOOLEAN):
        return ScalarKind.LOGICAL
    return None


def scalar_assignment_target(node: Assignment) \
        -> Optional[tuple[Signature, ScalarKind]]:
    '''Return the scalar variable assigned by the given Assignment, together
    with its kind, or None if the assignment does not assign a supported
    scalar variable.

    An assignment is only considered if its left-hand side is a plain
    reference to a scalar integer or logical variable, i.e. it has no array
    indices and no structure accessors.

    :param node: the assignment to inspect.
    :returns: a (Signature, ScalarKind) pair, or None.
    '''
    if not isinstance(node.lhs, Reference):
        return None
    (sig, indices) = node.lhs.get_signature_and_indices()
    if len(sig) != 1:
        return None
    if [index for inds in indices for index in inds]:
        return None
    kind = scalar_kind(node.lhs.datatype)
    if kind is None:
        return None
    return (sig, kind)


def _scalar_write_kind(node: Reference) -> Optional[ScalarKind]:
    '''Return the kind of scalar variable written by the given Reference, or
    None if it does not write a supported scalar variable.

    An access to an array element (e.g. ``a(i)``) or to a whole array
    (e.g. ``a``) is not a scalar write even though the PSyIR datatype of an
    array-element access is the elemental type.

    :param node: the Reference to inspect.
    :returns: the kind of the variable written, or None.
    '''
    if isinstance(node, ArrayMixin) and node.indices:
        return None
    return scalar_kind(node.datatype)


def written_scalars(node: Node, include_loop_vars: bool = True,
                    var_accesses: Optional[VariablesAccessMap] = None) \
        -> list[tuple[Signature, ScalarKind]]:
    '''Return the scalar integer/logical variables written inside the given
    node. Accesses to array elements and to whole arrays are not scalar
    writes and are therefore not reported.

    A write to a Loop node itself represents the update of that loop's
    variable and so is reported as a write to a scalar integer.

    :param node: the node to inspect.
    :param include_loop_vars: whether writes to loop variables should be
        included in the result.
    :param var_accesses: the access information for ``node``, if it has
        already been computed. If not supplied it is calculated here.
    :returns: a list of (Signature, ScalarKind) pairs, with at most one
        entry per variable.
    '''
    if var_accesses is None:
        var_accesses = node.reference_accesses()
    result = []
    for sig, access_seq in var_accesses.items():
        for access_info in access_seq.all_write_accesses:
            if isinstance(access_info.node, Loop):
                if include_loop_vars:
                    result.append((sig, ScalarKind.INTEGER))
                break
            if isinstance(access_info.node, Reference):
                kind = _scalar_write_kind(access_info.node)
                if kind:
                    result.append((sig, kind))
                break
    return result


def _written_arrays(node: Node,
                    var_accesses: Optional[VariablesAccessMap] = None) \
        -> list[Signature]:
    '''Return the arrays written as a whole inside the given node. Accesses
    to individual array elements are not reported because they cannot change
    the shape of the array.

    :param node: the node to inspect.
    :param var_accesses: the access information for ``node``, if it has
        already been computed. If not supplied it is calculated here.
    :returns: a list of Signatures, with at most one entry per variable.
    '''
    if var_accesses is None:
        var_accesses = node.reference_accesses()
    result = []
    for sig, access_seq in var_accesses.items():
        for access_info in access_seq.all_write_accesses:
            if isinstance(access_info.node, Reference):
                ref = access_info.node
                is_element = isinstance(ref, ArrayMixin) and ref.indices
                if isinstance(ref.symbol.datatype, ArrayType) \
                        and not is_element:
                    result.append(sig)
                break
    return result


class ScalarVersionFactory:
    '''Interface used by :class:`ScalarAssignmentTracker` to create and
    update the values associated with each version of a scalar variable.

    Subclasses must implement all three methods. The values themselves are
    opaque to the tracker; they may be SMT expressions, PSyIR symbols, or
    any other object that is meaningful to the caller.
    '''

    def initial(self, signature: Signature, kind: ScalarKind):
        '''Return the value representing the initial value of the variable.

        :param signature: the variable whose value is required.
        :param kind: the kind of scalar variable.
        :returns: the initial value.
        '''
        raise NotImplementedError

    def on_assignment(self, signature: Signature, rhs_value, kind: ScalarKind):
        '''Create a new version of the variable for an assignment.

        :param signature: the variable being assigned.
        :param rhs_value: the value assigned to the variable.
        :param kind: the kind of scalar variable.
        :returns: the value representing the new version.
        '''
        raise NotImplementedError

    def on_kill(self, signature: Signature, kind: ScalarKind):
        '''Create a new, unknown version of the variable.

        :param signature: the variable being killed.
        :param kind: the kind of scalar variable.
        :returns: the value representing the new version.
        '''
        raise NotImplementedError


class ScalarAssignmentTracker:
    '''Tracks the current version of each scalar variable while walking a
    piece of PSyIR. The tracker is independent of any particular analysis or
    transformation; the creation of version values is delegated to a
    :class:`ScalarVersionFactory`.

    :param factory: the factory used to create version values.
    '''

    def __init__(self, factory: ScalarVersionFactory):
        self._factory = factory
        # Maps a Signature to a (ScalarKind, version value) pair.
        self._current = {}
        # Stack of saved mappings, used to support conditional and loop
        # scopes.
        self._stack = []

    def current(self, signature: Signature, kind: ScalarKind):
        '''Return the current version of the given variable. If the variable
        has not been assigned or killed yet, the initial value is returned.

        :param signature: the variable whose value is required.
        :param kind: the kind of scalar variable.
        :returns: the current value.
        '''
        if signature in self._current:
            return self._current[signature][1]
        return self._factory.initial(signature, kind)

    def bind(self, signature: Signature, value, kind: ScalarKind):
        '''Set the current version of the given variable without creating a
        new version. This is used, for example, to bind a loop variable to
        the SMT variable representing a particular iteration.

        :param signature: the variable to bind.
        :param value: the value representing its current version.
        :param kind: the kind of scalar variable.
        '''
        self._current[signature] = (kind, value)

    def assign(self, signature: Signature, rhs_value, kind: ScalarKind):
        '''Record an assignment to the given variable.

        :param signature: the variable being assigned.
        :param rhs_value: the value assigned to the variable.
        :param kind: the kind of scalar variable.
        :returns: the value representing the new version.
        '''
        value = self._factory.on_assignment(signature, rhs_value, kind)
        self._current[signature] = (kind, value)
        return value

    def kill(self, signature: Signature, kind: ScalarKind):
        '''Discard knowledge of the current value of the given variable and
        replace it with a fresh, unknown value.

        :param signature: the variable being killed.
        :param kind: the kind of scalar variable.
        :returns: the value representing the new version.
        '''
        value = self._factory.on_kill(signature, kind)
        self._current[signature] = (kind, value)
        return value

    def kill_all_written(self, node: Node, array_intrins_vars=None):
        '''Kill all scalar integer/logical variables written inside ``node``.

        :param node: the node to inspect.
        :param array_intrins_vars: optional mapping from array names to sets
            of synthetic variable names representing array intrinsics. If an
            array is written then the associated synthetic variables are
            killed too.
        '''
        var_accesses = node.reference_accesses()
        for sig, kind in written_scalars(node, var_accesses=var_accesses):
            self.kill(sig, kind)
        if not array_intrins_vars:
            return
        for sig in _written_arrays(node, var_accesses=var_accesses):
            for name in array_intrins_vars.get(sig.var_name, ()):
                self.kill(Signature(name), ScalarKind.INTEGER)

    def save(self):
        '''Push a copy of the current mapping onto the stack.'''
        self._stack.append(self._current.copy())

    def restore(self):
        '''Pop the most recently saved mapping from the stack.'''
        self._current = self._stack.pop()

    def snapshot(self) -> dict:
        '''Return a copy of the current mapping.

        :returns: a copy of the current Signature-to-version mapping.
        '''
        return self._current.copy()

    def restore_snapshot(self, snapshot: dict):
        '''Replace the current mapping with the supplied snapshot.

        :param snapshot: a mapping previously returned by ``snapshot()``.
        '''
        self._current = snapshot.copy()

    def items(self):
        '''Return the items in the current mapping.

        :returns: an iterable of (Signature, (ScalarKind, value)) pairs.
        '''
        return self._current.items()


# For Sphinx AutoAPI documentation generation
__all__ = ["ScalarAssignmentTracker", "ScalarKind", "ScalarVersionFactory",
           "scalar_assignment_target", "scalar_kind", "written_scalars"]
