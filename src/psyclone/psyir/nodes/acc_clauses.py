# -----------------------------------------------------------------------------
# SPDX-FileCopyrightText: Copyright (c) 2022-2026 Science and Technology
#                         Facilities Council
# SPDX-License-Identifier: BSD-3-Clause
# See the full LICENSE file in the project root for details.
# -----------------------------------------------------------------------------

''' This module contains the implementations of the various OpenACC Directive
Clause nodes.'''

from psyclone.core import AccessType, VariablesAccessMap
from psyclone.psyir.nodes.clause import Clause
from psyclone.psyir.nodes.datanode import DataNode
from psyclone.psyir.nodes.node import Node
from psyclone.psyir.nodes.reference import Reference


class ACCAsyncQueueClause(Clause):
    '''
    OpenACC async clause. Has one child which specifies which queue, if any,
    this node is associated with.

    '''
    _children_valid_format = "DataNode"
    _clause_string = "async"

    @staticmethod
    def _validate_child(position: int, child: Node) -> bool:
        '''
        Decides whether a given child and position are valid for this node.
        Only zero or one child of type DataNode is permitted.

        :param position: the position to be validated.
        :param child: a child to be validated.

        '''
        if position != 0:
            return False
        return isinstance(child, DataNode)

    @property
    def queue(self) -> DataNode | None:
        '''
        :returns: the queue specified by this clause (if any)
        '''
        if self.children:
            return self.children[0]
        return None


class _ACCDataClause(Clause):
    '''
    Base class for OpenACC data clauses that contain a list of References.

    '''
    _children_valid_format = "Reference"

    @staticmethod
    def _validate_child(position: int, child: Node) -> bool:
        '''
        Any number of children are allowed, all of type Reference.

        :param position: the position to be validated.
        :param child: a child to be validated.

        :returns: whether the given child and position are valid.

        '''
        return isinstance(child, Reference)

    def reference_accesses(self) -> VariablesAccessMap:
        '''
        :returns: a map of all the symbols accessed in this clause. The
            direct references are recorded as INQUIRY accesses because the
            clause itself does not read or write their data, while variables
            used in index expressions are recorded normally.

        '''
        var_accesses = VariablesAccessMap()
        for ref in self.children:
            sig, all_indices = ref.get_signature_and_indices()
            for indices in all_indices:
                for index in indices:
                    var_accesses.update(index.reference_accesses())
            var_accesses.add_access(sig, AccessType.INQUIRY, ref)
        return var_accesses


class ACCCopyClause(_ACCDataClause):
    '''
    OpenACC copy clause. Specifies a list of variables that are to be copied
    to the device at the start of the associated region and back to the host
    at the end.

    '''
    _clause_string = "copy"


class ACCCopyInClause(_ACCDataClause):
    '''
    OpenACC copy clause. Specifies a list of variables that are to be copied
    to the device at the start of a region.

    '''
    _clause_string = "copyin"


class ACCCopyOutClause(_ACCDataClause):
    '''
    OpenACC copy clause. Specifies a list of variables that are to be copied
    from the device to the host at the end of the associated region.

    '''
    _clause_string = "copyout"


class ACCCreateClause(_ACCDataClause):
    '''
    OpenACC create clause. Specifies a list of variables for which memory is
    to be allocated on the device. No data is copied to or from the device.

    '''
    _clause_string = "create"


class ACCDeleteClause(_ACCDataClause):
    '''
    OpenACC delete clause. Specifies a list of variables for which memory is
    to be released on the device. No data is copied to or from the device.

    '''
    _clause_string = "delete"
