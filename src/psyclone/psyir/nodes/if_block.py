# -----------------------------------------------------------------------------
# SPDX-FileCopyrightText: Copyright (c) 2017-2026 Science and Technology
#                         Facilities Council
# SPDX-License-Identifier: BSD-3-Clause
# See the full LICENSE file in the project root for details.
# -----------------------------------------------------------------------------

''' This module contains the IfBlock node implementation.'''


from psyclone.core import VariablesAccessMap
from psyclone.errors import GenerationError, InternalError
from psyclone.psyir.nodes.datanode import DataNode
from psyclone.psyir.nodes.node import Node
from psyclone.psyir.nodes.reference import Reference
from psyclone.psyir.nodes.schedule import Schedule
from psyclone.psyir.nodes.statement import Statement


class IfBlock(Statement):
    '''
    Node representing an if-block within the PSyIR. It has two mandatory
    children: the first one represents the if-condition and the second one
    the if-body; and an optional third child representing the else-body.

    '''
    # Textual description of the node.
    _children_valid_format = "DataNode, Schedule [, Schedule]"
    _text_name = "If"
    _colour = "red"

    # The PSyIR frontend and backends recognise the following annotations:
    # - 'was_elseif' originally written with the 'else if' syntax
    # - 'was_single_stmt' originally written in a single line
    # - 'was_case' originally written with the Fortran 'case' or C 'switch'
    #   syntactic constructs
    # - 'was_where' originally coming from a Fortran WHERE construct
    # - 'was_type_is' originally written with the Fortran 'select type'
    #   construct with a 'type is' clause
    # - 'was_class_is' originally written with the Fortran 'select type'
    #   construct with a 'class is' clause

    @staticmethod
    def _validate_child(position, child):
        '''
        :param int position: the position to be validated.
        :param child: a child to be validated.
        :type child: :py:class:`psyclone.psyir.nodes.Node`

        :return: whether the given child and position are valid for this node.
        :rtype: bool

        '''
        return (position == 0 and isinstance(child, DataNode)) or (
            position in (1, 2) and isinstance(child, Schedule))

    @property
    def condition(self):
        ''' Return the PSyIR Node representing the conditional expression
        of this IfBlock.

        :returns: IfBlock conditional expression.
        :rtype: :py:class:`psyclone.psyir.nodes.Node`
        :raises InternalError: If the IfBlock node does not have the correct \
            number of children.
        '''
        if len(self.children) < 2:
            raise InternalError(
                f"IfBlock malformed or incomplete. It should have at least 2 "
                f"children, but found {len(self.children)}.")
        return self._children[0]

    @property
    def if_body(self):
        ''' Return the Schedule executed when the IfBlock evaluates to True.

        :returns: Schedule to be executed when IfBlock evaluates to True.
        :rtype: :py:class:`psyclone.psyir.nodes.Schedule`
        :raises InternalError: If the IfBlock node does not have the correct \
            number of children.
        '''
        if len(self.children) < 2:
            raise InternalError(
                f"IfBlock malformed or incomplete. It should have at least 2 "
                f"children, but found {len(self.children)}.")

        return self._children[1]

    @property
    def else_body(self):
        ''' If available return the Schedule executed when the IfBlock
        evaluates to False, otherwise return None.

        :returns: Schedule to be executed when IfBlock evaluates \
            to False, if it doesn't exist returns None.
        :rtype: :py:class:`psyclone.psyir.nodes.Schedule` or NoneType
        '''
        if len(self._children) == 3:
            return self._children[2]
        return None

    @staticmethod
    def create(if_condition, if_body, else_body=None):
        '''Create an IfBlock instance given valid instances of an
        if_condition, an if_body and an optional else_body.

        :param if_condition: the PSyIR node containing the if \
            condition of the if block.
        :type if_condition: :py:class:`psyclone.psyir.nodes.Node`
        :param if_body: the PSyIR nodes representing the if body of \
            the if block.
        :type if_body: List[:py:class:`psyclone.psyir.nodes.Node`]
        :param else_body: PSyIR nodes representing the else body of the \
            if block or None if there is no else body (defaults to None).
        :type else_body: Optional[List[:py:class:`psyclone.psyir.nodes.Node`]]

        :returns: an IfBlock instance.
        :rtype: :py:class:`psyclone.psyir.nodes.IfBlock`

        :raises GenerationError: if the arguments to the create method \
            are not of the expected type.

        '''
        if not isinstance(if_body, list):
            raise GenerationError(
                f"if_body argument in create method of IfBlock class should "
                f"be a list but found '{type(if_body).__name__}'.")
        if else_body is not None and not isinstance(else_body, list):
            raise GenerationError(
                f"else_body argument in create method of IfBlock class should "
                f"be a list but found '{type(else_body).__name__}'.")

        if_stmt = IfBlock()
        if_schedule = Schedule(parent=if_stmt, children=if_body)
        if else_body is not None:
            else_schedule = Schedule(parent=if_stmt, children=else_body)
            if_stmt.children = [if_condition, if_schedule, else_schedule]
        else:
            if_stmt.children = [if_condition, if_schedule]
        return if_stmt

    def __str__(self):
        name = self._text_name
        result = name + "[]\n"
        for entity in self._children:
            result += str(entity)
        result += "End " + name
        return result

    def if_else_chain(self) -> list[tuple[Node | None, Schedule]]:
        '''This method allows a chain of 'if'/'else if'/.../'else'
        statements to be viewed in its flattened form, without nesting.

        :returns: a list of condition/body pairs representing the chain.
           The condition for the final 'else' in the chain (if there is
           one) is 'None'.
        '''
        branches = [(self.condition, self.if_body)]
        if self.else_body:
            if (isinstance(self.else_body, Schedule) and
                    len(self.else_body.children) == 1 and
                    isinstance(self.else_body.children[0], IfBlock)):
                branches.extend(self.else_body.children[0].if_else_chain())
            else:
                branches.append((None, self.else_body))
        return branches

    def reference_accesses(self) -> VariablesAccessMap:
        '''
        :returns: a map of all the symbol accessed inside this node, the
            keys are Signatures (unique identifiers to a symbol and its
            structure accessors) and the values are AccessSequence
            (a sequence of AccessTypes).

        '''
        var_accesses = self.condition.reference_accesses()
        var_accesses.update(self.if_body.reference_accesses())

        if self.else_body:
            var_accesses.update(self.else_body.reference_accesses())
        return var_accesses

    def next_accesses(self) -> list[Node]:
        '''
        :returns: the nodes containing next accesses of all the symbols
            accessed within this node. For each symbol this includes every
            possible control flow until a guaranteed write is found.
        '''
        access_nodes = []
        for child in self.if_body:
            access_nodes.append(child)
        if self.else_body:
            for child in self.else_body:
                access_nodes.append(child)
        next_accesses = self._get_next_accesses(access_nodes)
        # Find all the next_accesses for the References in the condition.
        # Avoid circular import
        # pylint: disable=import-outside-toplevel
        from psyclone.psyir.tools import DefinitionUseChain
        refs = []
        # Use a single call to the DUC's to compute any next_accesses
        # from the loop's variable, start, stop and step.
        for ref in self.condition.walk(Reference):
            refs.append(ref)
        chain = DefinitionUseChain(refs)
        var_accesses = chain.find_forward_accesses()
        self._merge_accesses_dict(next_accesses, var_accesses)

        return next_accesses

    def previous_accesses(self) -> list[Node]:
        '''
        :returns: the nodes containing previous accesses of all the symbols
            accessed within this node. For each symbol this includes every
            possible control flow until a guaranteed write is found.
        '''
        access_nodes = []
        for child in self.if_body:
            access_nodes.append(child)
        if self.else_body:
            for child in self.else_body:
                access_nodes.append(child)
        prev_accesses = self._get_prev_accesses(access_nodes)
        # Find all the previous_accesses for the References in the condition.
        # Avoid circular import
        # pylint: disable=import-outside-toplevel
        from psyclone.psyir.tools import DefinitionUseChain
        refs = []
        # Use a single call to the DUC's to compute any next_accesses
        # from the loop's variable, start, stop and step.
        for ref in self.condition.walk(Reference):
            refs.append(ref)
        chain = DefinitionUseChain(refs)
        var_accesses = chain.find_backward_accesses()
        self._merge_accesses_dict(prev_accesses, var_accesses)

        return prev_accesses
