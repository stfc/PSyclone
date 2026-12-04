# -----------------------------------------------------------------------------
# SPDX-FileCopyrightText: Copyright (c) 2017-2026 Science and Technology
#                         Facilities Council
# SPDX-License-Identifier: BSD-3-Clause
# See the full LICENSE file in the project root for details.
# -----------------------------------------------------------------------------

'''
This module provides the implementation of ParallelRegionTrans

'''
import logging
from abc import ABC, abstractmethod
from collections.abc import Iterable

from psyclone import psyGen
from psyclone.psyir.nodes import CodeBlock, Node, RegionDirective, Return
from psyclone.psyir.symbols import DataSymbol
from psyclone.psyir.transformations.region_trans import RegionTrans
from psyclone.psyir.transformations.transformation_error import (
    TransformationError,
)
from psyclone.utils import transformation_documentation_wrapper


@transformation_documentation_wrapper
class ParallelRegionTrans(RegionTrans, ABC):
    '''
    Base class for transformations that create a parallel region.

    '''
    # The types of node that must be excluded from the section of PSyIR
    # being transformed.
    excluded_node_types = (CodeBlock, Return, psyGen.HaloExchange)

    def __init__(self):
        # Holds the class instance or create call for the type of
        # parallel region to generate
        self._directive_factory = None
        super().__init__()

    @abstractmethod
    def __str__(self) -> str:
        '''
        :returns: a string explaining what this transformation does.

        '''

    def _check_symbol_table_vars(
            self, region_node: RegionDirective,
            force_private: Iterable[str] = ()) -> set[DataSymbol]:
        '''
        Check that the symbol table of the provided region node contains the
        variable variables in the provided list. Return a set of DataSymbols.

        This is intended to be used as part of privatising the variables
        contained in the list for the provided region in the child classes.
        '''
        explicitly_private_symbols = set()

        for symbol_name in force_private:
            sym = None
            try:
                sym = region_node.scope.symbol_table.lookup(
                    symbol_name.lower())
            except KeyError as err:
                # This is not an error, but we will log the missed string
                logger = logging.getLogger(__name__)
                logger.warning(
                    f"Error: {err} This has been provided with the "
                    f"'{symbol_name}' in the 'force_private' option, "
                    "but there is no such symbol in this scope.")
            if sym:
                explicitly_private_symbols.add(sym)

        return explicitly_private_symbols

    def validate(self, nodes: list[Node], options=None, **kwargs):
        # pylint: disable=arguments-renamed
        '''
        Check that the supplied list of Nodes are eligible to be
        put inside a parallel region.

        :param list nodes: list of nodes to put into a parallel region
        :param options: a dictionary with options for transformations.

        :raises TransformationError: if the supplied nodes are not all
            children of the same parent (siblings).

        '''
        node_list = self.get_node_list(nodes)

        node_parent = node_list[0].parent

        for child in node_list:
            if child.parent is not node_parent:
                raise TransformationError(
                    f"Error in {self.name} transformation: supplied nodes are "
                    f"not children of the same parent.")
        # TODO #2668: Remove options.
        super().validate(node_list, options, **kwargs)

    def apply(self, nodes: list[Node], options=None, **kwargs):
        # pylint: disable=arguments-renamed
        '''
        Apply this transformation to a subset of the nodes within a
        schedule - i.e. enclose the specified Loops in the
        schedule within a single parallel region.

        :param nodes: a single Node or a list of Nodes.
        :param options: a dictionary with options for transformations.
        :type options: Optional[Dict[str, Any]]

        '''

        # Check whether we've been passed a list of nodes or just a
        # single node. If the latter then we create ourselves a
        # list containing just that node.
        node_list = self.get_node_list(nodes)
        # TODO #2668: Remove options.
        self.validate(node_list, options, **kwargs)

        # Keep a reference to the parent of the nodes that are to be
        # enclosed within a parallel region. Also keep the index of
        # the first child to be enclosed as that will become the
        # position of the new !$omp parallel directive.
        node_parent = node_list[0].parent
        node_position = node_list[0].position

        # Create the parallel directive as a child of the
        # parent of the nodes being enclosed and with those nodes
        # as its children.
        # pylint: disable=not-callable
        directive = self._directive_factory(
            children=[node.detach() for node in node_list])

        # Add the region directive as a child of the parent
        # of the nodes being enclosed and at the original location
        # of the first of these nodes
        node_parent.addchild(directive, index=node_position)
