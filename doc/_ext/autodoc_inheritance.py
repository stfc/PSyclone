# -----------------------------------------------------------------------------
# SPDX-FileCopyrightText: Copyright (c) 2026 Science and Technology
#                         Facilities Council
# SPDX-License-Identifier: BSD-3-Clause
# See the full LICENSE file in the project root for details.
# -----------------------------------------------------------------------------

'''Add inheritance diagrams to classes documented by Sphinx autodoc.'''

from sphinx.application import Sphinx
from sphinx.ext.autodoc import Options


def add_inheritance_diagram(app: Sphinx, what: str, name: str, obj: object,
                            options: Options, lines: list[str]) -> None:
    '''Add inheritance diagrams to module-level classes discovered by autodoc.

    Sphinx's inheritance directive cannot import classes nested inside other
    classes, so only module-level entries receive diagrams.

    :param app: the Sphinx application.
    :param what: the type of object being documented.
    :param name: the fully qualified name of the object.
    :param obj: the object being documented.
    :param options: the options supplied to the autodoc directive.
    :param lines: the docstring lines to extend in place.

    '''
    if (what in ("class", "exception")
            and name.rpartition(".")[0] == obj.__module__):
        lines.extend([
            "",
            ".. rubric:: Inheritance",
            "",
            f".. inheritance-diagram:: {name}",
            "   :parts: 1",
            "",
        ])


def setup(app: Sphinx) -> dict[str, bool]:
    '''Register the inheritance diagram handler and its dependencies.

    :param app: the Sphinx application.

    :returns: the extension's parallel-build safety metadata.

    '''
    app.setup_extension('sphinx.ext.autodoc')
    app.setup_extension('sphinx.ext.inheritance_diagram')
    app.connect('autodoc-process-docstring', add_inheritance_diagram)
    return {'parallel_read_safe': True, 'parallel_write_safe': True}
