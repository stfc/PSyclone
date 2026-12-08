# -----------------------------------------------------------------------------
# SPDX-FileCopyrightText: Copyright (c) 2023-2026 Science and Technology
#                         Facilities Council
# SPDX-License-Identifier: BSD-3-Clause
# See the full LICENSE file in the project root for details.
# -----------------------------------------------------------------------------

'''This module implements tests for the generic utility functions.'''
import psyclone
import inspect
import importlib
import pkgutil
import ast
import textwrap

import builtins
import pytest
import runpy
import sys
from typing import Union


from psyclone import utils
from psyclone.errors import InternalError
from psyclone.transformations import Transformation
from psyclone.utils import (
    a_or_an, parse_kwargs,
    transformation_documentation_wrapper,
    stringify_annotation, within_virtual_env,
)


def test_all_transformation_validate_calls_super():
    '''Every Transformation validate override must call super().validate().
    This is important to check that the 'options' deprecated warning will
    be triggered if any option dictionary is provided

    This checks syntax, not whether every execution path reaches the call.
    No transformation is instantiated and no validate method is executed.
    '''
    # TODO #2668: This test is unnecessary once options dicts are removed.
    packages = [psyclone]

    # Collect all transformation classes
    classes = set()
    while packages:
        package = packages.pop()
        for info in pkgutil.iter_modules(package.__path__,
                                         package.__name__ + "."):
            if info.name == "psyclone.tests":
                # Skip Dummy Transformations inside the tests
                continue
            module = importlib.import_module(info.name)
            if info.ispkg:
                packages.append(module)
            for _, cls in inspect.getmembers(module, inspect.isclass):
                if (cls is not Transformation and
                        issubclass(cls, Transformation) and
                        cls.__module__ == module.__name__ and
                        "validate" in cls.__dict__):
                    classes.add(cls)

    missing = []
    for cls in classes:
        # Explore the source of each class validate method to ensure that a
        # super().validate call is found.
        source = textwrap.dedent(inspect.getsource(cls.__dict__["validate"]))
        method = ast.parse(source).body[0]
        pending = list(method.body)
        found = False
        while pending:
            node = pending.pop()
            if isinstance(node, (ast.FunctionDef, ast.AsyncFunctionDef,
                                 ast.ClassDef, ast.Lambda)):
                continue
            if (isinstance(node, ast.Call) and
                    isinstance(node.func, ast.Attribute) and
                    node.func.attr == "validate" and
                    isinstance(node.func.value, ast.Call) and
                    isinstance(node.func.value.func, ast.Name) and
                    node.func.value.func.id == "super"):
                found = True
                break
            pending.extend(ast.iter_child_nodes(node))
        if not found:  # pragma: no cover
            missing.append(f"{cls.__module__}.{cls.__qualname__}")

    assert not missing, ("validate() overrides missing super().validate():\n" +
                         "\n".join(sorted(missing)))


def test_within_virtual_env(monkeypatch):
    '''Test the 'within_virtual_env' function. We need to monkeypatch as
    there is no way to control what environment we are in.

    '''
    # There is a 'real_prefix' attribute.
    monkeypatch.setattr(sys, 'real_prefix', "real_prefix", raising=False)
    assert within_virtual_env()
    # There is no 'real_prefix' attribute. There is a 'base_prefix'
    # attribute with a different name to the 'prefix' attribute.
    monkeypatch.delattr(sys, 'real_prefix')
    monkeypatch.setattr(sys, 'base_prefix', "base_prefix", raising=False)
    monkeypatch.setattr(sys, 'prefix', "prefix")
    assert within_virtual_env()
    # There is no 'real_prefix' attribute. There is a 'base_prefix'
    # attribute with the same name to the 'prefix' attribute.
    monkeypatch.setattr(sys, 'base_prefix', "prefix")
    assert not within_virtual_env()
    # There are no 'real_prefix' or 'base_prefix' attributes.
    monkeypatch.delattr(sys, 'base_prefix')
    assert not within_virtual_env()


def test_a_or_an():
    '''Test the a_or_an() function.'''
    assert a_or_an("Aardvark") == "an"
    assert a_or_an("aardvark") == "an"
    assert a_or_an("honor") == "an"
    assert a_or_an("real") == "a"
    assert a_or_an("integer") == "an"
    assert a_or_an("logical") == "a"
    # Test remaining vowels.
    for vowel in ["e", "o", "u"]:
        assert a_or_an(vowel) == "an"


def test_transformation_doc_wrapper_non_transformation():
    '''Test the transformation_doc_wrapper throws an error if provided
    a non-Transformation class.'''
    with pytest.raises(InternalError) as excinfo:
        transformation_documentation_wrapper(int)

    assert ("transformation_documentation_wrapper expected a Transformation "
            "but got 'int'" in str(excinfo.value))


def test_transformation_doc_wrapper_single_inheritance():
    '''Test the transformation_doc_wrapper.'''

    # Create base transformation class
    @transformation_documentation_wrapper(inherit=False)
    class BaseTrans(Transformation):

        def validate(self, node, opt1, opt2, **kwargs):
            '''
            Super validate docstring
            '''

        def apply(self, node, opt1: bool = False, opt2=None, **kwargs):
            '''
            Super apply docstring

            :param opt1: opt1 docstring.
            :param opt2: opt2 docstring.
            :type opt2: opt2 type.
            '''

    @transformation_documentation_wrapper(inherit=False)
    class InheritingTrans(BaseTrans):

        def validate(self, node, opt3, **kwargs):
            '''
            Sub validate docstring
            '''

        def apply(self, node, opt3: int = 1, **kwargs):
            '''
            Sub apply docstring

            :param opt3: opt3 docstring.
            '''

    assert ":param bool opt1: opt1 docstring." in BaseTrans.validate.__doc__
    assert ":param opt2: opt2 docstring." in BaseTrans.validate.__doc__
    assert ":type opt2: opt2 type." in BaseTrans.validate.__doc__

    # Test that the option worked correctly.
    assert (":param int opt3: opt3 docstring." in
            InheritingTrans.validate.__doc__)

    transformation_documentation_wrapper(InheritingTrans, inherit=True)

    assert (":param bool opt1: opt1 docstring." in
            InheritingTrans.validate.__doc__)
    assert ":param opt2: opt2 docstring." in InheritingTrans.validate.__doc__
    assert ":type opt2: opt2 type." in InheritingTrans.validate.__doc__
    assert ":param bool opt1: opt1 docstring." in InheritingTrans.apply.__doc__
    assert ":param opt2: opt2 docstring." in InheritingTrans.apply.__doc__
    assert ":type opt2: opt2 type." in InheritingTrans.apply.__doc__

    assert "Super apply docstring" not in InheritingTrans.apply.__doc__


def test_transformation_doc_wrapper_multi_inheritance():
    '''Test the transformation_doc_wrapper.'''

    # Create a base transformation class
    class BaseTrans1(Transformation):

        def validate(self, node, opt1, **kwargs):
            '''
            Super validate docstring
            '''

        def apply(self, node, opt1: bool = False, **kwargs):
            '''
            Super apply docstring

            :param opt1: opt1 docstring.
            '''

    # Create a base transformation class
    class BaseTrans2(Transformation):

        def validate(self, node, opt2, **kwargs):
            '''
            Super validate docstring
            '''

        def apply(self, node, opt2: bool = False, **kwargs):
            '''
            Super apply docstring

            :param bool opt2: opt2 docstring.
            '''

    class InheritingTrans(BaseTrans1, BaseTrans2):

        def validate(self, node, opt3, **kwargs):
            '''
            Sub validate docstring
            '''

        def apply(self, node, opt3: int = 1, **kwargs):
            '''
            Sub apply docstring

            :param opt3: opt3 docstring.
            '''

    transformation_documentation_wrapper(
        InheritingTrans,
        inherit=[BaseTrans1, BaseTrans2]
    )
    assert "param bool opt1: opt1 docstring." in InheritingTrans.apply.__doc__
    assert "param bool opt2: opt2 docstring." in InheritingTrans.apply.__doc__
    assert ("param bool opt1: opt1 docstring."
            in InheritingTrans.validate.__doc__)
    assert ("param bool opt2: opt2 docstring." in
            InheritingTrans.validate.__doc__)


def test_transformation_doc_wrapper_no_docstring():
    '''
    Test the transformation doc wrapper doesn't break when there are no
    docstrings or arguments.
    '''

    # No docstrings so need pass and coverage of pass...
    class BaseTrans(Transformation):

        def apply(self, node, **kwargs):
            pass

        def validate(self, node):
            pass

    class InheritingTrans(BaseTrans):

        def validate(self, node):
            pass

        def apply(self, node, **kwargs):
            pass

    transformation_documentation_wrapper(
            InheritingTrans,
            inherit=True
    )

    # Need coverage for BaseTrans
    instance = BaseTrans()
    instance.validate(None)
    instance.apply(None)

    # Need coverage for InheritingTrans
    instance = InheritingTrans()
    instance.validate(None)
    instance.apply(None)


def test_transformation_doc_wrapper_uninheritable():
    '''Test the transformation doc wrapper doesn't inherit parameters'
    docstrings that are defined in the _uninheritable_args list.'''

    # Create a base transformation class
    class BaseTrans(Transformation):

        def validate(self, node, opt1, opt2, **kwargs):
            '''
            Super validate docstring
            '''

        def apply(self, node, opt1: bool = False, opt2=None,
                  options=None, **kwargs):
            '''
            Super apply docstring

            :param opt1: opt1 docstring.
            :param opt2: opt2 docstring.
            :type opt2: opt2 type.
            :param options: options dictionary.
            :type options: dict
            '''

    # Create a second base transformation class to test multiple
    # inheritance.
    class BaseTrans2(Transformation):

        def validate(self, node, opt2, **kwargs):
            '''
            Super validate docstring
            '''

        def apply(self, node, opt2: bool = False, options=None, **kwargs):
            '''
            Super apply docstring

            :param bool opt2: opt2 docstring.
            :param options: options dictionary.
            :type options: dict
            '''

    class InheritingTrans1(BaseTrans):

        def validate(self, node, opt3, **kwargs):
            '''
            Sub validate docstring
            '''

        def apply(self, node, opt3: int = 1, **kwargs):
            '''
            Sub apply docstring

            :param opt3: opt3 docstring.
            '''

    # Test that the options parameter docstring is not inherited from the
    # superclass.
    transformation_documentation_wrapper(InheritingTrans1, inherit=True)
    assert ":param options:" not in InheritingTrans1.apply.__doc__

    # Class to test multiple inheritance behaviour.
    class InheritingTrans2(BaseTrans, BaseTrans2):

        def validate(self, node, opt3, **kwargs):
            '''
            Sub validate docstring
            '''

        def apply(self, node, opt3: int = 1, **kwargs):
            '''
            Sub apply docstring

            :param opt3: opt3 docstring.
            '''

    # Test that the options parameter docstring is not inherited from either
    # of the superclasses.
    transformation_documentation_wrapper(
        InheritingTrans2,
        inherit=[BaseTrans, BaseTrans2]
    )
    assert ":param options:" not in InheritingTrans2.apply.__doc__


def test_stringify_annotation():
    '''Test the stringify_annotation method does as expected.'''

    # Basic type
    assert stringify_annotation(bool) == "bool"
    # Cover both modern and legacy union representations.
    assert stringify_annotation(bool | int) == "bool | int"
    assert stringify_annotation(Union[bool, int]) in [  # noqa: UP007
        "typing.Union[bool, int]", "bool | int"
    ]
    # Type elipses (Python 3.9 truncates them)
    assert stringify_annotation(tuple[int, ...]) in [
        "tuple[int, ...]", "tuple"
    ]
    # Custom class
    assert stringify_annotation(Transformation) == "Transformation"
    # Fordward declaration of custom class
    assert stringify_annotation("Transformation") == "Transformation"


def test_transformation_doc_wrapper_subtrans():
    '''Test the transformation doc wrapper works correctly for
    subtransformations.'''

    class SubTrans1(Transformation):

        def validate(self, node, opt3, **kwargs):
            '''
            Sub validate docstring
            '''

        def apply(self, node, opt3=1, **kwargs):
            '''
            Sub apply docstring

            :param opt3: opt3 docstring.
            :type opt3: int
            '''

    class SubTrans2(Transformation):

        def validate(self, node, opt3, **kwargs):
            '''
            Sub validate docstring
            '''

        def apply(self, node, opt3: int = 1, **kwargs):
            '''
            Sub apply docstring

            :param opt3: opt3 docstring.
            '''

    # Create a base transformation class
    @transformation_documentation_wrapper(add_subtransformations=False)
    class BaseTrans(Transformation):
        _SUB_TRANSFORMATIONS = [SubTrans1, SubTrans2]

        def validate(self, node, **kwargs):
            '''
            Super validate docstring
            '''

        def apply(self, node, opt1: bool = False, opt2=None,
                  **kwargs):
            '''
            Super apply docstring

            :param opt1: opt1 docstring.
            :param opt2: opt2 docstring.
            :type opt2: opt2 type.
            '''

    # With add_subtransformations=False we shouldn't get any of the SubTrans
    # arguments.
    assert "opt3" not in BaseTrans.apply.__doc__

    # Create a base transformation class
    @transformation_documentation_wrapper()
    class BaseTrans(Transformation):
        _SUB_TRANSFORMATIONS = [SubTrans1, SubTrans2]

        def validate(self, node, **kwargs):
            '''
            Super validate docstring
            '''

        def apply(self, node, opt1: bool = False, opt2=None,
                  **kwargs):
            '''
            Super apply docstring

            :param opt1: opt1 docstring.
            :param opt2: opt2 docstring.
            :type opt2: opt2 type.
            '''

    # Disable some flake8 for this string, as empty lines in output
    # contain whitespace.
    correct = """    Super apply docstring\n    \n    \n\
    :param opt1: opt1 docstring.
    :param opt2: opt2 docstring.
    :type opt2: opt2 type.
    :param opt3: (Option provided for SubTrans1) opt3 docstring.
    :type opt3: int
    :param int opt3: (Option provided for SubTrans2) opt3 docstring.\
"""
    assert correct in BaseTrans.apply.__doc__

    # Test behaviour still is consistant with inherit=False
    @transformation_documentation_wrapper(inherit=False)
    class BaseTrans(Transformation):
        _SUB_TRANSFORMATIONS = [SubTrans1, SubTrans2]

        def validate(self, node, **kwargs):
            '''
            Super validate docstring
            '''

        def apply(self, node, opt1: bool = False, opt2=None,
                  **kwargs):
            '''
            Super apply docstring

            :param opt1: opt1 docstring.
            :param opt2: opt2 docstring.
            :type opt2: opt2 type.
            '''

    correct = """Super apply docstring\n    \n    \n\
    :param opt1: opt1 docstring.
    :param opt2: opt2 docstring.
    :type opt2: opt2 type.
    :param opt3: (Option provided for SubTrans1) opt3 docstring.
    :type opt3: int
    :param int opt3: (Option provided for SubTrans2) opt3 docstring."""
    assert correct in BaseTrans.apply.__doc__


@pytest.mark.parametrize("kwargs, expected",
                         [("", {}),
                          ("'a':1", {'a': 1}),
                          ("'a':1,", {'a': 1}),
                          ("'b': {1: 2}", {'b': {1: 2}}),
                          ("'l': [1,2]", {'l': [1, 2]}),
                          ("a:1", {'a': 1}),
                          ("a:1,", {'a': 1}),
                          ("b: {1: 2}", {'b': {1: 2}}),
                          ("l: [1,2]", {'l': [1, 2]}),
                          ])
def test_parse_kwargs(kwargs, expected):
    """
    Test that the parsing function for user-specific script options
    work as expected.

    :param kwargs: the input string for the command line
    """
    result = parse_kwargs(kwargs)
    assert result == expected


@pytest.mark.parametrize("kwargs", ["[1,2]", "{1:2}", "a=1", 123])
def test_parse_kwargs_errors_invalid(kwargs):
    """
    Test that the parsing function for user-specific script options
    raises the expected errors for malformed arguments. Note that e.g.
    '{[1,2]}' (which is what kwargs are parsed as) is not a valid python
    expression since the list is not hash-able.

    :param kwargs: the input string for the command line
    """
    with pytest.raises(ValueError) as err:
        parse_kwargs(kwargs)

    assert (f"Invalid syntax for keyword arguments '{kwargs}'."
            == str(err.value))


@pytest.mark.parametrize("kwargs", ["1", "'a'"])
def test_parse_kwargs_errors_wrong_type(kwargs):
    """
    Test that the parsing function for user-specific script options
    raises the expected errors for arguments that are valid python,
    but do not represent a dictionary (e.g. {1} represents a set,
    while {1:1} would be a dictionary).

    :param kwargs: the input string for the command line
    """
    with pytest.raises(ValueError) as err:
        parse_kwargs(kwargs)

    assert (f"Invalid syntax for keyword arguments '{kwargs}'. It was parsed "
            f"as 'set', not as a dictionary." == str(err.value))


def test_colored_fallback_without_termcolor(monkeypatch):
    '''Exercise the fallback implementation of ``colored`` when termcolor
    cannot be imported.

    '''
    original_import = builtins.__import__

    def fake_import(name, *args, **kwargs):
        '''Raise ImportError only for termcolor.'''
        if name == "termcolor":
            raise ImportError("termcolor unavailable")
        return original_import(name, *args, **kwargs)

    monkeypatch.setattr(builtins, "__import__", fake_import)
    module_globals = runpy.run_path(utils.__file__)
    assert module_globals["colored"]("text", "green") == "text"
