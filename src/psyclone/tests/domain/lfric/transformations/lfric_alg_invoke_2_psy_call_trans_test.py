# -----------------------------------------------------------------------------
# SPDX-FileCopyrightText: Copyright (c) 2022-2026 Science and Technology
#                         Facilities Council
# SPDX-License-Identifier: BSD-3-Clause
# See the full LICENSE file in the project root for details.
# -----------------------------------------------------------------------------

''' Module containing pytest unit tests for the LFRicAlgInvoke2PSyCallTrans
transformation.

'''
from dataclasses import replace

import pytest

from psyclone.domain.common.kernel import KernelContainer
from psyclone.domain.gocean.kernel import GOceanFieldArgMetadata, GOceanKernelMetadata
from psyclone.domain.lfric.algorithm import (
    LFRicAlgorithmInvokeCall,
    LFRicBuiltinFunctorFactory,
    LFRicFunctor,
)
from psyclone.domain.lfric.kernel import (
    FieldArgMetadata,
    LFRicKernelMetadata,
    MetaFuncsArgMetadata,
)
from psyclone.domain.lfric.lfric_builtins import BUILTIN_MAP
from psyclone.domain.lfric.transformations import (
    LFRicAlgInvoke2PSyCallTrans,
    LFRicAlgTrans,
)
from psyclone.errors import GenerationError, InternalError
from psyclone.psyir.nodes import (
    Call,
    Container,
    FileContainer,
    Literal,
    Reference,
    Routine,
)
from psyclone.psyir.symbols import (
    DataTypeSymbol,
    RoutineSymbol,
    ScalarType,
    Symbol,
    SymbolTable,
)
from psyclone.psyir.transformations import TransformationError


def test_lfai2psycall_validate():
    '''Test the validate() method of the LFRicAlgInvoke2PSyCallTrans
    class.

    '''
    # Wrong arg type
    trans = LFRicAlgInvoke2PSyCallTrans()
    with pytest.raises(TransformationError) as err:
        trans.validate(None)
    assert ("The supplied call argument should be an "
            "`LFRicAlgorithmInvokeCall` node but found 'NoneType'"
            in str(err.value))

    # No metadata internal TypeError
    call = LFRicAlgorithmInvokeCall.create(
        RoutineSymbol("mysub"), [], 0)
    with pytest.raises(TransformationError) as err:
        trans.validate(call)
    assert ("A dictionary containing LFRic kernel PSyIR must be passed into "
            "the LFRicAlgInvoke2PSyCallTrans transformation but this was not "
            "found." in str(err.value))

    # No metadata internal KeyError
    with pytest.raises(TransformationError) as err:
        # TODO #2668: Remove options from transformations
        trans.validate(call, options={"dummy": "dummy"})
    assert ("A dictionary containing LFRic kernel PSyIR must be passed into "
            "the LFRicAlgInvoke2PSyCallTrans transformation but this was not "
            "found." in str(err.value))

    # kernels not a dictionary
    with pytest.raises(TransformationError) as err:
        trans.validate(call, kernels=None)
    assert ("A dictionary containing LFRic kernel PSyIR must be passed into "
            "the LFRicAlgInvoke2PSyCallTrans transformation but this was not "
            "found." in str(err.value))

    # kernels entry index not found
    data_type_symbol = DataTypeSymbol("kern_type", ScalarType.real_type())
    arguments = [Reference(Symbol("arg1"))]
    kernel_functor = LFRicFunctor.create(data_type_symbol, arguments)
    call = LFRicAlgorithmInvokeCall.create(
        RoutineSymbol("mysub"), [kernel_functor], 0)
    with pytest.raises(TransformationError) as err:
        trans.validate(call, kernels={None: None})
    assert ("The 'kernels' option must be a dictionary containing LFRic "
            "kernel PSyIR indexed by the id's of the associated kernel "
            "functors, but the id for kernel functor 'kern_type' was not "
            "found." in str(err.value))

    # kernels entry value invalid
    with pytest.raises(TransformationError) as err:
        trans.validate(call, kernels={id(kernel_functor): None})
    assert ("A PSyIR Container (an LFRic kernel module) was expected, but "
            "found 'NoneType'." in str(err.value))

    # no KernelContainer in PSyIR
    psyir = Container.create("mymod", SymbolTable(), [])
    with pytest.raises(TransformationError) as err:
        trans.validate(call, kernels={id(kernel_functor): psyir})
    assert ("LFRic kernel PSyIR should contain a KernelContainer as "
            "the root or first child of the root but this was not found."
            in str(err.value))

    # Invalid number of arguments (metadata expects 2 but kernel functor has 1)
    metadata = LFRicKernelMetadata(
        operates_on="cell_column",
        meta_args=[FieldArgMetadata("gh_real", "gh_write", "w3"),
                   FieldArgMetadata("gh_real", "gh_read", "w3")],
        procedure_name="kernel_code",
        name="kernel_type")
    psyir = KernelContainer.create(
        "kernel_mod", metadata, SymbolTable(), [])
    with pytest.raises(GenerationError) as err:
        trans.validate(call, kernels={id(kernel_functor): psyir})
    assert ("The invoke kernel functor 'kern_type' has 1 arguments, but the "
            "kernel metadata expects there to be 2 arguments."
            in str(err.value))

    # OK
    metadata = LFRicKernelMetadata(
        operates_on="cell_column",
        meta_args=[FieldArgMetadata("gh_real", "gh_write", "w3")],
        procedure_name="kernel_code",
        name="kernel_type")
    psyir = KernelContainer.create(
        "kernel_mod", metadata, SymbolTable(), [])
    routine = Routine.create("test", children=[call])
    # Parent validation must reject an invoke without its symbol.
    with pytest.raises(InternalError, match="No 'invoke' symbol found"):
        trans.validate(call, kernels={id(kernel_functor): psyir})
    routine.symbol_table.add(RoutineSymbol("invoke"))
    trans.validate(call, kernels={id(kernel_functor): psyir})


def test_lfai2psycall_get_metadata():
    '''Test the _get_metadata() utility method.'''

    # Not PSyIR Container
    trans = LFRicAlgInvoke2PSyCallTrans()
    with pytest.raises(TransformationError) as info:
        trans._get_metadata(None)
    assert ("A PSyIR Container (an LFRic kernel module) was expected, but "
            "found 'NoneType'." in str(info.value))

    # Not LFRic Kernel
    with pytest.raises(TransformationError) as info:
        trans._get_metadata(Container.create("mymod", SymbolTable(), []))
    assert ("LFRic kernel PSyIR should contain a KernelContainer as "
            "the root or first child of the root but this was not found."
            in str(info.value))

    # OK root is a KernelContainer
    metadata = LFRicKernelMetadata(
        operates_on="cell_column",
        meta_args=[FieldArgMetadata("gh_real", "gh_write", "w3")],
        procedure_name="kernel_code",
        name="kernel_type")
    psyir = KernelContainer.create(
        "kernel_mod", metadata, SymbolTable(), [])
    assert trans._get_metadata(psyir) is metadata

    # OK root.children[0] is a KernelContainer
    psyir = FileContainer.create("file", SymbolTable(), [psyir])
    assert trans._get_metadata(psyir) is metadata


@pytest.mark.parametrize("wrapped", [False, True])
def test_get_metadata_rejects_other_dsl(wrapped):
    """LFRic transformations reject GOcean metadata in a shared container."""
    metadata = GOceanKernelMetadata(
        "go_all_pts", "go_offset_sw",
        (GOceanFieldArgMetadata("go_read", "go_ct"),),
        "ocean_code", "ocean_type")
    kernel = KernelContainer.create(
        "ocean_mod", metadata, SymbolTable(), [])
    if wrapped:
        kernel = FileContainer.create("file", SymbolTable(), [kernel])
    with pytest.raises(TransformationError, match=(
        r"Expected LFRicKernelMetadata but found 'GOceanKernelMetadata'\."
    )):
        LFRicAlgInvoke2PSyCallTrans._get_metadata(kernel)


# pylint: disable=too-many-statements
def test_lfai2psycall_get_arguments():
    '''Test the get_arguments() method.'''

    # check_arg=True: Invalid number of arguments (metadata expects 2
    # but kernel functor has 1)
    trans = LFRicAlgInvoke2PSyCallTrans()
    data_type_symbol = DataTypeSymbol("kern_type", ScalarType.real_type())
    arguments = [Reference(Symbol("arg1"))]
    kernel_functor = LFRicFunctor.create(data_type_symbol, arguments)
    call = LFRicAlgorithmInvokeCall.create(
        RoutineSymbol("mysub"), [kernel_functor], 0)
    metadata = LFRicKernelMetadata(
        operates_on="cell_column",
        meta_args=[FieldArgMetadata("gh_real", "gh_write", "w3"),
                   FieldArgMetadata("gh_real", "gh_read", "w3")],
        procedure_name="kernel_code",
        name="kernel_type")
    psyir = KernelContainer.create(
        "kernel_mod", metadata, SymbolTable(), [])
    with pytest.raises(GenerationError) as err:
        trans.get_arguments(
            call, kernels={id(kernel_functor): psyir},
            check_args=True)
    assert ("The invoke kernel functor 'kern_type' has 1 arguments, but the "
            "kernel metadata expects there to be 2 arguments."
            in str(err.value))

    # OK
    metadata = replace(
        metadata,
        meta_args=(FieldArgMetadata("gh_real", "gh_write", "w3"),))
    psyir = KernelContainer.create(
        "kernel_mod", metadata, SymbolTable(), [])
    args = trans.get_arguments(
        call, kernels={id(kernel_functor): psyir})
    assert len(args) == 1
    assert isinstance(args[0], Reference)
    assert args[0].name == "arg1"

    # OK, multi-kern
    data_type_symbol = DataTypeSymbol("kern2_type", ScalarType.real_type())
    arguments = [Reference(Symbol("arg1")), Reference(Symbol("arg2"))]
    kernel_functor2 = LFRicFunctor.create(data_type_symbol, arguments)
    kernel_functor1 = kernel_functor.copy()
    call = LFRicAlgorithmInvokeCall.create(
        RoutineSymbol("mysub"), [kernel_functor1, kernel_functor2], 0)
    metadata2 = LFRicKernelMetadata(
        operates_on="cell_column",
        meta_args=[FieldArgMetadata("gh_real", "gh_write", "w3"),
                   FieldArgMetadata("gh_real", "gh_read", "w3")],
        procedure_name="kernel2_code",
        name="kernel2_type")
    psyir2 = KernelContainer.create(
        "kernel2_mod", metadata2, SymbolTable(), [])
    args = trans.get_arguments(
        call, kernels={id(kernel_functor1): psyir,
                       id(kernel_functor2): psyir2})
    assert len(args) == 2
    assert isinstance(args[0], Reference)
    assert args[0].name == "arg1"
    assert isinstance(args[1], Reference)
    assert args[1].name == "arg2"

    # OK, stencil and qr
    arguments = [Reference(Symbol("arg1")), Reference(Symbol("arg2")),
                 Reference(Symbol("stencil1")), Reference(Symbol("stencil2")),
                 Reference(Symbol("qr")), Reference(Symbol("qr2"))]
    kernel_functor = LFRicFunctor.create(data_type_symbol, arguments)
    call = LFRicAlgorithmInvokeCall.create(
        RoutineSymbol("mysub"), [kernel_functor], 0)
    metadata = replace(
        metadata,
        meta_args=(
            FieldArgMetadata("gh_real", "gh_write", "w3"),
            FieldArgMetadata(
                "gh_real", "gh_read", "w3", stencil="xory1d")),
        meta_funcs=(MetaFuncsArgMetadata("w3", basis_function=True),),
        shapes=("gh_quadrature_xyoz", "gh_quadrature_face"))
    psyir = KernelContainer.create(
        "kernel_mod", metadata, SymbolTable(), [])
    args = trans.get_arguments(
        call, kernels={id(kernel_functor): psyir})
    assert len(args) == 6
    assert isinstance(args[0], Reference)
    assert args[0].name == "arg1"
    assert isinstance(args[1], Reference)
    assert args[1].name == "arg2"
    assert isinstance(args[2], Reference)
    assert args[2].name == "stencil1"
    assert isinstance(args[3], Reference)
    assert args[3].name == "stencil2"
    assert isinstance(args[4], Reference)
    assert args[4].name == "qr"
    assert isinstance(args[5], Reference)
    assert args[5].name == "qr2"

    # error stencil
    arguments = [Reference(Symbol("arg1")),
                 Reference(Symbol("arg2")),
                 Reference(Symbol("stencil1")),
                 Literal("1", ScalarType.integer_type()),
                 Reference(Symbol("qr"))]
    kernel_functor = LFRicFunctor.create(data_type_symbol, arguments)
    call = LFRicAlgorithmInvokeCall.create(
        RoutineSymbol("mysub"), [kernel_functor], 0)
    with pytest.raises(GenerationError) as info:
        _ = trans.get_arguments(
            call, kernels={id(kernel_functor): psyir})
    assert ("A literal is not a valid value for a stencil direction, but "
            "found '1' for field 'arg2'." in str(info.value))

    # OK builtin
    builtin_factory = LFRicBuiltinFunctorFactory.get()
    builtin_functor = builtin_factory.create(
        "setval_x", SymbolTable(),
        [Reference(Symbol("arg1")), Reference(Symbol("arg2"))])
    call = LFRicAlgorithmInvokeCall.create(
        RoutineSymbol("mysub"), [builtin_functor], 0)
    args = trans.get_arguments(call)
    assert len(args) == 2
    assert isinstance(args[0], Reference)
    assert args[0].name == "arg1"
    assert isinstance(args[1], Reference)
    assert args[1].name == "arg2"


def test_lfai2psycall_apply(fortran_reader):
    ''' Test the apply() method of the LFRicAlgInvoke2PSyCallTrans
    class. '''
    code = (
        "subroutine alg1()\n"
        "  use kern_mod, only : kernel_type\n"
        "  use field_mod, only : field_type\n"
        "  type(field_type) :: field1\n"
        "  call invoke(kernel_type(field1))\n"
        "end subroutine alg1\n")
    psyir = fortran_reader.psyir_from_source(code)
    alg_trans = LFRicAlgTrans()
    alg_trans.apply(psyir)
    aic = psyir.walk(LFRicAlgorithmInvokeCall)[0]
    trans = LFRicAlgInvoke2PSyCallTrans()
    metadata = LFRicKernelMetadata(
        operates_on="cell_column",
        meta_args=[FieldArgMetadata("gh_real", "gh_write", "w3")],
        procedure_name="kernel_code",
        name="kernel_type")
    kernel_psyir = KernelContainer.create(
        "kernel_mod", metadata, SymbolTable(), [])
    trans.apply(aic, kernels={id(aic.arguments[0]): kernel_psyir})
    assert psyir.walk(LFRicAlgorithmInvokeCall) == []
    calls = psyir.walk(Call)
    assert len(calls) == 1
    assert isinstance(calls[0].routine.symbol, RoutineSymbol)
    assert calls[0].routine.name == "invoke_0_kernel_type"
    routine = psyir.walk(Routine)[0]
    assert "invoke" not in routine.symbol_table._symbols


def test_lfai2psycall_builtin_apply(fortran_reader):
    ''' Test the apply() method of the LFRicAlgInvoke2PSyCallTrans class
    when there is a builtin kernel. '''
    code = (
        "subroutine alg1()\n"
        "  use constants_mod, only: r_def\n"
        "  use kern_mod, only : kern\n"
        "  use field_mod, only : field_type\n"
        "  type(field_type) :: field1\n"
        "  call invoke(setval_c(field1, 1.0_r_def), kern(field1))\n"
        "end subroutine alg1\n")
    psyir = fortran_reader.psyir_from_source(code)
    alg_trans = LFRicAlgTrans()
    alg_trans.apply(psyir)
    aic = psyir.walk(LFRicAlgorithmInvokeCall)[0]
    trans = LFRicAlgInvoke2PSyCallTrans()

    setval_c_metadata = BUILTIN_MAP["setval_c"].metadata()
    kernel_psyir1 = KernelContainer.create(
        "setval_c_mod", setval_c_metadata, SymbolTable(), [])
    kern_metadata = LFRicKernelMetadata(
        operates_on="cell_column",
        meta_args=[FieldArgMetadata("gh_real", "gh_write", "w3")],
        procedure_name="kern_code",
        name="kern")
    kernel_psyir2 = KernelContainer.create(
        "kern_mod", kern_metadata, SymbolTable(), [])

    trans.apply(aic, kernels={
        id(aic.arguments[0]): kernel_psyir1,
        id(aic.arguments[1]): kernel_psyir2})
    assert psyir.walk(LFRicAlgorithmInvokeCall) == []
    calls = psyir.walk(Call)
    assert len(calls) == 1
    assert isinstance(calls[0].routine.symbol, RoutineSymbol)
    assert calls[0].routine.name == "invoke_0"
    routine = psyir.walk(Routine)[0]
    # Check that both the 'invoke' and 'setval_c' symbols have been removed.
    assert "invoke" not in routine.symbol_table._symbols
    assert "setval_c" not in routine.symbol_table._symbols


def test_lfai2psycall_multi_invokes(fortran_reader):
    ''' Test the apply method when a routine contains more than one
    'invoke' call. '''
    code = (
        "subroutine alg1()\n"
        # The builtins_mod wildcard import permits us to use the generic
        # fparser2 frontend to the PSyIR to read this code. Otherwise
        # there's no place for the symbols representing the Builtin kernels
        # to be defined.
        "  use builtins_mod\n"
        "  use constants_mod, only: r_def\n"
        "  use kern_mod, only : kern\n"
        "  use field_mod, only : field_type\n"
        "  type(field_type) :: field1, field2\n"
        "  call invoke(setval_c(field1, 1.0_r_def), kern(field1))\n"
        "  call invoke(setval_c(field2, 0.0_r_def), kern(field2), "
        "setval_x(field1, field2))\n"
        "end subroutine alg1\n")
    psyir = fortran_reader.psyir_from_source(code)
    routine = psyir.walk(Routine)[0]
    alg_trans = LFRicAlgTrans()
    alg_trans.apply(psyir)
    invokes = psyir.walk(LFRicAlgorithmInvokeCall)
    # Apply the transformation to the second invoke.
    trans = LFRicAlgInvoke2PSyCallTrans()

    setval_c_metadata = BUILTIN_MAP["setval_c"].metadata()
    kernel_psyir1 = KernelContainer.create(
        "setval_c_mod", setval_c_metadata, SymbolTable(), [])
    kern_metadata = LFRicKernelMetadata(
        operates_on="cell_column",
        meta_args=[FieldArgMetadata("gh_real", "gh_write", "w3")],
        procedure_name="kern_code",
        name="kern")
    kernel_psyir2 = KernelContainer.create(
        "kern_mod", kern_metadata, SymbolTable(), [])
    setval_x_metadata = BUILTIN_MAP["setval_x"].metadata()
    kernel_psyir3 = KernelContainer.create(
        "setval_x_mod", setval_x_metadata, SymbolTable(), [])

    trans.apply(invokes[1], kernels={
        id(invokes[1].arguments[0]): kernel_psyir1,
        id(invokes[1].arguments[1]): kernel_psyir2,
        id(invokes[1].arguments[2]): kernel_psyir3})

    invokes = psyir.walk(LFRicAlgorithmInvokeCall)
    assert len(invokes) == 1
    assert "invoke" in routine.symbol_table._symbols
    assert "setval_c" in routine.symbol_table._symbols
    assert "setval_x" not in routine.symbol_table._symbols

    # Apply the transformation to the one remaining invoke.
    trans.apply(invokes[0], kernels={
        id(invokes[0].arguments[0]): kernel_psyir1,
        id(invokes[0].arguments[1]): kernel_psyir2})

    assert not psyir.walk(LFRicAlgorithmInvokeCall)
    assert "invoke" not in routine.symbol_table._symbols
    assert "setval_c" not in routine.symbol_table._symbols
