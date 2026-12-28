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
from psyclone.domain.lfric.transformations import (
    LFRicAlgInvoke2PSyCallTrans,
    LFRicAlgTrans,
)
from psyclone.errors import GenerationError, InternalError
from psyclone.psyir.nodes import (
    Call,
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

    data_type_symbol = DataTypeSymbol("kern_type", ScalarType.real_type())
    arguments = [Reference(Symbol("arg1"))]
    kernel_functor = LFRicFunctor.create(data_type_symbol, arguments)
    call = LFRicAlgorithmInvokeCall.create(
        RoutineSymbol("mysub"), [kernel_functor], 0)
    with pytest.raises(TransformationError, match=(
        r"Expected LFRicKernelMetadata for kernel functor 'kern_type' "
        r"but found 'NoneType'\."
    )):
        trans.validate(call)

    kernel_functor.metadata = GOceanKernelMetadata(
        "go_all_pts", "go_offset_sw",
        (GOceanFieldArgMetadata("go_read", "go_ct"),),
        "ocean_code", "ocean_type")
    with pytest.raises(TransformationError, match=(
        r"Expected LFRicKernelMetadata for kernel functor 'kern_type' "
        r"but found 'GOceanKernelMetadata'\."
    )):
        trans.validate(call)

    # Invalid number of arguments (metadata expects 2 but kernel functor has 1)
    metadata = LFRicKernelMetadata(
        operates_on="cell_column",
        meta_args=[FieldArgMetadata("gh_real", "gh_write", "w3"),
                   FieldArgMetadata("gh_real", "gh_read", "w3")],
        procedure_name="kernel_code",
        name="kernel_type")
    kernel_functor.metadata = metadata
    with pytest.raises(GenerationError) as err:
        trans.validate(call)
    assert ("The invoke kernel functor 'kern_type' has 1 arguments, but the "
            "kernel metadata expects there to be 2 arguments."
            in str(err.value))

    # OK
    metadata = LFRicKernelMetadata(
        operates_on="cell_column",
        meta_args=[FieldArgMetadata("gh_real", "gh_write", "w3")],
        procedure_name="kernel_code",
        name="kernel_type")
    kernel_functor.metadata = metadata
    routine = Routine.create("test", children=[call])
    # Parent validation must reject an invoke without its symbol.
    with pytest.raises(InternalError, match="No 'invoke' symbol found"):
        trans.validate(call)
    routine.symbol_table.add(RoutineSymbol("invoke"))
    trans.validate(call)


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
    kernel_functor.metadata = metadata
    with pytest.raises(GenerationError) as err:
        trans.get_arguments(call, check_args=True)
    assert ("The invoke kernel functor 'kern_type' has 1 arguments, but the "
            "kernel metadata expects there to be 2 arguments."
            in str(err.value))

    # OK
    metadata = replace(
        metadata,
        meta_args=(FieldArgMetadata("gh_real", "gh_write", "w3"),))
    kernel_functor.metadata = metadata
    args = trans.get_arguments(call)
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
    kernel_functor2.metadata = metadata2
    args = trans.get_arguments(call)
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
    kernel_functor.metadata = metadata
    args = trans.get_arguments(call)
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
    kernel_functor.metadata = metadata
    with pytest.raises(GenerationError) as info:
        _ = trans.get_arguments(call)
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
    aic.arguments[0].metadata = metadata
    trans.apply(aic)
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

    kern_metadata = LFRicKernelMetadata(
        operates_on="cell_column",
        meta_args=[FieldArgMetadata("gh_real", "gh_write", "w3")],
        procedure_name="kern_code",
        name="kern")

    aic.arguments[1].metadata = kern_metadata
    trans.apply(aic)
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

    kern_metadata = LFRicKernelMetadata(
        operates_on="cell_column",
        meta_args=[FieldArgMetadata("gh_real", "gh_write", "w3")],
        procedure_name="kern_code",
        name="kern")

    invokes[1].arguments[1].metadata = kern_metadata
    trans.apply(invokes[1])

    invokes = psyir.walk(LFRicAlgorithmInvokeCall)
    assert len(invokes) == 1
    assert "invoke" in routine.symbol_table._symbols
    assert "setval_c" in routine.symbol_table._symbols
    assert "setval_x" not in routine.symbol_table._symbols

    # Apply the transformation to the one remaining invoke.
    invokes[0].arguments[1].metadata = kern_metadata
    trans.apply(invokes[0])

    assert not psyir.walk(LFRicAlgorithmInvokeCall)
    assert "invoke" not in routine.symbol_table._symbols
    assert "setval_c" not in routine.symbol_table._symbols
