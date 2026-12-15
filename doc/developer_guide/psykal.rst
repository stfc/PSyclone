
.. -----------------------------------------------------------------------------
.. SPDX-FileCopyrightText: Copyright (c) 2018-2026 Science and Technology
..                         Facilities Council
.. SPDX-License-Identifier: BSD-3-Clause
.. See the full LICENSE file in the project root for details.
.. -----------------------------------------------------------------------------

.. _develop_psykal_dsl:

Developing PSyKAL DSLs
######################

.. testsetup::

    # Define SOURCE_FILE to point to an existing gocean 1.0 file.
    SOURCE_FILE = ("../src/psyclone/tests/test_files/"
        "gocean1p0/test11_different_iterates_over_one_invoke.f90")


Parsing DSL Code (new approach)
===============================

The GOcean and LFRic APIs support the concept of algorithm, psy and
kernel layers.

The algorithm parser constructs a
:py:class:`psyclone.domain.common.kernel.psyir.Kernel` for each coded
kernel call. It selects the metadata declaration using the name imported
by the algorithm and resolves the implementing routines. The resulting
object retains the parsed metadata, the source PSyIR and the module
that declares the kernel.

Consumers that need to transform the kernel itself can raise its PSyIR
using :py:class:`psyclone.domain.lfric.transformations.raise_psyir_2_lfric_kern_trans.RaisePSyIR2LFRicKernTrans`
or :py:class:`psyclone.domain.gocean.transformations.raise_psyir_2_gocean_kern_trans.RaisePSyIR2GOceanKernTrans`.
Raising replaces the module with a
:py:class:`psyclone.domain.common.kernel.psyir.KernelContainer` and removes
the metadata declaration from its symbol table. Use a copy of the source
tree when the original must remain available. For an example of modifying
kernel metadata, see :ref:`psyad_introduction`.

The generator raises generic algorithm PSyIR to domain-specific PSyIR
using :py:class:`psyclone.domain.common.transformations.alg_trans.AlgTrans` for
GOcean and :py:class:`psyclone.domain.lfric.transformations.lfric_alg_trans.LFRicAlgTrans`
for LFRic. Each Fortran ``invoke`` becomes an
:py:class:`psyclone.domain.common.algorithm.psyir.AlgorithmInvokeCall`
or an
:py:class:`psyclone.domain.lfric.algorithm.psyir.lfric_alg_invoke_call.LFRicAlgorithmInvokeCall`,
respectively. GOcean represents kernel calls with
:py:class:`psyclone.domain.common.algorithm.psyir.KernelFunctor`.
LFRic distinguishes coded kernels from built-ins using
:py:class:`psyclone.domain.lfric.algorithm.psyir.lfric_kernel_functor.LFRicKernelFunctor` and
:py:class:`psyclone.domain.lfric.algorithm.psyir.lfric_kernel_functor.LFRicBuiltinFunctor`.

For both APIs, the generator sets each functor's ``metadata`` attribute
from the corresponding parsed kernel call before running the optional
``trans_alg`` script function. If the function runs, the generator
reparses the functors in each invoke and refreshes their metadata.
This keeps the calls used for PSy-layer generation in sync with changes
to the functors while preserving the invoke label.

During algorithm lowering, each invoke becomes a call to a generated
PSy-layer routine. Neither API needs to raise kernel PSyIR for this step.

* :py:class:`psyclone.domain.gocean.transformations.gocean_alg_invoke_2_psy_call_trans.GOceanAlgInvoke2PSyCallTrans`
  builds the argument list directly from the kernel functors.
* :py:class:`psyclone.domain.lfric.transformations.lfric_alg_invoke_2_psy_call_trans.LFRicAlgInvoke2PSyCallTrans`
  reads each functor's ``metadata`` attribute to check argument counts
  and order stencil and quadrature arguments. This applies to both
  coded kernels and built-ins.

The generator uses this approach for GOcean. For LFRic, the
``LFRIC_TESTING`` flag in ``generator.py`` enables this path. The default
LFRic generator still uses the original approach described below.


Parsing DSL Code (original approach)
====================================

The original way to parse DSL code is to use the PSyclone `parse` module
which is responsible for parsing science (algorithm and kernel) code
and extracting the required information for the algorithm translation
and PSy generation phases. The original approach is gradually being
replaced by the use of the PSyIR and its front-ends and back-ends
(please see the previous section for more details).

The :py:mod:`psyclone.parse.algorithm` module parses the algorithm
and collects kernel metadata for PSy-layer generation.

Parsing Algorithm Code
++++++++++++++++++++++

The first thing PSyclone typically does is parse an input file. This
input file is expected to contain Fortran source code conforming to
the particular API in question. For the `nemo` API this is standard
code, for the other API's this is algorithm code (conforming to the
PSyKAl separation of concerns). The PSyclone code to do this is found
in `parse/algorithm.py`.

An input file can be parsed via the `parse` function or via an
instance of the `Parser` class. In practice the `parse` function
simply calls the `Parser` class so we will concentrate on the latter
in this section. The `parse` function could be removed from PSyclone
but it is simple and is used in existing PSyclone scripts and
examples.

The `Parser` class is initialised with a number of optional
arguments. A particular `api` can be specified (this is required so
the parser knows what sort of code and metadata to expect, how to
parse it and which `built-ins` are supported). The name used to specify
an invoke (defaulting to `invoke`) can be changed, a path to where to
look for associated kernel files can be provided and a particular
maximum line length can be specified.

.. autoclass:: psyclone.parse.algorithm.Parser
	:no-index:

The :py:meth:`psyclone.parse.algorithm.Parser.parse` method takes the
algorithm filename and returns the ``fparser2`` parse tree and an
:py:class:`psyclone.parse.algorithm.AlgFileInfo` object containing
details of the invokes and their kernel calls.

When the `Parser` instance parses the code it expects to find Fortran
code containing a program, module, subroutine or function (and it
aborts if not). Currently the first of these (there may be more than
one subroutine for example) is assumed to be the one that is
required. This limitation is captured in issue #307.

The native `fparser2` tree of the Fortran code is then walked and all
use statement names are captured and stored in a map (called
`_arg_name_to_module_name`). This map allows the module name to be
found given a particular argument name. Also, if an `invoke` call is
found then an `InvokeCall` object is created and added to a list of
such instances. The parser uses this list to create the
:py:class:`~psyclone.parse.algorithm.AlgFileInfo` instance.

.. note:: In the future we want to be able to simply replace one parse
          tree with another. So how should we do this? One option
          would be to try to minimise the parser-specific parts and
          create some form of interface. The question is really what
          level of interface we should use.

For each invoke, :py:meth:`psyclone.parse.algorithm.Parser.create_invoke_call`
collects the calls returned by
:py:meth:`psyclone.parse.algorithm.Parser.create_kernel_call` in an
:py:class:`psyclone.parse.algorithm.InvokeCall` object. The parser
recognises built-ins by looking up the kernel name in the dictionary
returned by :py:func:`psyclone.parse.algorithm.get_builtin_map`.

The `create_kernel_call` method uses the `get_kernel` function to find
out the kernel name and create a list of `Arg` instances representing
the arguments. The `get_kernel` function parses each kernel argument
using the fparser2 AST and determines the required argument
information. An advantage of `fparser2` when compared with `fparser1`
is that it parses all of a code, so we can use the parse tree to
determine the type of each kernel argument appearing in the `invoke`
call (e.g. scalar variable, array reference, literal constant) and
create the appropriate `Arg` instance. Previously we relied on the
`expression` module to do this (which has limitations).

.. note:: the analysis in the `get_kernel` function is the place to
          extend if we were to support arithmetic operations in an
          invoke call.

Mixed Precision
+++++++++++++++

Support for mixed precision kernels has been added to PSyclone. The
approach being taken is for the user to provide kernels with a generic
interface and precision-specific implementations. As the PSyclone kernel
metadata does not specify precision, this does not need to change. The
actual precision being used will be specified by the scientist in the
algorithm layer (by declaring variables with appropriate precision).

.. highlight:: fortran

For example::

    module kern_mod
      type kern_type
        ! metadata description
      contains
	procedure, nopass :: kern_code_32, kern_code_64
        generic :: kern_code => kern_code_32, kern_code_64
      end type kern_type
    contains
      subroutine kern_code_32(arg)
        real*4 :: arg
        print *, "kern_code_32"
      end subroutine kern_code_32
      subroutine kern_code_64(arg)
        real*8 :: arg
        print *, "kern_code_64"
      end subroutine kern_code_64
    end module kern_mod

    program alg
      use kern_mod, only : kern_type
      real*4 :: a
      real*8 :: b
      call invoke(kern_type(a), kern_type(b))
    end program alg

In the above example, the first call to kern will call `kern_code_32`
and the second will call `kern_code_64`. Note, the actual code will
use types for arguments in the algorithm layer, but for clarity
precision has been used.

In order to support the above mixed precision kernel implementation,
the PSy-layer generated by PSyclone must declare data passed into an
invoke call with the same precision as is declared in algorithm layer,
i.e. in the above example variable `a` must be declared as `real*4`
and variable `b` as `real*8`. The only way for PSyclone to determine
the required precision for a variable is by extracting the information
from the algorithm layer.

To support the extraction of precision information, the name and
precision of a variable are stored in a dictionary when the algorithm
layer is parsed (see `psyclone.parser.algorithm.py`). This allows
PSyclone to look up the precision of a variable when it is specified
in an `invoke` call. The reason for implementing support in this way
is because `fparser2` does not currently support a symbol table,
therefore there is no link between variables names and their types. In
the future, the algorithm layer will be translated into PSyIR, which
does have a symbol table, so this dictionary will no longer be
required (see issue #1618).

All declarations that specify variables or types are stored in the
dictionary, including those specified within locally defined
types. Variables may also be single valued or arrays.

.. highlight:: fortran

For example::

    program alg
      use my_mod, only : my_type
      real(kind=r_def) :: rscalar
      type(my_type) :: field(10)
      type fred
        integer(kind=i_def) :: iscalar
      end type fred
    end program alg

As the current implementation only stores variable names and does not
know about variable scope there is a restriction that any variables
within an algorithm code with the same name must have the same
precision/type. This restriction will be removed when the algorithm
layer is translated to PSyIR (see issue #1618). The current
implementation could be improved but in practice the lfric code does
not fall foul of this restriction.

There is also a constraint that invoke arguments cannot be expressions
(involving variables) or functions as it is then difficult to
determine the datatype of the argument. However, arbitrary structures
and arrays are supported, as are literal expressions.

.. highlight:: fortran

For example the following are supported (where `b`, `f`, `g` and `i`
are arrays, not functions)::

    program alg
      ! declare vars
      call invoke(kern(a, b(c), d%e, f(10)%g(4)%h, self%i(j), 1, 1.0*2.0))
    end program alg

.. highlight:: fortran

But the following are not::

    program alg
      ! declare vars
      call invoke(kern(a%b(), c*d, e+1.0))
    end program alg

The other issue is that, in general, it may not be possible to
determine the type/precision of a variable from the algorithm layer
code. In particular, the variable may be included from another module
via use association. Potential solutions to this problem are 1)
disallow this in the algorithm layer, 2) use a naming convention for
the module and/or variable to determine its precision, or 3) search the
modules for datatype information. At the moment only 1) or 2) will be
feasible solutions. When we move to using the PSyIR (see issue #1618),
it may be possible to support 3).

	  
Parsing Kernel Code (Metadata)
++++++++++++++++++++++++++++++

For a coded kernel, the parser uses the algorithm's ``use`` statement
to identify the module and
:py:meth:`psyclone.parse.module_manager.ModuleManager.find_kernel_file`
to locate its source file. It reads the file into PSyIR and passes
the tree, the API-specific metadata class and the imported kernel name
to :py:meth:`psyclone.domain.common.kernel.psyir.Kernel.create_from_psyir`.
The parser stores the resulting kernel, module name and arguments in a
:py:class:`psyclone.parse.algorithm.KernelCall`.

For a built-in, the parser calls the built-in class's ``metadata()``
method. It constructs a :py:class:`~psyclone.domain.common.kernel.psyir.Kernel`
from the metadata and its procedure name and stores the kernel and
arguments in a :py:class:`psyclone.parse.algorithm.BuiltInCall`.

The PSy-Invokes-Invoke-InvokeSchedule tree
==========================================

The PSy-layer of a single algorithm file is represented by the **PSy** class.
The PSy class has an **Invokes** object which contains one or more
**Invoke** instances (one for each ``invoke`` in the algorithm layer).
Each **Invoke** has an **InvokeSchedule** object which is the PSyIR tree
that describes the corresponding PSy-layer subroutine.
This subroutine is called by the Algorithm layer and itself calls one or
more kernels and/or implements any required Built-in operations.

All these classes can be specialised in each PSyclone API to support the
specific features of a particular API.

The InvokeSchedule can currently contain nodes of type: **Loop**,
**Kernel**, **Built-in** (see the :ref:`psykal-built-ins` section),
**Directive** (of various types), **HaloExchange**, or
**GlobalReduction** (the latter two are only used if distributed memory is
supported and is switched on; see the :ref:`psykal_usage`
section). The order of the tree (depth first) indicates the order of
the associated Fortran code.

Adding new Built-in operations to an API
========================================

To add a new built-in operation into an API use the following steps:

 1. Identify the PSyclone source file for the API to be extended. *e.g.* for
    the LFRic API it is ``src/psyclone/domain/lfric/lfric_builtins.py``.
 2. Edit this source file to create the class for this new call. It must
    inherit from the API-specific parent class for Built-in operations
    (:py:class:`psyclone.domain.lfric.lfric_builtins.LFRicBuiltIn`
    for the LFRic API).
 3. Implement ``__str__`` and ``lower_to_language_level()`` methods for
    this new class.
 4. For LFRic, register the name and class in
    ``REAL_BUILTIN_MAP_CAPITALISED`` or ``INT_BUILTIN_MAP_CAPITALISED`.
    These dictionaries populate ``BUILTIN_MAP``.
 5. Implement the class method ``metadata()`` to return the API-specific
    kernel metadata.
 6. Add relevant tests to the PSyclone test files for the API to be extended.
    *e.g.* for the LFRic API they are
    * ``src/psyclone/tests/domain/lfric/lfric_builtins_test.py``,
    * ``src/psyclone/tests/domain/lfric/lfric_integer_builtins_test.py``.
    The tests rely on ``single_invoke`` Fortran examples in the relevant
    ``src/psyclone/tests/test_files/`` subdirectory.
 7. Add an appropriate Fortran ``single_invoke`` example for the new
    Built-in in the relevant ``src/psyclone/tests/test_files/`` subdirectory.
    *e.g.* for the LFRic API it is
    ``src/psyclone/tests/test_files/lfric/``.
    Names of examples follow the template
    ``<category.number>.<subcategory.number>_<built-in_name>.f90``.
    *e.g.* for the LFRic API ``<category.number>`` is 15 and
    ``<built-in_name>`` follows the :ref:`LFRic API Built-in naming
    scheme <lfric-built-ins-names>`.
 8. Document the new Built-in in the documentation of the
    relevant API (*e.g.* ``doc/lfric.rst`` for LFRic API).


For an API that does not yet support built-ins, define a mapping
from lower-case built-in names to their classes and extend
:py:func:`~psyclone.parse.algorithm.get_builtin_map` to return it.
