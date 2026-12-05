# Symata.jl

*Symbolic mathematics language*

[![CI](https://github.com/jlapeyre/Symata.jl/actions/workflows/CI.yml/badge.svg)](https://github.com/jlapeyre/Symata.jl/actions/workflows/CI.yml)

* [Examples and help](#examples-and-help)
* [What is Symata?](#what-is-symata)
* [Installing](#installing)
* [Running Symata](#running-symata)
* [Faster startup with a precompiled image](#faster-startup-with-a-precompiled-image)
* [Tests](#tests)

## Examples and help

-  [Static snapshots of the Symata tutorial notebooks](https://nbviewer.org/github/jlapeyre/Symata.jl/tree/master/TutorialNotebooks/)
   at `nbviewer.org`. These are the same notebooks found in the [TutorialNotebooks](TutorialNotebooks/) directory
   in this repository, but the rendering at `nbviewer` is better.
-  [Symata-language test directory](symata_test/) (note that this is `symata_test`, not `test`)
-  [Symata functions written in Symata](symsrc/autoloaded.sj)
-  When running Symata
   * `TAB` completion
   * `? Topic` (with completion)
   * `h"word"` regular expression search
   * `Help()` and `Help(topic)`
-  [NumericalMethodsforEngineers.jl](https://github.com/PtFEM/NumericalMethodsforEngineers.jl) uses
   Symata. Example code is found in
   * [examples/ch04/](https://github.com/PtFEM/NumericalMethodsforEngineers.jl/tree/master/examples/ch04)
   * [Ex.7.13.function.jl](https://github.com/PtFEM/NumericalMethodsforEngineers.jl/blob/master/examples/ch07/WRM/Ex.7.13.function.jl)
   * several files in the [test directory](https://github.com/PtFEM/NumericalMethodsforEngineers.jl/tree/master/test)
-  If you have a question or a request, or want to contribute,
   please [open an issue](https://github.com/jlapeyre/Symata.jl/issues) here on GitHub.

## What is Symata?

- A language for symbolic computations and mathematics, where, for
  the most part, "mathematics" means what it typically
  does for a scientist or engineer.

- A language based mostly on expressions, on "evaluating" and
  rewriting them, like Wolfram, Maple, or Maxima. It is neither a language,
  nor an extension of a language, that is mostly procedural, or designed
  around data types and functions, or a hierarchy of classes, etc.,
  like C or Python or Java. Nor is it a language like Sage;
  that is, one meant to provide a unifying interface to a number of
  mathematics languages with various programming models.

- Meant to be useful to people who do not like to program computers, as
  well as those who do. The former includes people who prefer not to
  think about classes, methods, objects, dispatch, stack traces, etc.

Symata is largely modeled on the pattern matching and evaluation sequence of
Mathematica. Evaluation, pattern matching, flow control, etc. are
written in Julia. Much of the mathematics and symbolic manipulation is
achieved by wrapping SymPy. There are more than 600 functions
implemented, including integration, transformation of special
functions, expression manipulation, writing and reading expressions to
and from a file, etc.

<!--  ### Mathematica syntax

You can use Symata with Mathematica syntax in addition to the usual Julia-like syntax. To use Mathematica syntax,
install the [SymataSyntax.jl package](https://github.com/jlapeyre/SymataSyntax.jl).
-->

## Installing

Symata requires Julia 1.10 or later. It is a registered package, and can be installed like this:

```julia
julia> using Pkg

julia> Pkg.add("Symata")

julia> using Symata

symata 1> Help()    # type '=' at the start of a line to enter Symata mode
```

Symata runs on Linux, macOS, and Windows.

Symata depends on the [PyCall](https://github.com/JuliaPy/PyCall.jl) package and
the Python [SymPy](https://www.sympy.org/) module.
Symata is tested with SymPy 1.14, and is likely to work with other recent versions.

The simplest way to get SymPy is to let PyCall use its own private Python distribution,
installed via [Conda.jl](https://github.com/JuliaPy/Conda.jl).
Then `using Symata` installs SymPy automatically.
This is the default for PyCall on macOS and Windows.
On Linux, PyCall uses your system Python by default. To configure it to use Conda instead, do this:

```julia
julia> ENV["PYTHON"] = ""

julia> using Pkg

julia> Pkg.build("PyCall")
```

If you prefer to use your system Python, install SymPy with `pip install sympy`.
On Linux, your distribution's `sympy` package may be out of date. In this case, use one of the methods above,
and/or remove your distribution's `sympy` package.

### A note on SymPy

`SymPy`, or `sympy`, here refers to the Python [SymPy](https://www.sympy.org/) library,
*not* the Julia package `SymPy`. Symata does not require the Julia package
[SymPy.jl](https://github.com/JuliaPy/SymPy.jl), which has a different goal.

Symata also requires the Python package `mpmath`. It is installed automatically along with `sympy`,
either via Conda or via `pip`. If it is missing, install it with `pip install mpmath`.

## Running Symata

Three environments for running Symata are supported: the Julia REPL, Jupyter, and a dumb terminal.

### Symata REPL mode

A Symata mode is added to the Julia REPL. Enter the mode by typing `=` at the start of a line.
Return to Julia mode by typing backspace at the start of a line.
In Symata mode, `TAB` completes the names of Symata functions and symbols.

```julia
julia> using Symata

symata 1> Expand((a+b)^2)    # after typing `=`
Out(1) = a^2 + 2a*b + b^2
```

Under some circumstances, for example when Symata is loaded from a startup script or a precompiled image,
the Symata mode is not added to the REPL when the module is loaded.
In this case, call the exported Julia function `run_repl()`. After this, enter the mode with the `=` key.

The shell script [`scripts/symata`](scripts/symata) starts Julia, loads Symata, and enters Symata mode.
The script [`scripts/symatap`](scripts/symatap) does the same, starting from an image with Symata precompiled.
(See [below](#faster-startup-with-a-precompiled-image).)

### Jupyter / IJulia

```julia
In [1]:  using Symata

In [2]:  Expand((a+b)^2)

Out[2]:  a^2 + 2a*b + b^2

In [3]:  Julia()   # return to Julia mode
```

In Jupyter, the Symata expressions `In(n)` and `Out(n)` reevaluate the input and output cells. `TAB` completion
works in Jupyter. To see a list of all possible completions, type `*[TAB]`.

### Dumb terminal

If you do `using Symata` in a dumb terminal, the Symata prompt appears automatically.

### SymPy shell

From the Julia prompt, type `isympy()` to enter the SymPy shell.

## Faster startup with a precompiled image

Since Julia 1.9, Julia caches compiled code for packages, so Symata loads much faster than it once did.
For still faster startup, you can build a Julia system image with Symata precompiled, using
[PackageCompiler.jl](https://github.com/JuliaLang/PackageCompiler.jl).
The script [`scripts/gen_compile_symata.sh`](scripts/gen_compile_symata.sh) writes such an image.
The shell script [`scripts/symatap`](scripts/symatap) runs Julia with this image and immediately
enters Symata mode. See the contents of these files if you can't run shell scripts on
your platform.

### Precompiled image with Jupyter

You can install a Jupyter kernel that uses the precompiled image.
You must *not* insert any whitespace between `-J` and the path to the image.

```julia
julia> using IJulia

julia> installkernel("Symata", "-J/home/username/path/to/symataimage.so")
```

## Tests

Run the test suite from the Symata prompt with `Tests()`.
This runs the tests in the [symata_test directory](symata_test/).
`Pkg.test("Symata")` runs the same test suite from Julia, as well as
some Julia-level unit tests.

<!--  LocalWords:  Mathematica SymPy julia symata PyCall Mma src REPL
 -->
<!--  LocalWords:  EvenQ countprimes PrimeQ HoldXXX Maxima eval regex
 -->
<!--  LocalWords:  Mathics Symata's backend ExpandA BigInt ClearAll
 -->
<!--  LocalWords:  tryrule downvalue upvalue BuiltIns BuiltIn SymName
 -->
<!--  LocalWords:  Symname addone lexically FloatingPoint cossinrule
 -->
<!--  LocalWords:  TrigSimp Upvalues Symata symata_test docstring builtin
 -->
<!--  LocalWords:  oo conds th HistoryLength BigIntInput RuleDelayed
 -->
<!--  LocalWords:  UpSetDelayed SetDelayed UpSet frontend FresnelC jl
 -->
<!--  LocalWords:  OSX nbsp codecov io jv PatternTest nbviewer github
 -->
<!--  LocalWords:  symsrc SymataSyntax IJulia sympy Conda ENV linux
 -->
<!--  LocalWords:  mpmath Jupyter isympy
 -->
