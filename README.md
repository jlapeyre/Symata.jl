# Symata.jl

[![CI](https://github.com/jlapeyre/Symata.jl/actions/workflows/CI.yml/badge.svg)](https://github.com/jlapeyre/Symata.jl/actions/workflows/CI.yml)

Symata is a language for symbolic mathematics. Its evaluation and pattern matching
follow Mathematica. Its syntax is closer to Julia's. The core of the language
(evaluation, pattern matching, flow control) is written in Julia, and much of the
mathematics comes from the Python library [SymPy](https://www.sympy.org/).
More than 600 functions are implemented.

```julia
julia> using Symata

symata 1> Expand((a + b)^3)          # type `=` at the start of a line to enter Symata mode
Out(1) = a^3 + 3*a^2*b + 3a*b^2 + b^3

symata 2> f(x_Integer) := x^2        # a rule that applies only to integers

symata 2> [f(3), f(y), f(2.0)]
Out(2) = [9,f(y),f(2.0)]

symata 3> [a, x^2, b^3, (a + b)^3] ./ (x_^n_ => g(n, x))      # ./ is ReplaceAll
Out(3) = [a,g(2,x),g(3,b),g(3,a + b)]

symata 4> Solve(x^2 + 2*x - 1 == 0, x)
Out(4) = [[x => (-1 + 2^(1/2))],[x => (-1 - 2^(1/2))]]

symata 5> Sum(1/n^2, [n, 1, Infinity])
Out(5) = (1/6)*Pi^2
```

* [Installing](#installing)
* [Running Symata](#running-symata)
* [Documentation and examples](#documentation-and-examples)
* [Faster first use with a system image](#faster-first-use-with-a-system-image)
* [Tests](#tests)

## Installing

Symata requires Julia 1.10 or later. It runs on Linux, macOS, and Windows.

```julia
julia> using Pkg

julia> Pkg.add("Symata")
```

Symata calls SymPy through [PythonCall](https://github.com/JuliaPy/PythonCall.jl). It is
tested with SymPy 1.14 and is likely to work with other recent versions. SymPy here is the
Python library, not the Julia package [SymPy.jl](https://github.com/JuliaPy/SymPy.jl),
which Symata does not use.

By default, [CondaPkg](https://github.com/JuliaPy/CondaPkg.jl) installs a private Python
with SymPy and mpmath the first time Symata is loaded. Nothing else is needed. You can
instead use a Python that you manage:

* **Your own Python.** Many systems no longer allow installing Python packages for the
  system Python or for a single user. A virtual environment avoids this. On Linux and
  macOS:

  ```sh
  python3 -m venv ~/venvs/symata
  ~/venvs/symata/bin/pip install sympy    # also installs mpmath
  ```

  Then, before loading Symata:

  ```julia
  julia> ENV["JULIA_PYTHONCALL_EXE"] = expanduser("~/venvs/symata/bin/python")
  ```

  On Windows, use `python -m venv %USERPROFILE%\venvs\symata`. The Python is then
  `%USERPROFILE%\venvs\symata\Scripts\python.exe`. Any Python with SymPy works the same
  way. Linux distribution packages of SymPy may be too old.

  Alternatively, `ENV["JULIA_PYTHONCALL_EXE"] = "@venv"` uses a virtual environment in
  `.venv` in the active Julia project.

* **PyCall's Python.** If you also use PyCall, set `ENV["JULIA_PYTHONCALL_EXE"] = "@PyCall"`
  to share its Python. That Python must have SymPy installed.

Setting the variable in your shell, or in `~/.julia/config/startup.jl`, makes the choice
permanent. See the [PythonCall documentation](https://juliapy.github.io/PythonCall.jl/stable/pythoncall/#pythoncall-config)
for more options.

## Running Symata

Symata runs in the Julia REPL, in Jupyter, and in a dumb terminal.

### REPL

`using Symata` adds a Symata mode to the Julia REPL. Type `=` at the start of a line
to enter it, and backspace at the start of a line to return to Julia. In Symata mode,
`TAB` completes the names of Symata functions and symbols.

If Symata is loaded from a startup file or a system image, the mode may not be added.
In that case, call `run_repl()` from Julia, and then type `=`.

The shell script [`scripts/symata`](scripts/symata) starts Julia, loads Symata, and
enters Symata mode.

### Jupyter

Symata mode in Jupyter requires [IJulia](https://github.com/JuliaLang/IJulia.jl) 1.30 or
later. In a notebook with a Julia kernel, `using Symata` switches the notebook to Symata
mode. Output is typeset.

```julia
In [1]:  using Symata

In [2]:  Expand((a + b)^2)
Out[2]:  a² + 2ab + b²

In [3]:  Julia()      # return to Julia mode

In [4]:  isymata()    # enter Symata mode again
```

`In(n)` and `Out(n)` refer to input and output cells. `TAB` completes Symata names and
`Shift-TAB` shows their documentation.

### Dumb terminal

In a dumb terminal, `using Symata` starts the Symata prompt.

## Documentation and examples

At the Symata prompt:

* `? Topic` prints the documentation for `Topic`, and SymPy's documentation when there is one.
  `Help()` and `Help(Topic)` do the same.
* `h"word"` searches the documentation for a regular expression.
* `TAB` completes names.

The [tutorial notebooks](TutorialNotebooks/) are a good place to start. GitHub displays them
with their output.

| Notebook | Contents |
|:---------|:---------|
| [Introduction](TutorialNotebooks/01-Introduction.ipynb) | Expressions, assignment, patterns, replacement, compiling |
| [Functions](TutorialNotebooks/02-Functions.ipynb) | Defining functions with rules, with Julia, and as pure functions |
| [Differences from Mathematica](TutorialNotebooks/03-Differences-from-Mathematica.ipynb) | Syntax differences, for Mathematica users |
| [Programming: an introduction](TutorialNotebooks/04-Programming-Introduction.ipynb) | Expressions, patterns, and evaluation. A translation of the introduction to Leonid Shifrin's *Mathematica programming* |
| [Interacting with Symata](TutorialNotebooks/05-Interacting-with-Symata.ipynb) | Output styles, number formats, Unicode input, completion |
| [Algebraic manipulation](TutorialNotebooks/06-Algebraic-Manipulation.ipynb) | `Cse`, `Together`, `Apart`, `Collect` |
| [Numerical integration](TutorialNotebooks/07-Numerical-Integration.ipynb) | `NIntegrate` with Symata expressions and compiled integrands |
| [Interface with Julia](TutorialNotebooks/08-Interface-with-Julia.ipynb) | Calling Julia from Symata and Symata from Julia |
| [Unique to Symata](TutorialNotebooks/09-Unique-to-Symata.ipynb) | Help search, big integers, passing data to Julia, SymPy commands |
| [StackExchange examples](TutorialNotebooks/10-StackExchange-Examples.ipynb) | Examples from Mathematica Stack Exchange |

More examples:

* The Symata-language tests in [symata_test](symata_test/) (not `test`) show how many functions are used.
* [symsrc/autoloaded.sj](symsrc/autoloaded.sj) has Symata functions written in Symata.

For questions, requests, and contributions, please
[open an issue](https://github.com/jlapeyre/Symata.jl/issues).

### Using Symata from Julia

These are exported; each has a Julia docstring.

| Function | Purpose |
|---|---|
| `@sym expr` | evaluate Symata expression `expr` in Julia code: `@sym Expand((a+b)^2)` |
| `symparseeval(str)` | parse and evaluate a string of Symata code |
| `symparsestring(str)` | parse a string into Symata expressions, without evaluating |
| `symeval(x)`, `symtranseval(ex)` | evaluate a Symata expression, or a Julia `Expr` translated to one |
| `@extomx ex` | translate the Julia expression `ex` to a Symata expression, without evaluating |
| `@symExpr expr` | evaluate `expr` in Symata, translate the result to Julia, and insert it as code |
| `setsymata(:s, val)`, `getsymata(:s)` | set and get the value of a Symata symbol |
| `mxpr(head, args...)`, `mhead`, `margs` | build and take apart Symata expressions (`Mxpr`) |
| `Expand`, `Factor`, `Sin`, `Cos`, ... | call a Symata function on Julia values: `Sin(0.5)`, `Sin(:x)` |
| `symprintln(x)` | print `x` in Symata syntax |
| `sjtopy(x)`, `pytosj(x)` | convert between Symata expressions and SymPy objects |
| `run_repl()` | add the Symata mode to the Julia REPL |
| `isympy()` | start the SymPy shell |

Inside Symata, `Help(sym)` or `? sym` prints documentation. Functions not in
Mathematica, for example `ToJuliaString`, `Compile`, `SetJ`, `BigIntInput`, and the
wrappers of Julia and SymPy functions such as `SinD` and `PowSimp`, are documented this way.

## Faster first use with a system image

Julia caches compiled package code, so `using Symata` takes about a second. But the first
evaluations still compile code: in one test, the first `Expand` took about 5 seconds. A Julia
system image with Symata compiled in, built with
[PackageCompiler.jl](https://github.com/JuliaLang/PackageCompiler.jl), removes most of this
delay. The script [`scripts/gen_compile_symata.sh`](scripts/gen_compile_symata.sh) builds one,
and [`scripts/symatap`](scripts/symatap) starts Julia with it and enters Symata mode.
If you can't run shell scripts, the commands in these files show what to do.

To use the image in Jupyter, install a kernel for it. There must be no space between
`-J` and the path.

```julia
julia> using IJulia

julia> installkernel("Symata", "-J/path/to/symataimage.so")
```

## Tests

`Pkg.test("Symata")` runs the Julia unit tests and the Symata-language tests in
[symata_test](symata_test/). `Tests()` at the Symata prompt runs only the Symata-language
tests.

<!--
LocalWords: Symata SymPy PyCall PythonCall CondaPkg REPL Conda mpmath IJulia Jupyter isymata isympy jl
LocalWords: symata Shifrin sj symsrc PackageCompiler symatap symataimage

Local Variables:
comment-start: nil
comment-end: ""
End:
-->
