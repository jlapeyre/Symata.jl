# Symata.jl release notes

User-visible changes, by release. Releases before 0.4.10 are described on the
[GitHub releases page](https://github.com/jlapeyre/Symata.jl/releases).

## 0.6.0 (2026-12-07)

Mostly a rework of the core: pattern matching, evaluation, and flow control.

### Breaking changes

Many results now follow Mathematica where they did not before. The main ones:
`Function` substitutes its arguments instead of assigning them; `Expand`, `D`, `Collect`,
`Together`, `Cancel` and `Apart` are implemented in Julia with Mathematica's semantics (for
example, `Expand` no longer expands inside functions, and unknown derivatives are
`Derivative(1)(f)(x)`); negative levels and the order of `Level`, `Cases` and `Count` changed;
the canonical order of sums and products changed; `Union`, `Intersection` and `Complement`
sort; an uncaught `Throw` gives `Hold(Throw(v))`; big integer literals are `BigInt`.

### Scoping

- `Function` substitutes its arguments into its body, as Mathematica does. Before, it assigned
  them to renamed variables, so `Function(t, Hold(t))(2)` gave `Hold(t!2)`, and a `HoldFirst`
  function could not change the variable passed to it. Applying a function no longer creates symbols.
- A free symbol in an argument is not captured by a variable of an inner function:
  `Function(x, Function(y, x + y))(y)(1)` is `y + 1`.
- `Module` makes new local variables each time it is evaluated. Before, the calls of a function
  defined with `Module` shared them, so recursion could give wrong results. Locals that occur in
  the result are kept, so closures work: `Module([k = 0], Function(k += 1))`.
- `Do` sets its iterator dynamically, like `Table` (and both, in Mathematica): functions called
  from the body see its value. `Do(expr, iter1, iter2, ...)` runs nested loops; before, only
  the first iterator was used.

### Pattern matching

- Orderless and Flat heads are matched with backtracking. Rules such as `f(x_ * y_)` fire in
  more cases than before.
- A `Condition` on the right-hand side must evaluate to `True`. Before, anything but `False` passed.
- `1` in a pattern does not match `1.0` (`SameQ`, as in Mathematica). `f(1) = a` no longer applies to `f(1.0)`.
- Rules with a literal left-hand side are tried first. `f(_)` and `f(x_)` are equally specific;
  they are tried in definition order.
- Substitution into a rule's right-hand side is hygienic.
- Upvalues are ordered by specificity, like downvalues. Upvalues of every symbol at level 1 are tried.
- User rules run before builtin rules, so `Unprotect(Length); Length(z) := 99` works.
  Exception: arithmetic in `Plus` and `Times`.
- `x_` in the left-hand side of `UpSet` no longer stores a rule in `Pattern`; `x_h` stores it in `h`.
- Memoization is much faster.

- A test on a blank with a head makes a rule more specific: `f(x_Integer`EvenQ`)` is tried before `f(x_Integer)`, as in Mathematica 6 and later.
- A definition whose left-hand side differs from an existing one only in the names of pattern variables replaces it (`f(y_) := ...` replaces `f(x_) := ...`).
- A rule for a `Flat` head applies to part of the arguments in `ReplaceAll`, `ReplaceRepeated`
  and down values, as in Mathematica: `ReplaceAll(a + b + c, a + b => x)` gives `c + x`.
- A rule whose right-hand side is `False` was never applied: `f(x_) := False` left `f(1)` unevaluated, and `p ./ (p => False)` gave `p`.
- `Optional` in `Times`, `Plus` or `Power` matches when the other arguments are absent, as in Mathematica: `Optional(a_, 1)*x^y_` matches `x^10` with `a` = 1. `Optional(a_)`, with no default given, takes 0 in `Plus` and 1 in `Times` and in the exponent of `Power` (it raised an error).
- A `Condition` on the right-hand side counts as part of the left-hand side: `f(x_) := Condition(x^2, x > 0)` and `f(x_) := 0` are two definitions (the second replaced the first).

### Evaluation and flow control

- `Throw` is caught by a `Catch` anywhere above it, including inside `Map`, `Table`, `Plus`, etc.
- `Break` and `Continue` in a called function act on the enclosing loop.
- `Return` returns from user functions and from `Function`.
- An uncaught `Throw` at top level gives `Hold(Throw(v))` (was `Throw(v)`).
- A `Throw` in the left-hand side of `Set` stores nothing.
- Rule chains may be up to 4096 steps long (was 10; `f(11)` failed for a recursive `f`).
- `Do` over a symbolic range ran one iteration too few.
- `x -> (a; b)` kept only `a`.
- The arguments of a pure function are evaluated before it is applied, as in Mathematica (they
  were held). Calling it with fewer arguments than parameters warns and is left unevaluated.
- In `Function([x, y], Function(t, g(t, y))(x))`, `y` in the inner function was not replaced.
- A `Function` with other than two arguments in the right-hand side of a rule overflowed the stack.
- Adjacent `Sequence` arguments are spliced correctly. `h(Sequence(), Sequence(), a)` applied a
  2-argument rule.
- `FixedQ` of a freshly evaluated expression is `True`.
- A listable function applied to lists of unequal length warns and is left unevaluated (it raised an error).
- Changing the attributes of `f` causes stored expressions containing `f` to be evaluated again.

### Numbers

- `Int`, `Rational`, and `Complex` arithmetic promotes to `BigInt` on overflow. `2^100` was `0`,
  and some `Rational` operations threw `OverflowError`. Results narrow back to `Int` unless
  `BigIntInput(True)`, so `BI(2)^3` is an `Int`.
- Big integer literals are `BigInt` (were `Int128`).
- `2^(-70)` was `ComplexInfinity`.

### Other fixes

- Several statements on one line, `x = 2; x + 1`, work in the REPL and in `symparseeval`.
- Input ending in `;` no longer prints an empty `Out(n) =` in the REPL.
- Tab completion of `\alpha` and other backslash sequences crashed in the Symata REPL.
- The dumb-terminal Symata prompt crashed after the first input.
- `Apply(Plus, t)` changed the list `t`.
- SymPy options whose values are expressions work: `Factor(x^2 - 2, extension => Sqrt(2))`.
- `Example(f)` failed.
- `[1 2 3]` is the list `[1, 2, 3]`, and `[1 2; 3 4]` is `[[1, 2], [3, 4]]`. Before, an error.
- `bi"..."` and `bf"..."` were documented but undefined. `bi"2^100"` computes with `BigInt`.
- `(x^a)^b` printed as `x^a^b`.
- LaTeX: `-x/y` gave `\frac{- \ x}{y}`; `Infinity` in `HoldForm` was not `\infty`.
- `Tests(filename)` prints the number of passed and failed tests.
- A variable named `row`, `ref`, `vcat`, `vect`, `hcat` or `cell1d` was read as `List` or `Part`.
- `CscD` and `CotD` took their argument in radians.
- `MathematicaFullFormString` failed on Julia 1.11 and later.
- `Help` printed the heading "SymPy documentation" with no text below it.
- From Julia, `Sin([0.5, 1.0])` (and `Cos`, `Exp`, ...) threw an error; it now broadcasts.
- `devimport()` printed warnings about names that no longer exist.
- `SameQ` (`===`) compared expressions by identity: `SameQ(f(x), f(x))` and `SameQ([], [])` were `False`.
- `Mod(9, 3)` was `3`. `Mod` also accepts real numbers.
- `Split(list, test)` ignored the test.
- `Cases` with a `RuleDelayed` (`:>`) returned `[]`.
- `FreeQ` looks at heads, as in Mathematica: `FreeQ(h(1), h)` is `False`.
- `Union`, `Intersection`, and `Complement` sort their result.
- `Map(f, a)` of an atom gives `a`; `Map(f, expr, levelspec)` left the new `f(...)` unevaluated.
- `MapAt` with a part that does not exist warns (was a Julia error); a repeated position applies `f` repeatedly.
- `Replace(expr, rules, levelspec)` works bottom-up, as in Mathematica: it skipped parts. `Replace` takes a list of rules.
- `c[2] += 1`, `c[1] *= 5`, `Increment(c[1])` and `Decrement(c[1])` did nothing.
- `Part` takes `All` and lists of indices: `m[All, 2]`, `m[[2, 1], [1, 3]]`. `m[1:2, 1]` takes the first element of each row.
- `Apply(f, expr, levelspec)`.
- `Equal(a, b, c, ...)` with more than two arguments.
- `Sequence` in the arguments of `And` and `Or` is spliced in.
- `Dot` of a vector and a matrix was an error.
- `Subtract` is `Listable`. `ReplacePart(expr, new, n)` is accepted.
- Definitions of the form `f(a_)(x_) := ...` (SubValues) were an error.
- `f(x_) := Condition(r, c)` is tried before an earlier `f(x_) := r2`, as in Mathematica; it was never tried.
- `Position(expr, pattern, levelspec, n)`.
- `Expand`, `Simplify`, `Factor`, and the other SymPy simplifiers map over lists.
- A definition whose argument pattern is a compound pattern such as `f_(x__List)` inside `Condition` was an error when another definition was added.
- `Transpose` works on lists of lists whose elements are lists (it required a matrix of non-lists).
- `Part` out of range (`[1][2]`) and `Take` or `Drop` past the end of a list or with an invalid specification raised Julia errors; they now warn and are left unevaluated.
- `(u, v) -> body` defines a function of two arguments (it raised an error when called).
- `Set(Unevaluated(lhs), v)` assigns to `lhs`, and a `Sequence` in the left-hand side of `Set` is spliced: `g(Apply(Sequence, [1, 2])) = 3` defines `g(1, 2)`.
- Assigning to a protected head (`f(x_) := (x = 5); f(2a)`) raised an error that aborted evaluation. `Set` now warns and returns the right-hand side, as in Mathematica; so does assigning to a number.
- `NestWhile(f, expr, test)` and `NestWhileList` applied `f` once before testing; now `test` is applied to `expr` first, as in Mathematica. They take the optional arguments `m` (the most recent results given to `test`; also `All` and `[mmin, m]`), `max`, and `n`.
- `Array(f, [n1, n2, ...])` evaluated `f` once, with symbolic indices, so `Array(x -> RandomInteger(9), [3])` gave three equal numbers. `Array(f, n, [a, b])` gives `n` values from `a` to `b` (it gave `n + 1`).
- `Equal` compares an exact numeric quantity with an approximate number numerically: `Pi/2 == Pi/2.` is `True` (it stayed unevaluated). Two approximate numbers are equal if they differ in at most their last seven binary digits, as in Mathematica.
- `Range` and `Table` with a float step compute `imin + k*di`, as Mathematica does, so errors do not accumulate, and give the same number of elements with `BigIntInput(True)`.
- `Part` assignment takes `All` and lists of indices: `m[All, 2] = [a, b]`. An assignment to a part that does not exist warns and changes nothing (it raised a Julia error).
- `Extract(expr, n)` with an integer `n`. `Ordering`, `Insert`, and the `SameTest` option of `Union` are new.
- `Unset` removes SubValues such as `a(b)(1) = x`. `ValueQ` is new (it has the legacy Mathematica meaning: for an expression, whether evaluating it changes it). `Help(a)` works when `a` has a value.
- `Power()` is 1, `Power(x)` is `x`, and `Power(a, b, c)` is `a^(b^c)` (they raised Julia errors).
- A function defined with `Module` that loops over a large list argument was very slow: each use of the list in the loop evaluated it again. Shifrin's `movingAverageProc` on 10000 numbers took 71 s, now 1.2 s.
- `Permutations` returns distinct permutations: `Permutations([1, 1, 3])` has 3 elements, not 6.
- `Range(1, 5, -1)`, `Range(-2)`, and `Table` with an empty iterator with a step raised a Julia error; they give `[]`.
- `Plus` and `Times` with fewer than two arguments are printed in full: `Hold(Plus(x))` was shown as `Hold(x)`.
- Negative levels follow Mathematica: level `-n` is the set of parts whose depth is `n`, so `Level(f(a, g(b)), [-1])` is `[a, b]`. Before, `-n` was counted from the depth of the whole expression (that gave `[b]`). This affects every function that takes a level specification.
- `Level`, `Cases`, and `Count` give the parts of an expression before the expression itself, as in Mathematica: `Level(f(g(a), b), Infinity)` is `[a, g(a), b]` (was `[g(a), a, b]`). `Level`, `Cases`, `Count`, and `MemberQ` include level 0 when the specification does, and accept `All`.
- `Sqrt(0)` and `0^(1/3)` stayed unevaluated (`0^(1/2)`); they are `0`. `0^(-1/2)` is `ComplexInfinity`.
- `FixedPoint(f, expr, n)` applied `f` `n + 1` times.
- `SameQ` treats floats (machine and big) that differ in at most their last seven binary digits as the same, as Mathematica does, and an `Int` and a `BigInt` with the same value as the same. So `FixedPoint` stops on iterations that alternate between two neighboring floats; before, they ran forever.
- A sum or product containing an expression with a compound head, such as `Sin(x)*f(g)(x)`, raised a Julia error.
- The canonical order of sums and products follows Mathematica more closely, and is consistent. Sums and products are compared argument by argument from the last one back, shorter first: `x^3*y^2 + x^9*y^2`, `6a*b*c + 3b^2*c`, `a + b + a*b`. A power is ordered against its base by its exponent: `x^(1/2) + x + x^2`. Real numbers of different types are ordered by value (an `Int` and a `BigInt` with the same value are the same): `Sort([2, 1/2, 1.5])` is `[1/2, 1.5, 2]` (was `[1.5, 2, 1/2]`). Before, the order of a sum could depend on how it was built, and like terms were sometimes not combined: the difference of two equal expanded polynomials could fail to simplify to `0`.
- `Expand` is implemented in Julia (was SymPy) and follows Mathematica: it expands products and positive integer powers at the top level of an expression only. It no longer expands inside functions (`f((a+b)^2)`), denominators (`1/(a+b)^2`), or non-integer powers (`(a+b)^(5/2)`), and does not rewrite `Exp(x + y)` as `E^x*E^y`. With options, such as `Complex => True` or `deep => True`, `Expand` calls SymPy's `expand` as before. `Expand(expr, patt)` leaves the parts free of `patt` unexpanded. `Expand` threads over equations, inequalities, and logic functions. It is 2 to 4 times faster than before on most polynomials. `ExpandA` is now the same as `Expand`.
- `D` is implemented in Julia (was SymPy) and follows Mathematica. The derivative of a function with no known derivative is `Derivative(1)(f)(x)` (was `D(f(x),[x,1])`), with partial derivatives `Derivative(0,1)(f)(x,y)`. `Derivative(n)(f)` evaluates to a pure function when the derivative of `f` is known: `Derivative(1)(Sin)(t)` is `Cos(t)`, and for `h(x_) := x^3`, `Derivative(1)(h)(5)` is `75`. These forms convert to and from SymPy, so `DSolve(D(f(x), x) - f(x), f(x))` works, and `Series(f(x), [x, 0, 2])` contains `Derivative(1)(f)(0)`. `D(expr, [[x, y]])` gives the gradient, and `D` maps over lists and equations. The second derivative is `D(expr, [x, 2])`; `D(expr, x, 2)` (SymPy's form) now stays unevaluated with a message, as in Mathematica. `D` is 1.3 to 15 times faster on typical expressions.
- `Collect` and `CoefficientList` are implemented in Julia (were SymPy) and follow Mathematica. `Collect` expands the parts of its argument that contain the variable first, so `Collect((1 + a + x)^4, x)` collects the expanded polynomial (was unchanged). It collects symbolic powers: `Collect(a*x^c + b*x^c, x)` is `(a + b)*x^c`. `Collect(expr, x, h)` applies `h` to each coefficient (the old three-argument form passed a list to SymPy and had no useful meaning). `Collect` maps over a list. `CoefficientList(poly, [x, y, ...])` gives the array of coefficients of a polynomial in several variables, and `CoefficientList(0, x)` is `[]` (was `[0]`).
- `Denominator` is implemented in Julia (was SymPy) and agrees with `Numerator`. Complex numbers with rational parts are split as in Mathematica: `Numerator(1/2 + I/3)` is `3 + 2I` and `Denominator` is `6` (was `1`); `Numerator(3/4*I)` is `3I`. `Numerator((1/2)^x)` is `1` (was `(1/2)^x`), and `Numerator((2/3)^x)` is `2^x`.
- `Together`, `Cancel` and `Apart` are implemented in Julia (were SymPy) and follow Mathematica.
  `Together` expands the numerator and writes the denominator as a product of squarefree factors
  with no common factors: `Together(a/(x^2 - 1) + b/(x - 1))` is
  `(a + b + b*x)/((-1 + x)*(1 + x))` (SymPy left the numerator unexpanded). Powers of a common
  base are combined: `Together(1/Sqrt(x) + 1/x)` is `(1 + x^(1/2))/x`. `Cancel` keeps factored
  forms where nothing cancels and moves numeric factors out: `Cancel((2x^2 - 2)/(x^2 - 2x + 1))`
  is `2*(1 + x)/(-1 + x)`; it works over Gaussian rationals (`Cancel((x^2 + 1)/(x + I))` is
  `-I + x`). `Apart` factors denominators over the rationals; without a variable it uses the
  last variable in canonical order, as Mathematica does. All three thread over lists, equations
  and logic functions. With options (`Together(expr, Deep => True)`), and for `Apart` with
  floating point coefficients or denominator factors that involve other variables, SymPy is
  still used. `Together` and `Cancel` are 2 to 10 times faster, `Apart` 10 to 40 times.

### New

- Every builtin that is not in Mathematica has a docstring, shown by `Help(f)` or `? f`.
  Exported Julia functions have Julia docstrings; the README lists them.
- `With` is implemented. Before, it evaluated its arguments and assigned them globally.
- `Block` is implemented. Before, it did not exist: `Block([i = 5], a)` assigned `i` globally.
- `Sort(list, p)` sorts with an ordering function.
- `MemberQ`, `FromDigits`, `RealDigits`, `IntegerPart`, `FractionalPart`, `Pick`, `StringMatchQ`.
- `Unset(x)` (Mathematica's `x =.`) removes the value of `x` and keeps its definitions; `Unset(f(args))` removes one definition of `f`.
- `Reap`, `Sow`, `Outer`.
- `x |> f` means `f(x)`, like Mathematica's `x // f`.
- `Cases(expr, pattern, levelspec, n)` returns at most `n` results; `DeleteCases` takes a level specification.
- `Count(expr, pattern, levelspec)`.
- `Switch`, `Which`, `Differences`, `FixedPointList`, `OrderedQ`, `PadLeft`, `PadRight`.
- `Function(params, body, attrs)`: a pure function with attributes, such as `HoldFirst` or `Listable`.
- `Function(body)` with `Slot(n)` and `SlotSequence(n)` (Mathematica's `#n` and `##n`); with no slots, a constant function (`body &`).
- `Append`, `Prepend`, `AppendTo`, `PrependTo`, `Subsets`, `MapIndexed`, `MapAll`, `Scan`, `Tally`, `Det`, `Dispatch` (returns its rules), `Inner`, `Subtract`, `RotateLeft`, `RotateRight`, `Negative`, `NonNegative`, `NonPositive`, `StringTake`, `StringDrop`, `Delete`, `Distribute`.
- `Options`, `SetOptions`, `OptionQ`. `ClearAll(f)` removes the options of `f`.
- `Attributes(f) = [a, b]` sets the attributes of `f`. `SetAttributes` and `ClearAttributes` accept lists of symbols and of attributes.

### Performance

- Rule application and pattern matching are 2-25x faster than in 0.5.0, other benchmark cases
  mostly 1.5-3x. Applying an anonymous function (`Map(x -> x + 1, ...)`) is 4-6x faster.
  See `dev/bench_log_rel.md`.

## 0.5.0 (2026-12-05)

### Breaking changes

- Symata calls SymPy through PythonCall instead of PyCall. By default, CondaPkg installs a
  private Python with SymPy and mpmath the first time Symata is loaded. To use another Python,
  set `JULIA_PYTHONCALL_EXE`. The README has a recipe for a virtual environment.
- `sympy`, `mpmath`, `sjtopy` and `ToSymPy` give `PythonCall.Py` objects instead of
  `PyCall.PyObject`. `pytypeof` is now `PythonCall.pytype`.

### Fixes

- Numerical special functions computed by SpecialFunctions.jl, such as `Zeta(3.0)`,
  `Erf(0.5)`, `BesselJ(1, 2.0)`, `PolyGamma` and `InverseErf`, failed. Renamed Julia functions
  (`LogGamma`, `LogFactorial`, `LogBeta`, `ArcTan2`, `NextPow2`, `PrevPow2`) are mapped.
- `BF("2.5")` and `BI("...")` failed.
- `NIntegrate` accepts symbolic limits such as `Pi` and `Infinity`.
- `Inverse`, `Eigenvectors` and `PrimePi` returned raw Python objects.
- Removed a warning about extending `AbstractFloat` when precompiling on Julia 1.12 and later.

### Performance

- Evaluation that converts many expressions between Symata and SymPy is up to twice as fast.
  Loading Symata takes about a second longer, mostly PythonCall and CondaPkg startup.

## 0.4.12 (2026-12-05)

- Jupyter: Symata mode works again with IJulia 1.30 or later. Before, every Symata cell hung. Shift-TAB now shows Symata documentation.
- Fix `FloatFormat` and `BigFloatFormat`, broken in 0.4.10.
- Fix `NIntegrate` of a compiled function that uses a variable set by `SetJ` (Julia 1.12 and later).
- Fix TAB completion after an open parenthesis, as in `Simplify(Fact`.
- Tutorial notebooks rerun and corrected, and renamed with numbers in reading order. README rewritten.

## 0.4.11 (2026-12-05)

- Fix printing of a negative coefficient times a power in a sum (`4 - 2*2^(1/2)` was shown as `4 - 22^(1/2)`).
- An error raised by SymPy no longer aborts evaluation. The call that failed is left unevaluated with a warning.
- `Sort` orders symbols the same way as `Plus` and `Times` (`a, A, b, B`).
- Support Julia 1.14 (strip line numbers from toplevel expressions).

## 0.4.10 (2026-12-05)

Symata works again with current Julia and SymPy: tested on Julia 1.10 through 1.13 with SymPy 1.14, on Linux, macOS and Windows.

### Breaking changes

- Julia 1.10 is now the minimum supported version. Users of older Julia versions will keep getting Symata 0.4.9.

### Bug fixes

- Symata mode in the REPL works on current Julia, including tab completion and the dumb-terminal prompt.
- Fixed `:>` (RuleDelayed), `./` (ReplaceAll), `.//` (ReplaceRepeated) and `.%` (Apply), which were no longer translated on Julia 1.6 and later.
- Fixed `HeavisideTheta` and `LaplaceTransform` results with recent SymPy. `Log` of an equation no longer raises a SymPy error.
- `Fibonacci(n, x)` and `LucasL(n, x)` work. The misspelled `Fibbonaci` is kept as an alias.
- `N(BesselJZero(...))` no longer crashes.
- `VersionInfo()` reports the correct Symata version.
- Many smaller fixes.

### Other changes

- Dependencies updated to current versions; Formatting.jl replaced by Format.jl.
- The test suite now fails if any Symata-language test fails. CI moved to GitHub Actions.
- README rewritten; typos fixed throughout.

### Closed issues
- After fresh install, Symata throw me an error (#199)
- Installation Failed (#200)
