# Work plan

What to do next, and in what order. Design and state of the core are in `core.md`; user-visible
changes go in `../NEWS.md`.

## Order

1. Push master, check CI. Done 2026-12-06. No registry release for now: the notes accumulate
   in `NEWS.md` and we register when it is worth it.
2. Shifrin survey, rest of Ch. IV and Ch. V (below). Done 2026-12-06.
3. Core stage E, scoping (`core.md` section 9), using what the survey finds. Done 2026-12-06.
4. Move core-like functions from SymPy to Julia (below). First group and second group
   (`Together`, `Cancel`, `Apart`) done 2026-12-07.
   Follow-ups for the polynomial layer, not urgent:
   - Machine-integer fast path: coefficients `Int`/`Rational{Int}` with overflow detected by
     flags (`Base.mul_with_overflow` etc., no exceptions), redoing the computation in `BigInt`
     on overflow. User (2026-12-07): typical inputs are small for one user and all big for
     another; Julia packages often go all-`BigInt` when a fair share of uses need it. Measure
     first (Together of 6 terms: 1.2 MB allocated, 27% GC; exponent vectors and Dicts allocate
     too, not only `BigInt`).
   - Parametric `Apart` (denominator factors in several variables) in Julia: needs rational
     function coefficients. Now SymPy.
   - `Times` does not combine `x^(-1)*x^(-a)` into `x^(-1-a)` (core).
5. Notebooks: convert to Jupytext, then new material (below). Conversion can be done anytime;
   new notebooks wait until after E so they show the new scoping too.
6. Deferred performance work (`core.md`), then Shifrin Ch. VI. Performance work done
   2026-12-07: two of the three items were already resolved by D.2 and E; the third (Flat
   grouping) done together with matching part of the arguments of a Flat head (branch
   `flat-subset`, bench run FlatSub). Shifrin Ch. I-IV pp. 26-120 done 2026-12-07.
7. Docstrings for the functions unique to Symata (below). Done 2026-12-07 (merge a17458d).
   GitHub issues: first round done 2026-12-07 (51 closed). Shifrin Ch. VI done 2026-12-07.
8. Review the design of the Symata-specific functions (below).
9. REPL: syntax highlighting, parenthesis matching (below).
10. Documentation of the functions that reimplement Mathematica functions: decide how.

## Symata-specific functions

Functions that are not in Mathematica have no documentation anywhere else, so each needs a
docstring visible with `Help` / `?`: e.g. `ToJuliaExpression`, `ToJExpr`, `ToSymPy`,
`JuliaExpression`, `BigIntInput`, `TimeOff`, `UserSyms`, `Isa`, ... (make the full list
from the builtins, minus those that exist in Mma). Write the docstrings first; later review
how these functions are designed (names, overlaps, which are still needed).

## GitHub issues

114 open issues (2026-12-07), most from 2016-2020. Triage: reproduce each bug on master.
Already fixed: close with a comment naming the commit (or "fixed by stage E" etc. when no
single commit). Small bugs still present: fix on a branch, one commit per issue with
`Fixes #N`, run the affected test files after each, the full suite after a batch. Feature
requests and design notes: keep, or close as superseded where the plan already covers them.
Found while triaging, not yet issues: `x = 2; x + 1` on one line fails in the REPL
(`toplevel` head; same as #186); `(x^a)^b` and `x^(a^b)` both print `x^a^b`; `bi"..."` is
documented but `@bi_str` is not defined; `Apply(Plus, t)` changes `t` (#154).

## REPL

Syntax highlighting and parenthesis matching in the Symata REPL, the kind of thing that was in
OhMyREPL and is now in the Julia REPL. Also formatted help output, like the Julia REPL's.

## Shifrin examples

Book: L. Shifrin, *Mathematica Programming: An Advanced Introduction* (2008), in
`dev/Shifrin2008.pdf` (not in git). `symata_test/shifrin_test.sj` covers pp. 26-121 and runs
with every test run. The rest: Ch. IV to p. 214, Ch. V pp. 214-355, Ch. VI pp. 355-408.

- Survey by chapter. Each example: works (becomes a test), wrong answer (recorded as a bug, see
  below), or missing feature (wish list).
- New examples go in a separate integration suite, run on request (script or environment
  variable), not on every test run. Maybe an occasional CI job.
- Bugs in code that E will change: record the failure, don't pin the current output.
- Store short examples with page references, not text from the book.
- Progress and open findings: `shifrin_survey.md`.

## SymPy to Julia

Long-term goal: depend less on SymPy. Start with functions close to the core, those that
rewrite expressions by rules rather than need deep algorithms. Parts, mapping, and pattern
functions are already Julia.

Currently SymPy, close to the core (first group, roughly in this order):
- `Denominator`: DONE 2026-12-06 (Julia, shares `numden` with `Numerator`; Mma rules for complex rationals and `(p/q)^x`).
- `Expand`: DONE 2026-12-06 (`src/expand.jl`, Mma semantics; options still go to SymPy;
  `ExpandA` an alias). 2-4x faster than SymPy; a product of several sums is only at parity
  (each term goes through the evaluator; building canonical terms directly is the next step).
  Needed a consistent canonical order first (merged: canonical-times, canonical-times-fix).
- `D`: DONE 2026-12-06 (`src/derivative.jl`): rules plus a table of partial derivatives
  (D_TABLE_SRC, Symata syntax in Slot(i)); `Derivative(n...)(f)(args)` as in Mma, evaluated to a
  pure function when known; converts to/from SymPy Derivative and Subs (src/sympy.jl).
  Not done: D of Integrate (fundamental theorem), Piecewise, NonConstants option, user-set
  derivatives (`Derivative(1)(f) = ...` as a definition).
- `Collect`, `CoefficientList`: DONE 2026-12-06 (`src/collect.jl`, Mma semantics, several variables).

Second group: `Together`, `Cancel`, `Apart` (and `Factor`). DONE 2026-12-07 (`src/poly.jl`,
`src/ratfun.jl`; tests `test/poly_test.jl`, `symata_test/ratfun_test.sj` with Mathematica's
values). Checked DynamicPolynomials first: loads in 0.5 s, GCD correct up to units, but the
first `gcd` call compiles for 12 s; not used. Still SymPy: options, `Apart` with floats or
with denominator factors in several variables (parametric partial fractions need rational
function coefficients), and splitting a factor of degree >= 4 with no rational roots.
Differences from Mathematica (noted in ratfun_test.sj): Symata's `Times` does not combine
`x^(-1)*x^(-a)` into `x^(-1-a)` (a core issue); `Together(1/Sqrt(1+x) + 1/(1+x))` cancels
the common factor; `Apart` splits when coefficients contain `Sqrt(2)` (Mma declines); Mma
rewrites `1/Sin(x)` as `Csc(x)` inside `Together`. Possible speedups: coefficients are
`Rational{BigInt}` throughout (GC dominates timings); exponent vectors are `Vector{Int}`.
Decisions recorded at the start:
- `Factor` stays on SymPy for now (needs real factoring algorithms).
- Write our own polynomial layer (not AbstractAlgebra/Nemo: heavy, FLINT binaries, banner).
  Convert an expression to an internal sparse form (exponent vector -> exact coefficient;
  non-polynomial subexpressions such as `Sin(x)`, `Sqrt(2)` become variables), do arithmetic,
  division and GCD there, convert back. Keep it behind a small interface (to-poly, gcd, div,
  from-poly) so a backend could be swapped later. GCD in one variable first; multivariate GCD
  (recursive primitive-part / subresultant) after.
- What each needs: `Together` = common denominator (max power of each identical factor; easy)
  plus cancelling (GCD). `Cancel` = GCD of numerator and denominator. `Apart` = factor the
  denominator in one variable, then split; can handle denominators already factored (or simple)
  and fall back to SymPy otherwise. Mma keeps `Together`'s denominator factored as written.
- Test oracles: SymPy (while it remains) and Mathematica (`/usr/local/bin/wolfram -noprompt
  -run 'Print[InputForm[{...}]]; Exit[]'`).

Stay with SymPy for now: `Simplify` and the other simplifiers, `Integrate`, `Limit`, `Series`,
`Sum`, `Product`, `Solve`, `DSolve`, transforms, most special functions.

While both exist, SymPy can serve as a test oracle for the Julia versions.

Before writing a function from scratch, look for it in Julia: Base (`digits`, `evalpoly`,
`string(x; base)`), the standard library, or a package. Small, stable code can be vendored
from a package instead of adding a dependency. This applies to missing builtins as well
(`FromDigits`, `RealDigits`, ...).

## Canonical order

Orderless expressions (`Plus`, `Times`) are sorted into a canonical order, and `Sort` uses the
same order. More depends on it than display: structural equality (`a + b` and `b + a` must be
the same expression), the result of `Part` and `Position` on sums and products, the order in
which Orderless matching tries terms, and anything a user writes that assumes Mma's order.
Symata's order differs from Mma's for products of several factors (`core.md`, "Other known
problems"), and there is no written specification. To do: write down the order Symata
uses (following Mma where it is known), then add tests that check it, including mixed numbers,
symbols, powers, products, and nested expressions.

## Notebooks

The ten notebooks in `TutorialNotebooks/` show what worked when they were written.
- Keep them as Jupytext text files (`.jl` percent format) paired with the `.ipynb`, so they
  can be edited and diffed as text; regenerate outputs by executing. No widgets are used, so
  nothing is lost. (`tutorial_scripts/`, untracked, is an older nbconvert export.)
- New material: a pattern matching notebook (Orderless/Flat matching, conditions, rule order);
  more Shifrin examples (notebooks 04 and 10 already use some).
- Choose examples that show what Symata does and present them economically. Stay with the kind
  of topics already there; no application case studies (inventory, business, etc.).

## README: Features section

A short section listing what Symata supports, kept up to date. Candidates: pattern matching
(blanks and sequences, Orderless/Flat matching with backtracking, conditions, rule ordering by
specificity; say how close to Mathematica it is in function, not speed), scoping constructs and
how they bind (after E), flow control, exact arithmetic that promotes to `BigInt`, calling Julia
and compiling to Julia. Each claim checked against tests before it goes in.
Write it with the next registered release: the README on GitHub is read by people who install
the registered version, so it should not advertise what only master has.


## Mathematica syntax

Consider accepting Mathematica syntax as input, in addition to (or instead of) the Julia-based
syntax. Symata follows Mma's semantics closely, and Julia syntax fits its expressions poorly:
no `/.`, `//.`, `/;`, `/@`, `@@`, `#`/`&`, `f @ x`, `x // f`, `<>`, `=.`; extra parentheses
(`Module([y], (a; b))`, because `;` in a call starts keyword arguments); `_`?p`` for `_?p`.
Options to look into:
- Revive `jlapeyre/SymataSyntax.jl` (last updated 2020, Julia 0.7): a Mma-syntax shell inside
  the Symata REPL, Jupyter support, reading files. It used the Python package Mathics to parse
  and format.
- A parser written in Julia, or adapted from an existing one, e.g. one of Richard Fateman's
  Mma parsers (Common Lisp).
- Short of that: better Julia-legal forms for the common Mma shorthands.

## Builtins that differ from Mathematica on purpose

`Trace()` switches tracing of evaluation on and off; Mma's `Trace(expr)` returns the evaluation
steps. Keep Symata's for now. If we implement Mma's later, rename Symata's (e.g. `STrace`)
rather than drop it. The same approach applies to other builtins whose Symata behavior we
prefer to Mma's.
