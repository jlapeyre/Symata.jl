# Symata.jl release notes

## Unreleased (since 0.5.0)

Mostly a rework of the core: pattern matcher, evaluation loop, flow control, and the representation
of expressions. Details of each stage are in `dev/core.md`, section 9.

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

### Evaluation and flow control

- `Throw` is caught by a `Catch` anywhere above it, including inside `Map`, `Table`, `Plus`, etc.
- `Break` and `Continue` in a called function act on the enclosing loop.
- `Return` returns from user functions and from `Function`.
- An uncaught `Throw` at top level gives `Hold(Throw(v))` (was `Throw(v)`).
- A `Throw` in the left-hand side of `Set` stores nothing.
- Rule chains may be up to 4096 steps long (was 10; `f(11)` failed for a recursive `f`).
- `Do` over a symbolic range ran one iteration too few.
- `x -> (a; b)` kept only `a`.
- Adjacent `Sequence` arguments are spliced correctly. `h(Sequence(), Sequence(), a)` applied a
  2-argument rule.
- `FixedQ` of a freshly evaluated expression is `True`.

### Numbers

- `Int`, `Rational`, and `Complex` arithmetic promotes to `BigInt` on overflow. `2^100` was `0`,
  and some `Rational` operations threw `OverflowError`. Results narrow back to `Int` unless
  `BigIntInput(True)`, so `BI(2)^3` is an `Int`.
- Big integer literals are `BigInt` (were `Int128`).
- `2^(-70)` was `ComplexInfinity`.

### New

- `With` is implemented. Before, it evaluated its arguments and assigned them globally.

### Performance

- Rule application and pattern matching are 2-25x faster than in 0.5.0, other benchmark cases
  mostly 1.5-3x. Applying an anonymous function (`Map(x -> x + 1, ...)`) is about 25% faster.
  See `dev/bench_log_rel.md`.
