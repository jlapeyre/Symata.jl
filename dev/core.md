# The Symata core: structure and state

This describes the part of Symata that every computation passes through: the expression and symbol
types, the evaluation loop, builtin dispatch, rules and pattern matching, canonical ordering, and
scoping. It says how each part works, how it differs from Mathematica (Mma), and what state it is
in. The last section lists candidate redesigns.

Written 2026-12-05 against master `aabbe3e`; updated through stage C.4 (section 9). Timings are from Julia 1.13 on one machine; use
them to compare, not as absolutes. Line numbers will drift; function names will not.

## 1. The pipeline

```
input line
  -> Julia parser (Meta.parse)                    Expr
  -> extomx                 AST_translation.jl    Mxpr
  -> symataevaluate         evaluation.jl         doc query, counters, Out/ans/history
  -> trysymataevaluate                            catches ArgCheckErr, RecursionLimitError
  -> doeval -> infseval -> meval (recursive)      evaluation.jl
  -> wrapout / Output.jl                          printing
```

Symata syntax is Julia syntax. The Julia parser produces an `Expr`; `extomx` rewrites it to an
`Mxpr` (`a - b` becomes `Plus(a, Times(-1, b))`, `x_` becomes `Pattern(x, Blank())`, and so on).
Most of the core is `doeval` and what it calls.

## 2. Data structures

### Expressions: `Mxpr` (mxpr.jl)

```julia
mutable struct Mxpr
    head::Any
    args::Vector{Any}
    fixed::Bool        # "at fixed point in the current environment"
    canon::Bool        # "already in canonical order"
    syms::Vector{Symbol}      # free symbols, used to decide whether re-evaluation is needed
    age::UInt64        # timestamp, set at creation and by setfixed
end
```

- The head is only in the field `head` (since stage D.2; before, it was also the type parameter,
  `Mxpr{:f}`). A head may be a symbol or anything else (an `Mxpr`, a Julia function).
- `mxprnewhead` still builds a new object that shares the fields, rather than changing the head
  in place.
- Code that selects a method by the head of an argument uses `@headdispatch` (headdispatch.jl):
  see section 4.
- Every `mxpr(...)` call allocates the struct and the args vector, and increments the global
  timestamp. A new expression's `syms` is the shared empty vector `NOSYMS`; `ownsyms!` replaces it
  with a vector of its own before the first symbol is added.

### Symbols (mxpr.jl)

- A Symata symbol's name is a Julia `Symbol`. Its data is an `SSJSym` in a symbol table:
  value (`val`, a one-element vector), attributes (`Dict{Symbol,Bool}`), downvalues, upvalues,
  compiled copies of the downvalues and upvalues (section 6), `age`, and `definition` (the `Set`/`SetDelayed` expression, for printing definitions).
- A symbol that has no value is bound to itself. `meval(s::Symbol) = symval(s)`. Looking up an
  unknown symbol creates its table entry.
- Symbol tables are per context (`SYMTABLES`). There are two in use: `System` and `Main`.
  `sjimportall(:System, :Main)` copies `System`'s entries into `Main`, sharing the `SSJSym`
  objects. Lookups go through `CurrentContext`. Qualified symbols (`Qsym`) are an unfinished
  experiment.
- Downvalues and upvalues are vectors of `RuleDelayed(HoldPattern(lhs), rhs)`. Downvalues whose
  lhs has no pattern constructs (`f(1) = 2`) are kept apart (`ldownvalues`, with a hash index
  `ldvindex`) and tried first. The other downvalues are kept ordered by `rule_rank` (match.jl);
  see section 6. Upvalues are ordered the same way.

### Global state (mxpr.jl, kernelstate.jl)

- `evalage`: one counter, incremented by every `mxpr()` and every `setsymval`.
- `MEVAL`: recursion depth counter, trace flags, downvalue/upvalue try counters, localization
  counter.
- `MEVAL.rule_fired`: set by `meval_apply_all_rules`, read by `infseval` (for `Return`, section 8).
- `Kerneloptions`, `Output` history, `LineNumber`, `DOWNVALUEDEFDICT`/`UPVALUEDEFDICT`
  (definitions keyed by the rule's lhs, for printing).

## 3. The evaluation sequence (evaluation.jl)

### `infseval`: the fixed-point loop

`doeval(x)` calls `infseval(x)`.

For an `Mxpr`:

1. If any free symbol in `mx.syms` is newer than `mx.age`, clear `mx.fixed`
   (`checkdirtysyms`). An empty `syms` counts as dirty.
2. If `mx.fixed`, return `mx`. This is the cache hit.
3. `mx = meval(mxin)`. If the result is fixed, return it. `meval` marks its result fixed when no
   rule changed it (below), so this is the usual exit.
4. If `mx == mxin` (a full structural comparison), set fixed on both and return.
5. Otherwise loop: `mx1 = meval(mx)` until `mx1` is fixed or `== mx`. If a user rule fired in
   the previous pass and `mx1` is `Return(x)`, it is replaced by `x`. More than 4096 extra passes
   (Mma's `$IterationLimit`; it was 10, so `f(n_) := f(n - 1)` failed for `f(11)`)
   throws `RecursionLimitError`.

For a `Symbol`: `meval` it (look up its value); if that changed, `infseval` the value. Numbers,
strings and other atoms are returned as is, except that `Complex` with zero imaginary part,
`Rational` with denominator 1, and `±Inf` are normalized.

### `meval`: one evaluation step

`meval(mx::Mxpr)` increments the depth counter (limit 1024), then:

1. **`meval_arguments`**
   - Evaluate the head with `doeval`.
   - Evaluate the arguments according to the head's attributes: `HoldFirst`, `HoldRest`,
     `HoldAll` (but `Evaluate(x)` inside is evaluated), `HoldAllComplete`. `Unevaluated(x)` is
     not evaluated and is unwrapped afterwards unless held.
   - Splice `Sequence(...)` into the argument list unless `SequenceHold`/`HoldAllComplete`.
   - `List` has its own method, which also deletes `Nothing` elements.
2. **Free symbols**: `setfreesyms(nmx, revisesyms(mx))` copies the input's free-symbol set,
   replacing symbols that have changed since `mx` was made by the free symbols of their values.
3. **`meval_apply_all_rules`**
   1. `Flat`: `flatten`.
   2. `Listable`: `threadlistable`, `f([a,b],c) -> [f(a,c), f(b,c)]`.
   3. Canonicalize: `canonexpr_mxpr!`. For `Plus` and `Times` this sorts the arguments, combines
      numbers, collects like terms, and handles `0`, `Infinity`, `Indeterminate`. For `Power` it
      distributes numeric powers over products. For other `Orderless` heads it only sorts.
      Arithmetic on `Plus`/`Times` lives here, not in builtin rules.
   4. **User upvalues**: for each symbol at level 1 (an argument, or the head of an argument)
      that has upvalues, in sorted order, try its upvalues until one fires. Skipped while no
      symbol has upvalues (`NUM_UPVALUE_SYMS`).
   5. **User downvalues**: look up a downvalue with a literal lhs, then try the others in order;
      the first match wins.
   6. If a user rule fired, return its result; `infseval` evaluates it again.
   7. **Builtin rule**: `apprules(res)` (section 4). If the result is not an `Mxpr`, return it.
   8. Merge argument free-symbol sets into `res.syms` if it is still empty.
   9. If none of steps 1-7 changed the expression, mark it fixed. "Changed" is by identity: each
      step returns its input object when it does nothing. Canonicalizing `Plus` and `Times`
      works in place, so there the test is also that the length did not change (sorting keeps
      it; every other change merges arguments). Not done if `meval_arguments` unwrapped an
      `Unevaluated` argument: that argument has not been evaluated.

The result goes back to `infseval`, which calls `meval` again only if a rule changed it.

### Comparison with Mma's standard evaluation

| Step | Mma | Symata |
|---|---|---|
| Head, then args, Hold attributes, `Evaluate`, `Unevaluated` | yes | yes |
| Splice `Sequence` | yes | yes |
| `Flat`, `Orderless`, `Listable` | Flat, Orderless, then Listable | Flat, Listable, then sort |
| Rule order | user upvalues, builtin upvalues, user downvalues, builtin downvalues | `Plus`/`Times` arithmetic, user upvalues, user downvalues, builtin |
| Re-evaluation | evaluate the result of any rule that fires, until nothing changes | the same; then repeat `meval` on the result until it is fixed or `==` the previous result |
| Avoiding re-evaluation | internal "evaluated" flag and timestamps | `fixed` bit, `age`, free-symbol vector |

User rules run before the builtin rule, so a user rule can refine a builtin for particular
arguments (after `Unprotect`). The exception is `Plus` and `Times` arithmetic, done in
canonicalization before user rules, so a rule for `Plus(u, u)` never sees it (`u + u` is already
`2u`). In Mma arithmetic is part of the builtin rule.

Example, `g(0)=1; g(n_) := n*g(n-1)`, then `g(3)`: 10 `meval` calls. `g(50)` takes 0.44 ms and
allocates 245 kB, about 9 µs and 5 kB per level (1.26 ms and 530 kB before stage A).

## 4. Builtins: `@mkapprule` and `@doap` (apprules_core.jl)

```julia
@mkapprule Cos nargs => 1        # registers BUILTIN_RULES[:Cos] = mx -> do_Cos(mx, margs(mx)...)
                                 # plus a fallback do_Cos(mx::Mxpr{:Cos}, args...) = mx
@doap Cos(x::Number) = cos(x)    # defines do_Cos(mx::Mxpr, x::Number)
@builtin apprules(mx::Mxpr{:Foo}) = ...   # a builtin rule written by hand; registered the same way
```

The evaluation loop calls `apply_builtin(mx)`, which looks up the head in `BUILTIN_RULES`
(a non-symbol head goes to `do_GenHead`). `apprules(x)` still works for other callers.

- `@mkapprule` also sets the symbol `Protected`, registers it as a system symbol, records a doc
  string, generates an argument-count check (`nargs`), and handles options (`options => Dict(...)`,
  converted from trailing `Rule`s to Julia keyword arguments).
- `apprules(x) = x` for heads with no builtin rule.
- Dispatch is on the head (a table lookup, since stage D.1), then on argument types, by Julia
  multiple dispatch. There are 269 `@mkapprule` calls, 492 builtin rules and 451 `do_*` functions.
- Non-symbol heads go to `do_GenHead(mx, head)`. Methods exist for `Function(...)` heads
  (function.jl), operator forms (`Map(f)(list)`, via `@curry_first` etc.), and Julia functions
  (`invokelatest`).
- A Python exception from SymPy is caught in `apprules_catch_python`, reported, and the
  expression returned unevaluated.

**Head dispatch.** A method that selects on the head of an argument is written as before,
`do_Power(mx, b::Mxpr{:Times}, e::Integer)`, and goes through `@headdispatch` (directly, or via
`@doap`, `@mkapprule` and the curry macros). The macro rewrites it to take a head tag for each
argument, `_hd_do_Power_3(::Head{:Times}, ::HeadTag, mx::Mxpr, b::Mxpr, e::Integer)`, and `do_Power`
gets one `@inline` entry method per arity that looks up the tags (a `Dict`, about 7 ns) and calls
the rewritten methods. Julia's rules of specificity apply to the tags as they did to `Mxpr{:h}`.
The functions that do this are listed in `HEAD_DISPATCHED`, and `check_headdispatch()` (run by the
tests) verifies that none of their methods bypasses the macro. Details at the top of
headdispatch.jl.

**State.** The macro layer works and is easy to use. Argument types are `Any`, so `do_*` calls are
a runtime dispatch, now with a tag lookup in front. The evaluation loop is `@nospecialize`.

## 5. The fixed-point cache: `fixed`, `canon`, `age`, `syms`

The goal: avoid re-evaluating an expression whose value cannot have changed. An expression is
marked fixed when evaluation leaves it unchanged. It stays valid until some free symbol in it is
assigned (its `age` becomes newer than the expression's).

**State.**
- Correctness depends on every builtin and every helper setting and clearing the bits correctly.
  The code has `unsetfixed` and `setfixed` calls placed to fix particular bugs (`do_Set`,
  `applyupvalues`, `Part` assignment, `canonexpr!(::Power)` has a commented-out `setfixed` with a
  counterexample). `mxprcf` creates expressions pre-marked fixed and canonical, on trust.
- It costs a timestamp increment per expression, a copy of the free-symbol set, a structural
  `==` after each `meval` that changed the expression, and walks over free-symbol sets.
- `canon` is checked in `meval_apply_all_rules`, but a newly built `Mxpr` always has it false.
- Measured in stage C.1 (below): the cache is essential, and its bookkeeping costs 5-20% on
  freshly built expressions.
- `Pop!` depends on it: it is not `HoldFirst`, so it mutates the value of its argument, and that is
  the stored expression only because a cache hit returns the stored object itself.
- A builtin that leaves its input unchanged is not run again only because of the cache; without
  it, a failing SymPy call runs (and warns) twice.

### Measurement (stage C.1)

Cache hits turned off (`is_fixed(::Mxpr)` always `false`; bookkeeping still done), Julia 1.13.
`scripts/bench_cache.jl` times expressions that use stored values:

| Expression | Cache on | Cache off |
|---|---|---|
| `lst` (stored 1000-element list) | 3.5 µs | 975 µs |
| `Length(lst)` | 5.5 µs | 974 µs |
| `p` (stored 136-term polynomial) | 3.5 µs | 750 µs |
| `Do(Length(p), [100])` | 0.12 ms | 84 ms |
| `Map(Head, big)` (500 elements) | 0.43 ms | 30 ms |
| `Table(Part(lst, i), [i, 1, 100])` | 0.16 ms | 113 ms |
| `(a = 1; Part(big, 3))` (`big` depends on `a`) | 4.6 ms | 42 ms |

Without the cache, each use of a stored expression re-evaluates all of it. On the
`scripts/bench_core.jl` expressions, which mostly build new expressions, turning hits off costs
0-4x (`Count(lst, f(_Integer))` 0.33 -> 1.3 ms, `g(50)` unchanged). The test suite's second run
takes 7.1 s with the cache and 7.3 s without. With the cache off, 5 tests fail: 4 test `FixedQ`
itself, and one is `Pop!` (above).

The cost of the bookkeeping, from profiles (inclusive counts in `mergeargs`, `revisesyms`,
`newsymsdict`, `Dict`): about 15% of `g(50)`, 5-7% of `ReplaceAll(lst, f(x_Integer) => x^2)`,
15-20% of `Map(x -> x + 1, Range(10000))`. Most of it was the `Dict` allocated for every new
`Mxpr` and filled by `mergeargs`.

The free-symbol set was then changed from a `Dict` to an unordered `Vector{Symbol}` (sets are small;
membership is a scan with `===`), new expressions share one empty vector, and the upvalue check no
longer sorts a copy of the set on every `meval`. That made most benchmarks 5-10% faster
(`g(50)` 253 -> 232 µs, `Map(Head, big)` 435 -> 390 µs). `Map(x -> x + 1, Range(10000))` did not
change: the `Dict` time attributed to it above was really in applying the `Function`, which makes
a new symbol from a string, sets its `Temporary` attribute, and `deepcopy`s the body on every call
(about 75% of the time; see section 8 and stage E).

## 6. Rules and pattern matching (match.jl, pattern.jl)

### Definitions

- `f(x_) := rhs` (`setdelayed`) stores `RuleDelayed(HoldPattern(f(x_)), rhs)` in `f`'s
  downvalues, replacing a rule whose lhs is equal (`downvalue_lhs_equal`, which is `litequal`, so
  `f(1)` and `f(1.0)` differ).
  - If the lhs has no pattern constructs, the rule goes in `ldownvalues`, indexed by
    `LitKey(lhs)` in `ldvindex`. `LitKey` hashes the expression and compares with `litequal`
    (integers of any type compare with `==`, floats with `==`, other numbers with `===`).
  - Otherwise it is inserted into `downvalues` after the rules whose `rule_rank` is less or
    equal. No other rule is recompiled or moved.
- `f(args) = rhs` (`do_Set` for an `Mxpr` lhs) evaluates the head and arguments of the lhs, then
  stores a rule the same way.
- `x = v` and `x := v` both store into the symbol's value; `:=` stores it unevaluated, and the
  fixed-point loop evaluates it on each use. There are no OwnValue rules with patterns.
- `g(f(x_)) ^= rhs` (`UpSet`) stores the rule in the upvalues of each symbol at level 1 of the
  lhs: an argument that is a symbol, the head of an argument, `h` for an argument `x_h`, nothing
  for `x_`. Upvalues are kept ordered by `rule_rank`, like downvalues, but are not indexed.

`rule_rank(lhs)` is a pair: the generality of the most general element of the lhs, and the sum of
the generality of all elements. Generality: literal -1, blank with a head (or a test or
condition) 1, blank 2, sequence pattern 3 or 4. So `f(1, x_)` comes before `f(x_, y_)`, and
`f(g(x_))` before `f(x_)`. `f(_)` and `f(x_)` tie and keep definition order. This is simpler than
Mma's ordering.

### Applying a rule

`trysymbolrule` -> `match_and_replace`:

1. The lhs was compiled (`compile_pattern`) when the rule was stored. Symbols keep compiled rules
   in `cdownvalues`/`cldownvalues`/`cupvalues`. `ReplaceAll` and friends compile their rules once
   per call.
2. Match (below). A `Condition` on the rhs is the last step of the match, so if it does not
   evaluate to `True` the matcher backtracks and tries other matches.
3. `substcopy` builds the result from the rhs, replacing pattern names with captures. It builds
   new expressions, so the result is evaluated. Substitution is hygienic: a name bound by a
   `Function`, `Module` or `With` in the rhs is not replaced there.

### The matcher

`compile_pattern` turns a pattern expression into a tree of `PNode`s: `PLit` (an atom or a
subexpression with no pattern constructs), `PBlank`, `PSeq` (`__`, `___`), `PNamed`, `PTest`,
`PCond`, `PAlt`, `PExcept`, `POptional`, `PRepeated`, `PExpr`. Literals in a pattern are
compared with `litequal`, as Mma's `SameQ` does: integer types are equal to each other, float
types to each other, and `1` does not match `1.0`. Literal downvalues use the same comparison.
Each pattern name gets a slot;
captures are a `Vector{Any}` indexed by slot (`MState`). Blank heads are resolved
(`_Integer` -> `Integer`). `HoldPattern` is removed.

Matching is depth first. Each `pmatch` method takes a continuation `k` (match the rest; return
`true` on success). A binding is undone if `k()` fails. Arguments of an `Mxpr` are matched by
`matchseq`, which tries each length for a sequence pattern (shortest first for blanks, longest
first for `Repeated` and `Optional`). The lengths are bounded by the minimum and maximum lengths
of the following patterns and by the run of arguments with the required head.

- `Orderless` head: `match_orderless` matches literal patterns first, then other single
  patterns, then sequence patterns, each against any unused argument (sequences against subsets).
- `Flat` head: a single (non-literal) pattern also matches a run of two or more arguments,
  wrapped in the head. A run of one matches the argument itself, as if the head had `OneIdentity`.
- `PatternTest` on a sequence tests each element. `Except` tests its pattern with captures
  undone afterwards. When one `Alternatives` branch matches, names that occur only in the other
  branches are bound to `Sequence()`.
- Attributes are read from the expression's head at match time, so they apply to patterns like
  `f_(x__)` too.

Common cases avoid closures: literal arguments, `_h`, `x_h` and `_h`test``. A pattern with no
names shares one empty state.

**Limits.**
- The search for `Orderless` and `Flat` heads is exponential in the worst case. It is pruned
  only by argument counts and by trying literals first.
- `Flat` without `OneIdentity` is treated as if it had it.
- Missing: a rule for a `Flat`, `Orderless` head does not match a subset of the arguments
  (`a + b + c /. a + b -> x` gives `a + b + c`; Mma gives `c + x`). In
  `test/known_bugs_test.jl`.
- `Table(x, [x, 3])` in a rhs is not protected from substitution (Mma does not protect it either).

Tests are in `symata_test/pattern_test.sj` (sections "Backtracking, Orderless and Flat" and
hygiene) and `symata_test/up_downvalue_test.sj` (downvalue lookup and order).

## 7. Canonical ordering and arithmetic (sortorderless.jl, lexcmp.jl, arithmetic.jl)

`Plus` and `Times` are evaluated by `canonexpr_orderless!`, called from the evaluation loop
before builtin rules:

1. Check for `0`, infinities, `Indeterminate`; convert numeric subexpressions to floats if any
   argument is a float.
2. Combine runs of numbers (`loopnumsfirst!`).
3. Distribute `-1` over a `Plus` in `Times(-1, Plus(...))`.
4. Sort (`orderexpr!`), following Mma's order: numbers first, then by type, then lexically.
5. Combine remaining numbers, then collect terms that differ by a numeric coefficient or
   exponent (`collectordered!`).

`mmul`, `mplus`, `mpow` do exact arithmetic (`12/6 -> 2`, `13/6 -> 13//6`, integer factors out of
roots). Exact results do not overflow: a result too large for `Int` is a `BigInt`, and a `BigInt`
result that fits is an `Int` again (not with `BigIntInput(True)`). No exceptions: `Int` and
`Rational{Int}` use `Base.add_with_overflow`/`mul_with_overflow` and fall back to `Int128` or
`BigInt`; `Complex{Int}` with parts below 2^31 and integer powers with a small enough bit bound
are computed directly. An integer literal too large for `Int` is read as `BigInt` (Julia's parser
gives `Int128`, which wraps).

**State.** Works and is tested heavily through the test suite. It is special-cased code rather
than rules, which is also how Mma does it. It is a candidate for later performance work, not
redesign.

## 8. Scoping and control flow

- `Module([a = init], body)` (module.jl, `do_Module`): each time the `Module` is evaluated,
  evaluate the initial values, rename each local to `a!n` (a new global symbol with
  `Temporary`) in a copy of the body, assign the initial values, evaluate the body, and delete
  the locals that do not occur in the result. Stage E; before, locals were renamed once when
  `SetDelayed` stored the rule, and `LModule` deleted them after every call.
- Every `Set` of a symbol adds its name to the REPL completion list (`add_completion_symbols`).
  It skips `a!n` names; before E it re-sorted the list each time, which made `Module` calls 40x
  slower once each call had new names.
- `Function(x, body)(arg)` (function.jl): substitute `arg` for `x` in a copy of the body with
  `substcopy` and evaluate it (stage E; before, it bound a renamed global symbol).
  `substcopy` renames a variable bound by an inner `Function`, `Module` or `With` when a
  substituted value contains it (capture avoidance).
- `With([x = v], body)` (module.jl) evaluates `v`, substitutes it for `x` in the held body
  (not inside an inner `Function`, `Module` or `With` that binds `x`), and evaluates the result.
  Nothing is assigned. `x := v` substitutes `v` unevaluated.
- `Table` and `Do` save the iterator symbol's value, assign each value, and restore it (dynamic
  scope, like `Block` and Mma). `Do` was lexical before stage E. `NTable` renames (lexical).
- `Block` saves and restores values and definitions.
- `Throw`, `Break`, `Continue` set the state `FLOW` (kind, thrown value, tag; exceptions.jl),
  and evaluation then returns normally until something handles it ("unwinding"). Not Julia
  exceptions: a Julia `throw` records a backtrace and costs about 10 µs (stage C.4 below).
  - While `FLOW` is set, `infseval` returns its input, `meval_arguments` stops evaluating
    arguments, and `meval` applies no rules. A builtin that evaluates subexpressions itself
    (`Map`, `Table`, `Nest`, ...) gets them back at once and unevaluated; its result is
    discarded. Nothing is marked fixed while unwinding.
  - `Catch(expr)` takes the value from `FLOW` (not from the result) if it is an untagged throw;
    `Catch(expr, form)` if it is a tagged throw whose tag matches `form`.
  - `Do`, `For`, `While` evaluate their body with `loopeval`, which clears a `Break` or
    `Continue` and stops the loop on a `Throw`. This is dynamic, as in Mma: a `Break()` in a
    function called from a loop body exits the loop.
  - `doeval_toplevel` (used by `symataevaluate` and `symparseeval`) reports an unhandled one,
    clears it and returns `Hold(Throw(v))` etc.
  - A builtin that changes state after evaluating something itself must check
    `is_unwinding()` first. `Set` does, for `f(args) = v` and `x[i] = v`. A SymPy error while
    unwinding is not reported (SymPy got unevaluated arguments).
- `Return(x)` is a value. It is unwrapped by `infseval` when the previous pass fired a user
  rule (so it returns from the function), at `Function` application, at the end of a `Module`,
  and by `Do`. `For`, `While`, `CompoundExpression` return it as is, so it reaches one of those.
  `Return` inside `Map`, `Table` etc. in a function body does not exit the function.
- On an error (a Julia exception), `doeval_toplevel` restores the `meval` depth count and clears
  `FLOW`. `Do` deletes its iterator symbol and `Module` its locals in a `finally`; `Table`
  restores its iterator in a `finally`.

**State.** Module locals live in the global symbol table, as in Mma. The fixed-point cache compares
per-symbol ages, so assigning a local does not invalidate unrelated expressions. Locals kept
because they occur in a result are never removed (Mma counts references).

## 9. Assessment and candidate work

Roughly in the order I would do them. Each stage should leave the test suite passing.

**Benchmark log.** `dev/bench_log.md` records a fixed set of operations
(`scripts/bench_history.jl`, 34 cases, each with a correctness check) on every milestone
commit since 0.5.0, so that slow drift across stages is visible, not only the change from the
previous commit. After finishing a stage, before merging: `scripts/bench_history.sh <label>:HEAD`
(about 1.5 minutes), and commit `dev/bench/`, `dev/bench_log.md` and `dev/bench_log_rel.md` with
the stage. `bench_log_rel.md` gives each run as a percentage of 0.5.0 and marks in bold a time
more than 10% above the best earlier run, so drift shows even after a later partial recovery.
`scripts/bench_render.sh` writes HTML and PDF versions next to them (not committed).
`bench_core.jl` and `bench_flow.jl` remain for quick A/B comparisons while working.

First backfill (2026-12-06, 0.5.0 to D.1): nothing is slower than 0.5.0. Rules are 3-17x faster,
`Table` 3-6x, arithmetic and printing about 2x, SymPy calls unchanged. Drift that the
stage-by-stage comparisons missed:
- C.2 made the plain loops 10-23% slower (`Do` 792 -> 903 µs, `Do` with `Continue` 3712 ->
  4569); `bench_flow.jl` did not exist yet. D.1 recovered part of it. Not investigated.
- The new matcher (run "Matcher", b7445ac; B adds the literal-number fix) made
  `ReplaceAll(prods, a * f(x_) => x)` slower than A (1286 -> 1711 µs; 1504 at D.1). The rule
  matches nothing (known bug: Flat, Orderless subset), so this times 200 failures. The old
  matcher had no Flat or Orderless matching and failed at once on the argument count; the new
  one tries every assignment, and for the Flat head `Times` wraps each subset of 2 and 3 of
  the remaining arguments in a new `Times` to try against `f(x_)`, which cannot match a
  `Times`. Possible fix: skip Flat grouping when the pattern has a literal head other than
  the expression's.
- `Count` 284 -> 519 at B, 279 at Matcher and 287 at C.1: probably a bad run.
- `Map(Function(x, x^2), ...)` 4890 µs at A, 5400-6200 since the new matcher. Not investigated.
- `Map(x -> x + 1, Range(10000))` varies 57-89 ms between runs (garbage collection: 60k
  temporary symbols); do not read trends from it.

### A. Small, safe fixes (no design change)

Done (branch `core-cleanup`):

1. `args` field typed `Vector{Any}`.
2. Removed the `typ` and `key` fields, the disabled hash-consing, `alteval.jl`.
3. Rule patterns compiled once when stored; `ReplaceAll` compiles once per call.
4. `a - 1` translates to `Plus(a, -1)`.
5. `isless_patterns` simplified; `res` undefined path fixed.
6. `@test_broken` tests for the matcher (`test/pattern_broken_test.jl`).
7. Also fixed: `Definition` printed the lhs instead of an `UpSet` definition; two references to
   undefined variables.

Speedups on small benchmarks: 1.3x (`x+y+z`) to 5x (`h(25)` with 21 rules); `g(50)` 2.8x.

### B. New pattern matcher

Done (branch `new-matcher`). See section 6. All requirements are met except pruning the
`Orderless` search by heads, and indexing pattern rules by first argument (rules with a literal
lhs are indexed). The five `@test_broken` cases from stage A now pass and are ordinary tests.

Timings (`scripts/bench_core.jl`, Julia 1.13, master -> new matcher):

| Expression | Before | After |
|---|---|---|
| `g(50)` | 400 µs | 245 µs |
| `h(25)` (21 rules) | 98 µs | 33 µs |
| `ReplaceAll(lst, f(x_Integer) => x^2)`, 1000 elements | 2.5 ms | 1.3 ms |
| `MatchQ(Range(200), [x__, 200])` | 30 µs | 17 µs |
| `Count(lst, f(_Integer))` | 300 µs | 300 µs |
| memoized `fib` up to 1500 | 4.2 s | 50 ms |
| 3000 definitions `q(i) = i` | 5.7 s | 0.29 s |

### C. Evaluation loop

1. Measure the fixed-point cache (section 5). Done: keep it. The free-symbol set is now a shared
   empty vector until needed, which made most benchmarks 5-10% faster.
2. Re-evaluate only where something changed. Done: `meval` marks its result fixed if no rule
   changed it (section 3, step 8), so `infseval` stops after one pass. Before, an expression
   whose arguments changed but to which no rule applied (`f(i)` in a `Table`) got a second
   `meval` and a structural `==`.
   `Table(f(i), [i, 1000])` 2.0 -> 0.86 ms, `Table(a * i + b, [i, 1000])` 10.5 -> 3.9 ms,
   `Expand((a + b + c)^10)` 1.63 -> 1.42 ms; the other `scripts/bench_core.jl` timings did not
   change. This exposed a bug that the second pass had hidden: `splice_sequences!` skipped the
   argument after a spliced `Sequence`, so a rule that fired on the first pass saw
   `h(Sequence(), a)` for `h(Sequence(), Sequence(), a)`.
3. Rule order. Done (branch `rule-order`), reduced after a review (2026-12-05): user rules run
   before builtins, but `Plus`/`Times` arithmetic stays before user rules (section 3); the
   `Plus(u, u) ^:= v` case stays broken (`test/known_bugs_test.jl`). Fixed:
   - A user rule on a builtin never fired (`Unprotect(Length); Length(z) := 99` left
     `Length(z)` as 0).
   - Only the first free symbol with upvalues was tried (`p(a) ^:= 1; q(z, x_) ^:= 2` left
     `q(z, a)` unevaluated). Now every level-1 symbol with upvalues is tried.
   - `q(z, x_) ^:= 2` also stored a rule in the upvalues of `Pattern`.

   No builtin head has rules defined at load, and every head with an `apprules` method except
   `OldRange` is `Protected`, so the new order changes nothing until a user defines such rules.

   Upvalues are looked up only among level-1 symbols, and not at all while no symbol has any.
   Looking them up through the free-symbol set before the builtin made the `scripts/bench_flow.jl`
   loops 15-30% slower: it built the set for every expression, including the many that a
   builtin reduces to a number. Timings after the fix (Julia 1.13, master -> `rule-order`):
   `g(50)` 245 -> 218 µs, `h(25)` 33 -> 30 µs, the `bench_flow.jl` loops 0-7% slower (downvalue
   lookup on builtin heads, which the builtin used to skip by returning a non-`Mxpr`; one lookup
   for both is part of D), the rest unchanged within noise. `Count(lst, f(_Integer))` measured
   277-285 µs on master and 289-345 on `rule-order` in `bench_core.jl`, but 173 µs for both run
   alone; it runs none of the changed code (no evaluation in `cmatch`), and the allocations and
   symbol tables are the same.

4. Control flow. Done (branch `control-flow`), before C.3: its bugs are more common in
   ordinary code. See section 8 for how it works now. Fixed:
   - A `Throw` not directly in the body of `Catch` (inside `Map`, `Table`, `Plus`, `Sum`) was
     not caught and left the throw flag set; later evaluations through `symparseeval` returned
     their input unevaluated until something cleared it.
   - `Break()` in a function called from a loop was ignored or left the break flag set.
   - `h(x_) := (Return(x + 1); 0)` gave `Return(2)`.
   - An error left the `meval` depth count raised.
   - A chain of more than 10 rule applications (`f(n_) := f(n - 1)`, `f(11)`) threw
     `RecursionLimitError`. The limit is now 4096, Mma's `$IterationLimit`.
   - Found on the way: `Do(..., [i, a, a + 9])` with symbolic bounds ran 9 times, and
     `Continue()` in it skipped the increment of `i`; `x -> (a; b)` was translated to a
     `Function` whose body was only `a`.

   Changed behavior: an uncaught `Throw` at the top level returns `Hold(Throw(v))` with a
   warning (was `Throw(v)`); `Catch(expr)` does not catch a tagged `Throw` (as before, and as in
   Mma).

   First version (merged as `bab0322`): `Throw`, `Break`, `Continue` as Julia exceptions. Each
   one cost about 11 µs, because Julia records a backtrace on every `throw`. Replaced (branch
   `flow-flags`) by the `FLOW` state described in section 8. The old flags failed because
   `Catch` looked for `Throw(v)` in the result, evaluation went on after the flag was set, and
   `symparseeval` never cleared it; `FLOW` fixes those three things.

   Timings in ms (`scripts/bench_flow.jl`, Julia 1.13; before C.4, exceptions, `FLOW`):

   | Expression (1000 iterations) | Before | Exceptions | `FLOW` |
   |---|---|---|---|
   | `Do` with `Continue` on half | 4.27 | 9.78 | 4.16 |
   | `For` with `Continue` on half | 6.44 | 12.40 | 6.52 |
   | 500 caught `Throw`s in a `Table` | 2.88 | 8.62 | 3.24 |
   | `Table(fr(i), ...)`, `fr` uses `Return` | 8.14 | 8.08 | 7.76 |
   | `Do`, `For`, `While` with no control flow | 0.90, 2.39, 1.59 | same | same |

   `scripts/bench_core.jl` is unchanged within noise; `ReplaceAll(lst, f(x_Integer) => x^2)`
   may be 3-5% slower (1290-1330 µs before, 1370-1400 after, in repeated runs).

### D. Expression representation and builtin dispatch

Stop putting the head in the type: `Mxpr` with `head` and `args` fields only. Builtins are
looked up in a table from head symbol to handler (stored in the `SSJSym`, next to attributes and
downvalues), and the handler dispatches on argument types as now.

- Gains: no per-head types or compilation, heads can change in place, one code path for symbol and
  non-symbol heads, builtin rules become data that can be listed and overridden.
- Cost: `Mxpr{:X}` appears 473 times in `src/` as a dispatch type, plus the `@doap` signatures.
  `@mkapprule`/`@doap` can keep their surface syntax and register into the table, so most builtin
  definitions would not change. Internal methods that dispatch on `Mxpr{:X}` arguments need
  `if head(x) === :X` or a small helper.
- Can be staged: first route the loop's `apprules` call through a table (keeping `Mxpr{T}`), then
  remove the type parameter.
- Measured 2026-12-06 (Julia 1.13). Dispatch is not the cost: `apprules(mx)` takes 10-50 ns,
  the same as a `Dict` lookup of a handler and calling it. The cost is construction:
  `Mxpr{h}(...)` with `h` known only at run time takes 166 ns, against 29 ns with a constant
  head (an untyped struct with the same fields: 28 ns). Counting constructions on the
  `bench_core.jl` expressions, removing the parameter would save about 2% (`Map(x -> x + 1,
  ...)`, `x + y + z`), 3% (`Expand`), 9-12% (`Do`, `Table`, `g(50)`), 17% (`ReplaceAll` on
  1000 terms). So the first step alone gains nothing; the gain comes with the second.
  A cheaper alternative, if the second step stalls: cache a compiled constructor per head
  (155 -> 44 ns), only for builtin heads, since compiling one for each new user head costs
  milliseconds.

D.1 done (branch `head-dispatch`): builtin rules are in `BUILTIN_RULES` (apprules_core.jl),
registered by `@mkapprule` and `@builtin`; all 492 `apprules` methods on `Mxpr{:X}` were
converted. Two findings on the way, both about Julia's dynamic dispatch:
- A `@nospecialize` method next to another method of the same function (`apprules(x)`)
  made every call dispatch slowly: 165 ns instead of 15. Hence the separate one-method
  `apply_builtin`.
- `length(res)` on an untyped `res` in `meval_apply_all_rules` cost about 1 µs per evaluation
  on the `Throw` path (dispatch through `length`'s large method table). It was there on
  master too. Replaced by `length(nmx.args)`. Other dynamic calls to Base functions with
  large method tables (`length`, `==`, `getindex`) in the hot path may cost the same.

**D.2 done (branch `d2-head-param`): `Mxpr` has no type parameter.** Inventory before the
change: 94 redundant `do_X(mx::Mxpr{:X}, ...)` first arguments, about 277 sites that selected a
method by the head of an argument, 19 type aliases (`Orderless`, `ListT`, ...), 22
`isa(x, Mxpr{:X})` tests, and the constructors.

Design question (asked 2026-12-06). Decided 2026-12-06: option 1, the macro. Reason: the
macros exist already, so a change in how head dispatch is compiled is a change to the macro
definitions, easy to try and to revert; the macro output could later be written out by hand if
the design settles. Options considered for the head-dispatch sites:
1. A macro keeps the current syntax (recommended). Signatures still say `x::Mxpr{:Times}`;
   the macro (`@doap`, `@builtin`, and a new one for `show`, `latex_string` etc.) rewrites
   them to `x::Mxpr` plus a head-tag argument (`::Head{:Times}`), and a generated method
   computes the tags and calls it. Julia's dispatch and specificity rules stay as they are;
   the tag is built only at those calls.
2. Explicit head checks written by hand (`if is_Mxpr(b, :Times) ...`) at each site. No macro,
   but about 277 hand edits, and the order of checks must reproduce method specificity.
3. Stop after D.1: keep `Mxpr{T}`, optionally cache constructors for builtin heads (above).
Measured for option 1 (Julia 1.13, microbenchmark, struct without type parameter): building
the tag at run time, `Head{h}()`, costs 66 ns, as much as the construction cost D.2 removes
(parameterized 99 ns, plain 11 ns). Looking it up in a `Dict` of prebuilt tags costs 7 ns; a
hand-written `if` 3 ns. So the macro registers every head a method names in a tag table, and
any other head (or non-symbol head) gets one generic tag. No method names those heads, so
dispatch is unchanged.

What was done:
- `@headdispatch` (headdispatch.jl), as in option 1, for every function with several methods one
  of which names a head (about 120 functions, listed in `HEAD_DISPATCHED`). `@doap`,
  `@mkapprule`, the curry macros and the methods built from strings in math_functions.jl use it
  for the functions in the list.
- `do_X(mx::Mxpr{:X}, ...)` became `do_X(mx::Mxpr, ...)`; single-method functions take `Mxpr`.
- By hand, where a macro did not fit: `meval_arguments` tests for `List` (hot path, two
  methods); `canonexpr!` selects by head in `canonexpr_mxpr!` (it did already, with `isa`); the
  two `jslexless` methods that used the parameter as a value (same head; order of heads) are
  one method on `(Mxpr, Mxpr)`; `flatten` and `flatten_recursive` compared types to find nested
  expressions with the same head and now compare heads (comparing types would now flatten
  every nested expression); `Join` lost its same-head condition with the parameter and checks
  it in the body; `isa(x, Mxpr{:h})` became `is_Mxpr(x, :h)`.
- The aliases are not types any more; the macro understands them in signatures.

Findings (Julia 1.13):
- While the parameter still existed, a rewritten method took the abstract `Mxpr`, so code
  below it was slower. Benchmarks taken half way were misleading.
- With the head in the type, Julia compiled a call to a family of at most three methods on an
  untyped argument into a chain of `isa` tests, and code specialized for one head resolved
  its calls statically and inferred their results. Two consequences, both fixed: the macro's
  catch-all method (which passes unmatched calls to the varargs methods) pushed small
  families past three methods, so it is defined only for functions that have a varargs
  method; and helpers in `collectmplus!` returned tuples of values with non-inferred types,
  whose tuple type is looked up at run time (`jl_inst_arg_tuple_type`). They now return
  `AnyTuple2`/`AnyTuple3` and are inlined. Entries are `@inline` (10 ns per call).
- `src/precompile.jl`: 754 statements, was 1134. First evaluation of eight new expressions in a
  fresh session: 1.6 s -> 0.6 s. Load time unchanged (2.6 s).

Timings (`dev/bench_log_rel.md`, D.1 -> D.2, percent of 0.5.0): no case slower. `g(20)` 19 ->
12, `Cases` 56 -> 33, `Table(f(i), ...)` 28 -> 17, `Table(mfun(i), ...)` 30 -> 18, `Do` 96 ->
62, `Do` with `Continue` 81 -> 44, `Map(x -> x + 1, ...)` 94 -> 75, `Expand` 49 -> 45, SymPy
calls unchanged. Not in the log: sorting a sum of 300 compound terms with the same head
(`Apply(Plus, ...)`) is about 30% slower than with D.1 (two tag lookups and a dispatch over 4
arguments in each `jslexless` call).


Timings (Julia 1.13, master -> D.1): `bench_core.jl` 0-11% faster (`Map(x -> x + 1, ...)`
66.6 -> 59.3 ms, `Table(f(i), ...)` 828 -> 742 µs), `bench_flow.jl` 6-25% faster (`Do` with
`Continue` 4.60 -> 3.51 ms, `Table(fr(i), ...)` 6.96 -> 5.54 ms).
- Data structures: consider Dictionaries.jl for tables that are mostly iterated (rule tables,
  listings), and keep Base `Dict` where insertions, deletions and single lookups dominate. The
  `Main` symbol table is of the second kind: a lookup on nearly every evaluation step, and 60k
  entries after `scripts/bench_core.jl`, mostly temporaries from `Function` localization (E).

### E. Scoping and symbols

Plan (2026-12-06). `Block` exists already (branch `block-attributes`). The fixed-point cache
compares per-symbol ages, so assigning a fresh local invalidates nothing else; global symbols
for locals cost a symbol-table entry, not cache misses.

Behavior before E (Mma's answer in parentheses):
- `Function` binds a renamed global symbol to its argument instead of substituting:
  `Function(t, Hold(t))(2)` is `Hold(t!2)` (`Hold(2)`); `Map(a -> Unevaluated(f(a)), [1])`
  gives `f(a!1)`; `Function(x, x += n, HoldFirst)(aa)` changes the copy, not `aa`. Applying a
  function makes a symbol from a string, sets `Temporary`, and copies the body: about 75% of
  `Map(x -> x + 1, Range(10000))`.
- Free variables are captured: `Function(x, Function(y, x + y))(y)` gives `y$(x!5 + y)`
  (`Function(y$, y + y$)`).
- `Module` renames its locals once, when `SetDelayed` stores the rule, so all calls share them,
  and `LModule` deletes them at the end of every call: `g(n_) := Module([loc = n], If(n == 0, 0,
  (g(n - 1); loc)))` gives `g(3) == loc!9` (3). Closures fail: with
  `mkc() := Module([k = 0], Function(k += 1))`, `mkc()()` warns that `k!12` has no value.
- `Do` renames its iterator in a deep copy of the body (lexical); `Table` saves and restores its
  value (dynamic). Mma: both dynamic. With `ff := i^2`, `Do(Sow(ff), [i, 3])` sows `i^2`.

Changes:
1. `Function(params, body)(args)` substitutes the arguments for the parameters in a copy of the
   body (`substcopy`, as `With` and rule right-hand sides) and evaluates it. No symbols are
   made. Attributes (`HoldFirst`, ...) already control what the arguments are.
2. Capture avoidance in `substcopy`: when a substituted value has a free symbol that an inner
   `Function`, `Module` or `With` binds, the inner variable is renamed (`y` -> `y$n`), as Mma does.
3. `Module` renames its locals each time it is evaluated (in `do_Module`), not in
   `SetDelayed`/`Set`. At the end it deletes the locals that do not occur in the result; the
   others (closures, escaped symbols) stay, like Mma's `Temporary` symbols that are still
   referenced. They are never garbage collected (Mma counts references); `ClearTemporary` could
   remove them.
4. `Do` binds its iterator dynamically, like `Table` and `Block`.

Kept, unlike Mma: rule substitution stays hygienic (section 8). Mma substitutes rule
parameters textually, also into a `Module` local list; Symata does not replace a parameter
inside a scoping construct that binds the same name. Decided 2026-12-06.

### Order

A first, as a cleanup release. Then B, since it fixes visible wrong answers and does not depend on
the others. Done by 2026-12-06: A, B, C.1, C.2, C.4, C.3, then `With` and integer overflow,
then D.1 and D.2 (merged to master, not pushed). D.2 changed no behavior. Performance items from the benchmark log wait until after D.2 or E
(see "Deferred performance work").
E last. (C.3 was first in the earlier plan because C.4 unwraps `Return` where a user rule
fires; that place exists already and C.3 only moves the builtin around it.) No release is planned for C.3 and C.4; each is tested and merged to master
with `--no-ff`, so that it can be reverted as a unit.

### Deferred performance work

Found in the benchmark log (2026-12-06). None of these depends on the design of D or E,
so they wait; numbers measured now would shift after D.2 and E.
- Flat grouping in `match_orderless` (match.jl) builds a new `Times` for each subset and tries
  it against a pattern with another literal head, which cannot match. Skip that case. Do it
  together with the known bug "Flat, Orderless rule does not match a subset of arguments",
  which changes the same function and what `ReplaceAll(prods, a * f(x_) => x)` measures.
  DONE 2026-12-07 (branch `flat-subset`): `may_have_head` skips the grouping, in `matchseq`
  too. A rule for a Flat head applies to part of the arguments in `ReplaceAll`,
  `ReplaceRepeated` and down values (`subset_replace`), checked against Mathematica: Flat only,
  runs longest first then leftmost (Mma's order); Flat and Orderless, the lhs with a hidden
  `rest__` appended, which finds literals first. Mma's order there (largest subset first) costs
  2^n when nothing matches; the subset chosen can differ from Mma's when several match. Literal
  down values of a Flat head are tried on a part before the pattern rules, as in Mma.
- `Map(Function(x, x^2), ...)` is 10-25% slower than at A since the new matcher. Look after E,
  which changes how `Function` localizes its variables. RESOLVED by D.2 and E: 15% of 0.5.0
  (A: 76%).
- Plain loops 5-10% slower than at C.1, from C.2. Look after D.2. RESOLVED by D.2: 55-62% of
  0.5.0 (C.1: 84-88%).

### Other known problems

Found in a review on 2026-12-05.

- Integers overflowed silently (`2^100` was `0`) unless `BigIntInput(True)`, and
  `Rational{Int}` arithmetic threw `OverflowError` (`1/3 + 2^62`, `(2/3)^50`). Done (branch
  `int-overflow`), see section 7. Fixed on the way: `2^(-70)` gave `ComplexInfinity`;
  `(1/2 + I/2) * 2` gave `Complex{Rational}` `1//1 + 1//1*im`; `n2 * n1` and `n1 * n2` gave
  different types for `n1 = 1/(2+2I)`, `n2 = 2+2I`. Not covered: `Abs(-2^63)`, `mabs` of a large
  `Complex{Int}`, `mdiv` with `typemin(Int)`, and integer arithmetic outside `mplus`, `mmul`,
  `mpow`, `mminus` (builtins that call Julia's `+`, `*` directly).
  Cost (Julia 1.13, `mplus` etc. called directly, dynamic dispatch): `Int` op `Int` 17 -> 19 ns,
  `Complex{Int}` 17 -> 23 ns, `Int^n` 22 -> 30 ns, `Complex{Int}^n` 29 -> 41 ns, `Rational^n`
  85 -> 35 ns, `Rational` op `Rational` unchanged. `scripts/bench_core.jl` and `bench_flow.jl`
  unchanged within noise (about 5%).
- `With` was not implemented: `With([b = 2], b + 1)` assigned `b` globally. Done (branch
  `with`): it evaluates the values and substitutes them into the held body with the hygienic
  `substcopy` used for rule right-hand sides (section 8). `Block` is part of stage E.
- Canonical order of products with several factors differed from Mma: `x^9*y^2 + x^3*y^2`
  (Mma: `x^3 y^2 + x^9 y^2`). FIXED 2026-12-06 (branch canonical-times): `jslexless` on two
  `Times` compared only the last factors, so it was not a total order. A sum's order depended on
  how it was built (`3b^2c + 6abc` and `6abc + 3b^2c` both stayed as typed), and like terms
  could end up apart and not combine (an expansion minus the same expansion built in another
  order was not 0). Now factors are compared from the last one back, shorter product first on a
  tie, as Mma does. Follow-up (canonical-times-fix): the same rule for any pair where one side
  is `Plus` or `Times` (a non-sum, non-product is a sequence of one element), a power vs its
  base compares the exponent with 1, and reals of different types compare by value.
  test/canonical_order_test.jl checks that jslexless is a strict weak order on a set of
  expressions; extend that set when the order changes. The first fix alone broke this (product
  vs non-product tie), which showed up only with BigInt coefficients.

## File map

| File | Contents |
|---|---|
| `mxpr.jl` | `Mxpr`, `SSJSym`, symbol tables, contexts, up/downvalue storage, free-symbol bookkeeping |
| `evaluation.jl` | `symataevaluate`, `doeval`, `infseval`, `meval`, argument evaluation, Listable, Sequence |
| `apprules_core.jl` | `@mkapprule`, `@doap`, `do_GenHead`, currying |
| `attributes.jl` | attribute storage, `isHoldAll` etc. |
| `match.jl` | pattern compiler and matcher, rule ranking |
| `pattern.jl` | applying up/downvalues, `substcopy`, `Replace`, `ReplaceAll`, `ReplaceRepeated` |
| `symbols.jl` | `Set`, `SetDelayed`, `UpSet`, `Clear`, attributes builtins |
| `sortorderless.jl`, `lexcmp.jl` | canonical order, `Plus`/`Times`/`Power` evaluation |
| `arithmetic.jl` | `mmul`, `mplus`, `mpow` |
| `flatten.jl` | `Flat` |
| `module.jl`, `function.jl`, `flowcontrol.jl`, `table_dyn.jl` | scoping, control flow, iteration |
| `AST_translation.jl`, `AST_translation_tables.jl` | `Expr` -> `Mxpr` |
| `kernelstate.jl` | counters, flags, options, history |
