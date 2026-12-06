# Time loops and control flow (Break, Continue, Throw, Return), to compare changes to the
# evaluation of control flow (dev/core.md, stage C.4).
#
#   env -u JULIA_CONDAPKG_BACKEND julia --startup-file=no --project=<repo> scripts/bench_flow.jl
#
# Each expression is evaluated once to compile, then timed repeatedly for about half a
# second; the minimum is reported.

using Symata
import Symata: symparseeval

setup = [
    "ClearAll(s, i, n, r, fr, fc)",
    "fr(x_) := (If(x > 0, Return(x)); -x)",
    "fc(x_) := If(x > 0, x, -x)",
]

benches = [
    "(s = 0; Do(s += i, [i, 1000]); s)",
    "(s = 0; Do((If(OddQ(i), Continue()); s += i), [i, 1000]); s)",
    "(s = 0; Do((If(i > 999, Break()); s += i), [i, 1000]); s)",
    "(s = 0; For(i = 1, i <= 1000, i += 1, s += i); s)",
    "(s = 0; For(i = 1, i <= 1000, i += 1, (If(OddQ(i), Continue()); s += i)); s)",
    "(n = 0; While(n < 1000, n += 1); n)",
    "Catch(Do(If(i == 1000, Throw(i)), [i, 1000]))",
    "Total(Table(Catch(If(OddQ(i), Throw(i), 0)), [i, 1000]))",
    "Table(fc(i), [i, 1000])",
    "Table(fr(i), [i, 1000])",
]

foreach(symparseeval, setup)

function timeit(s; total = 0.5)
    symparseeval(s)
    best = Inf
    elapsed = 0.0
    n = 0
    while n < 5 || elapsed < total
        t = @elapsed symparseeval(s)
        best = min(best, t)
        elapsed += t
        n += 1
    end
    best
end

for s in benches
    r = symparseeval(s)
    t = timeit(s)
    println(rpad(s, 78), lpad(string(round(t * 1e6; digits = 1)), 10), " µs   ", Symata.wrapout(r))
end
