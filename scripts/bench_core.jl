# Time a fixed list of Symata expressions, to compare changes to the core.
#
#   env -u JULIA_CONDAPKG_BACKEND julia --startup-file=no --project=<repo> scripts/bench_core.jl
#
# Each expression is evaluated once to compile, then timed repeatedly for about half a
# second; the minimum is reported.

using Symata
import Symata: symparseeval

setup = [
    "ClearAll(g, h, f, a, b, c, x, y, rules, lst, prods)",
    "g(0) = 1",
    "g(n_) := n * g(n - 1)",
    "Do(h(k) = k, [k, 0, 19])",
    "h(n_) := h(n - 1) + 1",
    "lst = Table(f(i), [i, 1000])",
    "prods = Table(a * b * c * f(i), [i, 200])",
    "rules = [Log(x_ * y_) => Log(x) + Log(y), Log(x_^k_) => k * Log(x)]",
]

benches = [
    "g(50)",
    "h(25)",
    "ReplaceAll(lst, f(x_Integer) => x^2)",
    "ReplaceAll(prods, a * f(x_) => x)",
    "ReplaceRepeated(Log(Sqrt(a*(b*c^d)^e)), rules)",
    "Cases(Range(1000), _`EvenQ`)",
    "Count(lst, f(_Integer))",
    "MatchQ(Range(200), [x__, 200])",
    "Map(x -> x + 1, Range(10000))",
    "x + y + z",
    "Table(f(i), [i, 1000])",
    "Table(a * i + b, [i, 1000])",
    "Expand((a + b + c)^10)",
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
    t = timeit(s)
    println(rpad(s, 50), lpad(string(round(t * 1e6; digits = 1)), 12), " µs")
end
