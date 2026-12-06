# Time Symata expressions that reuse stored values, which the fixed-point cache (dev/core.md,
# section 5) makes cheap. Use like scripts/bench_core.jl:
#
#   env -u JULIA_CONDAPKG_BACKEND julia --startup-file=no --project=<repo> scripts/bench_cache.jl

using Symata
import Symata: symparseeval
setup = [
    "ClearAll(lst, p, q, big, a, x, y, n)",
    "lst = Table(f(i), [i, 1000])",
    "p = Expand((x + y + 1)^15)",
    "big = Table(a*x^i + Sin(i*x), [i, 500])",
    "q = p",
]
benches = [
    "lst",                       # re-evaluate a stored 1000-element list
    "Length(lst)",
    "Part(lst, 500)",
    "p",                         # stored 136-term polynomial
    "Do(Length(p), [100])",
    "big",
    "Map(Head, big)",
    "Table(Part(lst, i), [i, 1, 100])",
    "(a = 1; Part(big, 3))",       # a symbol in big changes on every call
]
foreach(symparseeval, setup)
function timeit(s; total = 0.5)
    symparseeval(s); best = Inf; elapsed = 0.0; n = 0
    while n < 5 || elapsed < total
        t = @elapsed symparseeval(s); best = min(best, t); elapsed += t; n += 1
    end
    best
end
for s in benches
    println(rpad(s, 50), lpad(string(round(timeit(s) * 1e6; digits = 1)), 12), " µs")
end
