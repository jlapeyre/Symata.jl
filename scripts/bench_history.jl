# Time a fixed list of Symata operations, to record performance across commits.
# Used by scripts/bench_history.sh, which runs it on several commits and writes
# dev/bench_log.md. Can also be run alone:
#
#   env -u JULIA_CONDAPKG_BACKEND julia --startup-file=no --project=<repo> scripts/bench_history.jl [out.tsv]
#
# Do not change a case once it has results in dev/bench_log.md: add a new one instead, so
# that columns stay comparable. Each case is evaluated once to compile, then timed for about
# 0.3 s; the minimum is reported. Each case has a check (a Symata expression in `benchres`,
# the result): a commit that gives a wrong answer or an error is marked, not just timed.
# Use only syntax that old commits parse (one statement per line, no `With`).

using Symata
import Symata: symparseeval

setup = [
    "ClearAll(g, h, f, a, b, c, d, e, k, x, y, z, s, i, n, rules, lst, prods, fr, fc, mfun, benchres)",
    "g(0) = 1",
    "g(n_) := n * g(n - 1)",
    "Do(h(k) = k, [k, 0, 19])",
    "h(n_) := h(n - 1) + 1",
    "lst = Table(f(i), [i, 1000])",
    "prods = Table(a * b * c * f(i), [i, 200])",
    "rules = [Log(x_ * y_) => Log(x) + Log(y), Log(x_^k_) => k * Log(x)]",
    "fr(x_) := (If(x > 0, Return(x)); -x)",
    "fc(x_) := If(x > 0, x, -x)",
    "mfun(x_) := Module([y = x], y + 1)",
]

# (group, expression, check)
cases = [
    ("eval", "1", "benchres == 1"),
    ("eval", "x + y + z", "benchres == x + y + z"),
    ("rules", "g(20)", "benchres == 2432902008176640000"),
    ("rules", "h(25)", "benchres == 25"),
    ("rules", "ReplaceAll(lst, f(x_Integer) => x^2)", "benchres[1000] == 1000000"),
    # Mma gives 3 * b * c for element 3 (rule matching a subset of a Flat, Orderless head);
    # Symata does not (test/known_bugs_test.jl). Check only that it runs.
    ("rules", "ReplaceAll(prods, a * f(x_) => x)", "Length(benchres) == 200"),
    ("rules", "ReplaceRepeated(Log(Sqrt(a*(b*c^d)^e)), rules)", "benchres == (1/2)*(Log(a) + e*(Log(b) + d*Log(c)))"),
    ("rules", "Cases(Range(1000), _`EvenQ`)", "Length(benchres) == 500"),
    ("rules", "Count(lst, f(_Integer))", "benchres == 1000"),
    ("rules", "MatchQ(Range(200), [x__, 200])", "benchres == True"),
    ("functions", "Map(x -> x + 1, Range(10000))", "benchres[10000] == 10001"),
    ("functions", "Map(Function(x, x^2), Range(1000))", "benchres[1000] == 1000000"),
    ("functions", "Table(mfun(i), [i, 1000])", "benchres[1000] == 1001"),
    ("functions", "Table(fc(i), [i, 1000])", "benchres[1000] == 1000"),
    ("functions", "Table(fr(i), [i, 1000])", "benchres[1000] == 1000"),
    ("lists", "Table(f(i), [i, 1000])", "benchres[1000] == f(1000)"),
    ("lists", "Table(a * i + b, [i, 1000])", "benchres[1000] == 1000 * a + b"),
    ("lists", "Total(Range(10000))", "benchres == 50005000"),
    ("arithmetic", "Table(i^2 + 2*i + 1, [i, 1000])", "benchres[1000] == 1002001"),
    ("arithmetic", "Table(i/2 + 1/3, [i, 1000])", "benchres[1000] == 1501/3"),
    ("arithmetic", "Table((1 + I)^i, [i, 30])", "benchres[30] == -32768 * I"),
    ("arithmetic", "Table(2^i, [i, 100])", "benchres[100] == 1267650600228229401496703205376"),
    ("algebra", "Expand((a + b + c)^10)", "Length(benchres) == 66"),
    ("algebra", "Collect((1 + a + x)^6, x)", "Length(benchres) == 13"),
    ("algebra", "D(Sin(x^2)*Cos(x)/(1 + x^2), x)", "Head(benchres) == Plus"),
    ("algebra", "D(x^10*Log(x), [x, 3])", "Head(benchres) == Plus"),
    ("algebra", "Together(Sum(1/(x + i), [i, 1, 6]))", "Head(benchres) == Times"),
    ("algebra", "Cancel((x^6 - y^6)/(x^4 - y^4))", "Head(benchres) == Times"),
    ("algebra", "Apart(1/(x^6 - 1))", "Head(benchres) == Plus && Length(benchres) == 4"),
    ("loops", "(s = 0; Do(s += i, [i, 1000]); s)", "benchres == 500500"),
    ("loops", "(s = 0; For(i = 1, i <= 1000, i += 1, s += i); s)", "benchres == 500500"),
    ("loops", "(n = 0; While(n < 1000, n += 1); n)", "benchres == 1000"),
    ("loops", "(s = 0; Do((If(OddQ(i), Continue()); s += i), [i, 1000]); s)", "benchres == 250500"),
    ("loops", "(s = 0; Do((If(i > 999, Break()); s += i), [i, 1000]); s)", "benchres == 499500"),
    ("loops", "Catch(Do(If(i == 1000, Throw(i)), [i, 1000]))", "benchres == 1000"),
    ("loops", "Total(Table(Catch(If(OddQ(i), Throw(i), 0)), [i, 1000]))", "benchres == 250000"),
    ("sympy", "Factor(x^20 - 1)", "Head(benchres) == Times"),
    ("sympy", "Integrate(x^2 * Sin(x), x)", "Head(benchres) == Plus"),
    ("sympy", "Simplify(Sin(x)^2 + Cos(x)^2)", "benchres == 1"),
    ("output", "ToString(Expand((a + b)^20))", "StringLength(benchres) > 100"),
]

redirect_stderr(devnull) do
    foreach(symparseeval, setup)
end

function timeit(s; total = 0.3)
    best = Inf
    elapsed = 0.0
    n = 0
    while n < 3 || elapsed < total
        t = @elapsed symparseeval(s)
        best = min(best, t)
        elapsed += t
        n += 1
    end
    best
end

# "ok", "wrong" or "error". The check runs before timing, so a commit that leaves an error
# state behind does not affect the timing of the next case more than once.
function check(expr, chk)
    try
        redirect_stderr(devnull) do
            symparseeval("benchres = " * expr)
            symparseeval(chk) === true ? "ok" : "wrong"
        end
    catch
        "error"
    end
end

out = length(ARGS) > 0 ? open(ARGS[1], "w") : stdout
for (group, expr, chk) in cases
    status = check(expr, chk)
    t = if status == "error"
        NaN
    else
        try
            redirect_stderr(devnull) do
                symparseeval(expr)          # compile
                timeit(expr)
            end
        catch
            status = "error"
            NaN
        end
    end
    println(out, group, '\t', expr, '\t', isnan(t) ? "" : string(round(t * 1e6; digits = 1)), '\t', status)
    flush(out)
end
out === stdout || close(out)
