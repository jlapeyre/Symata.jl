# A typical Symata session, traced by gen_precompile.jl. It includes printing as in the REPL
# and in Jupyter. Add expressions here to make their first evaluation faster.

using Symata

const PRECOMPILE_SESSION = [
    # Arithmetic and numbers
    "1 + 1", "2/3 + 1/4", "2^100", "1.5 * 2", "(1 + I)^2", "N(Pi, 30)", "N(Sqrt(2))", "BF(1)/3",
    "Sin(Pi/2)", "Exp(1.0)", "Log(10)", "Abs(-3)", "Mod(7, 3)", "Factorial(20)", "Binomial(10, 3)",
    # Symbolic expressions and rules
    "a + b + a", "a * b * a", "(a + b)^2", "ReplaceAll(f(x), f(x_) => x^2)",
    "a = 3", "a + 1", "Clear(a)", "f(x_) := x^2", "f(3)", "g(x_, y_) := x + y", "g(1, 2)",
    "h(0) = 1", "h(n_Integer) := n * h(n - 1)", "h(5)", "ReplaceAll(f(1, 2, 3), f(x__, y_) => [[x], y])",
    "ReplaceAll(a * b * c, b * x_ => x)", "MatchQ([1, 2], [__Integer])", "Cases(Range(5), _`EvenQ`)",
    "Head(a + b)", "FullForm(a + b)", "Length([1, 2, 3])", "Part([1, 2, 3], 2)", "Apply(Plus, [1, 2, 3])",
    # Lists and functional programming
    "Range(10)", "Table(i^2, [i, 10])", "Map(Sin, [a, b])", "Select([1, 2, 3, 4], EvenQ)",
    "Sort([3, 1, 2])", "Reverse([1, 2, 3])", "Join([1, 2], [3])", "Flatten([[1, 2], [3]])",
    "Total([1, 2, 3])", "Count([1, 2, 1], 1)", "Fold(Plus, 0, [1, 2, 3])", "Do(i, [i, 3])",
    "If(1 > 0, a, b)", "Module([y], (y = 1; y + 1))", "Function(x, x + 1)(2)",
    # Comparisons and predicates
    "1 < 2", "a == a", "SameQ(a, a)", "IntegerQ(3)", "NumberQ(1.5)", "FreeQ(a + b, c)",
    # Calls to SymPy
    "Expand((a + b)^2)", "Factor(x^2 - 1)", "Simplify(Sin(x)^2 + Cos(x)^2)", "Together(1/x + 1/y)",
    "Apart(1/(x^2 - 1))", "Integrate(x^2, x)", "Integrate(Exp(-x^2), [x, -Infinity, Infinity])",
    "D(Sin(x)^2, x)", "D(x^3, [x, 2])", "Solve(x^2 - 4, x)", "Solve([x + y - 1, x - y - 3], [x, y])",
    "Series(Exp(x), [x, 0, 4])", "Limit(Sin(x)/x, x => 0)", "Sum(1/n^2, [n, 1, Infinity])",
    "Roots(x^3 - x)", "Gamma(1/2)", "Zeta(3.0)",
    "ClearAll(f, g, a, b, i, x, y, n)",
]

for s in PRECOMPILE_SESSION
    res = symparseeval(s)
    wres = Symata.wrapout(res)
    sprint(show, wres)
    sprint(show, MIME"text/plain"(), wres)
    ld = Symata.latex_display(wres)  # as in Jupyter
    isa(ld, Symata.MyLaTeXString) && sprint(show, MIME"text/latex"(), ld)
end

# Input as typed in the Symata REPL mode
const PRECOMPILE_REPL_SESSION = ["ReplaceAll(x^2, x => 3)", "a = 2", "a + 1", "Expand((x + y)^3)", "Integrate(Sin(x), x)",
                                 "[1, 2, 3]", "ClearAll(a, x, y)"]

let io = IOContext(IOBuffer(), :color => true)
    for line in PRECOMPILE_REPL_SESSION
        res = Core.eval(Main, Symata.Symata_parse_REPL_line(line))
        show(io, MIME"text/plain"(), res)
    end
end
