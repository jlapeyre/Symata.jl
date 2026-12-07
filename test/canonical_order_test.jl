# The canonical order (jslexless) must be a strict weak order, or sorting can leave like terms
# apart so that they are not combined. A product and a non-product with the same last factor
# once compared equal while two such products did not (x^2 ~ 2x^2, x^2 ~ 3x^2, 2x^2 < 3x^2).

import Symata: symparseeval, jslexless

@testset "Canonical order is a strict weak order" begin
    exprs = Any[symparseeval(s) for s in (
        "x", "y", "x^2", "2*x^2", "3*x^2", "a*x^2", "-x^2", "x^3", "2*x^3", "f(x)", "a*f(x)",
        "a*b*c", "b^2*c", "6*a*b*c", "x^3*y^2", "x^9*y^2", "1 + x", "(1 + a)*y", "x*y", "a*y",
        "x^(-1)", "2*x^(-1)", "Sin(x)", "a*Sin(x)", "(1 + x)^2", "(a + b)^(-1)", "a*(1 + x)^2",
        "f(x)^2", "2*f(x)", "x^(1/2)", "x^(1/2)*y", "a + b", "a*b", "E^x", "2*E^x", "(1/2)*x",
        "a + b*c", "1 + x + x^2", "y^2", "x*y^2", "f(a + b)", "f(a*b)", "g(x)", "Cos(x)^2*Sin(x)")]
    push!(exprs, symparseeval("BI(-6)*x^2"), symparseeval("BI(5)*x^2"), 1, big(1), 1.0, 1//2, 2, big(2))
    lt(a, b) = jslexless(a, b)
    eqv(a, b) = !lt(a, b) && !lt(b, a)
    bad = []
    for a in exprs
        lt(a, a) && push!(bad, ("irreflexive", a))
        for b in exprs
            lt(a, b) && lt(b, a) && push!(bad, ("asymmetric", a, b))
            for c in exprs
                lt(a, b) && lt(b, c) && !lt(a, c) && push!(bad, ("transitive", a, b, c))
                eqv(a, b) && eqv(b, c) && !eqv(a, c) && push!(bad, ("incomparability", a, b, c))
            end
        end
    end
    isempty(bad) || foreach(v -> println("  ", v[1], ": ", join(string.(Symata.wrapout.(v[2:end])), ", ")), first(bad, 10))
    @test isempty(bad)
end
