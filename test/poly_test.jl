# The polynomial layer (src/poly.jl) behind Together, Cancel and Apart.

import Symata: SPoly, spvar, spconst, spgcd, spdivexact, monic, squarefree, primitive_normal,
    rational_roots, spgcdx

@testset "Polynomial layer" begin
    Q = Rational{BigInt}
    x, y, z = (spvar(Q, 3, i) for i in 1:3)
    c(v) = spconst(Q, 3, v)
    @test spgcd((x^2 - y^2) * (c(3)*x + c(2//3)*y)^2, (x + y) * (x - c(5)*z)) == x + y
    @test spgcd((x^2 - c(1))^2 * (x - c(3)), (x - c(1)) * (x + c(11)) * (x + c(1))) == x^2 - c(1)
    @test spgcd(x^2 * y, x * y^3 + x * z) == x
    # gcd(a*h, b*h) is h times gcd(a, b).
    # A small deterministic generator, so the test needs no Random.
    state = Ref(UInt64(12345))
    rnd(r) = (state[] = state[] * 6364136223846793005 + 1442695040888963407;
              first(r) + Int((state[] >> 33) % length(r)))
    rpoly(nt, d) = reduce(+, (c(rnd(-5:5)//rnd(1:3)) * x^rnd(0:d) * y^rnd(0:d) * z^rnd(0:1)
                              for _ in 1:nt))
    bad = 0
    for _ in 1:100
        a, b, h = rpoly(3, 2), rpoly(3, 2), rpoly(2, 2)
        iszero(h) && continue
        q = spdivexact(spgcd(a * h, b * h), monic(h))
        (q !== nothing && monic(q) == spgcd(a, b)) || (bad += 1)
    end
    @test bad == 0
    sf = squarefree((x - c(1))^3 * (x + y)^2 * (y - c(2)))
    @test Set(sf) == Set([(x - c(1), 3), (x + y, 2), (y - c(2), 1)])
    @test primitive_normal(c(-2//3)*x + c(4)) == (-2//3, x - c(6))
    x1 = spvar(Q, 1, 1)
    c1(v) = spconst(Q, 1, v)
    @test Set(rational_roots((x1 - c1(1//2)) * (x1 + c1(3)) * (x1^2 + c1(1)) * x1, 1)) == Set([0, 1//2, -3])
    (g, s, t) = spgcdx(x1^2 - c1(1), x1 + c1(2))
    @test g == c1(1) && s * (x1^2 - c1(1)) + t * (x1 + c1(2)) == g
    C = Complex{Rational{BigInt}}
    xc = spvar(C, 1, 1)
    cc(v) = spconst(C, 1, v)
    @test spgcd(xc^2 + cc(1), xc + cc(im)) == xc + cc(im)
end
