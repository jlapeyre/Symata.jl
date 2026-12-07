# Known bugs, kept here so that they are not forgotten. When one is fixed, @test_broken reports
# an unexpected pass: move the case to an ordinary test.

import Symata: symparseeval, get_attribute

# Return `false` instead of throwing, so that a bug that throws is recorded as broken.
sjtry(f, s) = try f(symparseeval(s)) catch; false end

@testset "Known bugs" begin
    # Pop! is not HoldFirst (Push! is), so it mutates the value of its argument. That is the
    # stored expression only because a fixed-point cache hit returns the stored object.
    @test_broken get_attribute(:Pop!, :HoldFirst)

    # Sum evaluates its body before substituting the iterator, and Part with a symbolic index
    # throws a Julia MethodError.
    symparseeval("lst = Range(5)")
    @test_broken sjtry(==(6), "Sum(Part(lst, i), [i, 1, 3])")
    symparseeval("ClearAll(lst)")

    # Ceiling of a float returns a float; Mma returns an integer.
    @test_broken sjtry(x -> x isa Integer, "Ceiling(2.5)")

    # 1^x does not evaluate to 1 (Mma: 1^x is 1).
    symparseeval("ClearAll(xkb)")
    @test_broken sjtry(==(1), "1^xkb")

    ## Rule order (dev/core.md, stage C.3). Not fixed by the reduced C.3.

    # Plus combines terms before user rules run, so a rule for Plus(u, u) never fires.
    symparseeval("Plus(ukb, ukb) ^:= twou")
    @test_broken sjtry(x -> x == :twou, "ukb + ukb")
    symparseeval("ClearAll(ukb)")

    # Lists are shared, not copied, on assignment: after c = b, c[1] = 99 also changes b.
    # The same through a Module local initialized from an argument (Shifrin pp. 382-388).
    # Mma copies on write. A fix needs copy-on-write in Set or in part assignment.
    symparseeval("bkb = [1, 2, 3]; ckb = bkb; ckb[1] = 99")
    @test_broken sjtry(==(1), "bkb[1]")
    symparseeval("ClearAll(bkb, ckb)")
end
