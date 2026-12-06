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

    # More than one statement on a line ("1; 2") throws UndefVarError `res` instead of
    # reporting the parse error, or evaluating both.
    @test_broken try symparseeval("1; 2"); true catch e; !(e isa UndefVarError) end

    # Integer arithmetic overflows silently unless BigIntInput(True). Mma promotes to bignums.
    @test_broken sjtry(==(big(2)^100), "2^100")
    @test_broken sjtry(==(big(10)^19), "10^18 * 10")

    # With is not implemented: its arguments are evaluated, so With([b = 2], b + 1) assigns b
    # globally and returns With([2], 3).
    @test_broken sjtry(==(3), "With([bkw = 2], bkw + 1)")
    @test_broken sjtry(==(:bkw), "bkw")
    symparseeval("ClearAll(bkw)")

    ## Rule order (dev/core.md, stage C.3). Not fixed by the reduced C.3.

    # Plus combines terms before user rules run, so a rule for Plus(u, u) never fires.
    symparseeval("Plus(ukb, ukb) ^:= twou")
    @test_broken sjtry(x -> x == :twou, "ukb + ukb")
    symparseeval("ClearAll(ukb)")
end
