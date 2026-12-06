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

    ## Rule order (dev/core.md, stage C.3)

    # Builtin rules run before user rules, so a user rule on a builtin never fires.
    symparseeval("Unprotect(Length)"); symparseeval("Length(zkb) := 99")
    @test_broken sjtry(==(99), "Length(zkb)")
    symparseeval("Clear(Length)"); symparseeval("Protect(Length)")

    # Only the first free symbol (in sorted order) that has upvalues is tried.
    symparseeval("pkb(akb) ^:= 1"); symparseeval("qkb(zkb, x_) ^:= 2")
    @test sjtry(==(2), "qkb(zkb, bkb)")
    @test_broken sjtry(==(2), "qkb(zkb, akb)")

    # UpSet stores a rule for a pattern argument x_ in the upvalues of Pattern.
    @test_broken isempty(Symata.getssym(:Pattern).upvalues)
    symparseeval("ClearAll(pkb, qkb, akb, bkb, zkb)")

    # Plus combines terms before user rules run, so a rule for Plus(u, u) never fires.
    symparseeval("Plus(ukb, ukb) ^:= twou")
    @test_broken sjtry(x -> x == :twou, "ukb + ukb")
    symparseeval("ClearAll(ukb)")

    ## Control flow (dev/core.md, stage C.4). Break and Throw set global flags; reset them after
    ## each case so a leaked flag does not break later tests.

    function sjflow(f, s)
        r = Base.CoreLogging.with_logger(() -> sjtry(f, s), Base.CoreLogging.NullLogger())
        Symata.clear_throw(); Symata.clear_break()
        return r
    end

    # A Throw not directly in the body of Catch is not caught (and leaves the flag set).
    @test_broken sjflow(==(2), "Catch(Map(x -> If(x == 2, Throw(x), x), [1,2,3]))")
    @test_broken sjflow(==(2), "Catch(Table(If(i == 2, Throw(i), i), [i, 5]))")
    @test_broken sjflow(==(3), "Catch(Plus(Throw(3), 4))")
    @test_broken sjflow(==(2), "Catch(Sum(If(i == 2, Throw(i), i), [i, 1, 5]))")

    # Break in a function called from Table returns Null and leaves the break flag set.
    symparseeval("gkb(x_) := (If(x > 1, Break()); x)")
    @test_broken (symparseeval("Table(gkb(i), [i, 3])"); r = !Symata.is_break();
                  Symata.clear_break(); r)
    symparseeval("ClearAll(gkb)")

    # Return from a user function returns Return(x), not x.
    symparseeval("hkb(x_) := (Return(x + 1); 0)")
    @test_broken sjtry(==(2), "hkb(1)")
    symparseeval("ClearAll(hkb)")
end
