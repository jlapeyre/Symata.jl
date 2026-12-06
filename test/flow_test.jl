# Control flow at the top level: an uncaught Throw, Break or Continue is reported and the input
# evaluates to Hold(...). Nothing is left set for the next input. Also, an error does not leave
# the meval depth count raised.

import Symata: symparseeval, get_meval_count

quiet(f) = Base.CoreLogging.with_logger(f, Base.CoreLogging.NullLogger())
sjstr(s) = string(Symata.wrapout(quiet(() -> symparseeval(s))))

@testset "Uncaught control flow" begin
    @test sjstr("Throw(1)") == "Hold(Throw(1))"
    @test sjstr("(a; Throw(c); d)") == "Hold(Throw(c))"
    @test sjstr("Catch(Throw(x, u))") == "Hold(Throw(x,u))"
    @test sjstr("Break()") == "Hold(Break())"
    @test sjstr("Continue()") == "Hold(Continue())"
    symparseeval("gft(x_) := (If(x > 1, Break()); x)")
    @test sjstr("Table(gft(i), [i, 3])") == "Hold(Break())"
    @test sjstr("i") == "i"
    @test symparseeval("1 + 1") == 2      # nothing left over from the uncaught ones
    symparseeval("ClearAll(gft)")
    @test get_meval_count() == 0
end

@testset "Depth count after errors" begin
    symparseeval("lstft = Range(5)")
    for _ in 1:3
        try quiet(() -> symparseeval("Sum(lstft[i], [i, 1, 3])")) catch end
    end
    @test get_meval_count() == 0
    symparseeval("ClearAll(lstft)")
end
