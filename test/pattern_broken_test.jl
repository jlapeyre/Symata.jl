# Known wrong results from the pattern matcher. It is greedy, does not
# backtrack, and ignores the attributes Flat and Orderless. See dev/core.md.
# When one of these is fixed, @test_broken reports an unexpected pass:
# move the case to symata_test/pattern_test.sj.

import Symata: symparseeval

sjtrue(s) = symparseeval(s) == true

@testset "Pattern matcher, known wrong results" begin
    # Sequence patterns
    @test_broken sjtrue("MatchQ(f(1,2,4), f(x__, 3)) == False")
    @test_broken sjtrue("MatchQ(f(1), f(x_, y___))")
    @test_broken sjtrue("ReplaceAll(f(1,2,3), f(x__,y_) => [[x],y]) == [[1,2],3]")
    # Orderless and Flat
    @test_broken sjtrue("MatchQ(a*b, b*x_)")
    @test_broken sjtrue("ReplaceAll(a+b+c, x_ + y_ => [x,y]) == [a, b+c]")
    symparseeval("ClearAll(a,b,c,f,x,y)")
end
