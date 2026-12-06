using Symata
using Test

# Methods defined with @headdispatch dispatch on the heads of their arguments. The test
# functions are defined at run time, so they are added to HEAD_DISPATCHED first.
@testset "headdispatch" begin
    S = Symata
    for f in ("hdtest", "hdtestkw")
        push!(S.HEAD_DISPATCHED, f)
    end
    @eval S begin
        @headdispatch hdtest(x::Mxpr{:Times}, n::Integer) = 1
        @headdispatch hdtest(x::Mxpr{:Times}, n) = 2
        @headdispatch hdtest(x::Orderless, n) = 3       # Plus or Times; Times taken above
        @headdispatch hdtest(x::Mxpr, n) = 4
        @headdispatch hdtest(x, n) = 5
        @headdispatch hdtest(x::Union{Mxpr{:List}, Number}) = 6
        @headdispatch hdtest(x::Mxpr{:Power}, y::Mxpr{:Power}, z) = 7
        @headdispatch hdtest(x, rest...) = 8
        @headdispatch hdtestkw(x::Mxpr{:List}; a = 0) = a
        @headdispatch hdtestkw(x; a = 0) = -a
    end
    times = mxpr(:Times, :a, :b)
    plus = mxpr(:Plus, :a, :b)
    list = mxpr(:List, 1)
    pow = mxpr(:Power, :a, 2)
    f = mxpr(:f, 1)
    @test S.hdtest(times, 1) == 1
    @test S.hdtest(times, 1.0) == 2
    @test S.hdtest(plus, 1) == 3
    @test S.hdtest(f, 1) == 4
    @test S.hdtest(mxpr(f, 1), 1) == 4      # non-symbol head
    @test S.hdtest(1, 1) == 5
    @test S.hdtest(list) == 6
    @test S.hdtest(2) == 6
    @test S.hdtest(f) == 8                  # no 1-arg method accepts it: varargs method
    @test S.hdtest(:a) == 8
    @test S.hdtest(pow, pow, 1) == 7
    @test S.hdtest(pow, f, 1) == 8
    @test S.hdtest(1, 2, 3, 4) == 8
    @test S.hdtestkw(list; a = 2) == 2
    @test S.hdtestkw(f; a = 2) == -2
    @test S.hdtestkw(list) == 0
    @test_throws Exception @eval S @headdispatch hdtest_not_listed(x::Mxpr{:List}) = 1
    @test isempty(filter(m -> m.name in (:hdtest, :hdtestkw), S.check_headdispatch()))
    for f in ("hdtest", "hdtestkw")
        delete!(S.HEAD_DISPATCHED, f)
    end
    # The functions in Symata itself
    @test isempty(S.check_headdispatch())
end
