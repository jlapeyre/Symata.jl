# Integration tests: longer examples, not run by default.
# Run with `SYMATA_INTEGRATION=1` set for `Pkg.test()` or `test/runtests.jl`,
# or directly: julia --project=. test/integration.jl
# Each file in symata_test/integration is run like the Symata language tests.

using Symata
using Test

let t = Symata.SymataPlainTest(), dir = joinpath(Symata.SYMATA_LANG_TEST_PATH, "integration")
    @Symata.sym TimeOff()
    save = Symata.setkerneloptions(:bigint_input, false)
    try
        for f in sort(filter(endswith(".sj"), readdir(dir)))
            Symata.runtest(t, joinpath("integration", f))
            println(stdout, "Done testing integration/$f")
            Symata.symataevaluate(Meta.parse("Apply(ClearAll, UserSyms())"),
                                  Symata.EvaluateJuliaSyntaxSimple())
        end
    finally
        Symata.setkerneloptions(:bigint_input, save)
    end
    @testset "Symata integration tests" begin
        @test t.total > 0
        @test t.pass == t.total
    end
end
