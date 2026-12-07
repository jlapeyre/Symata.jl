using Symata
using Test

## FIXME: needed ?
import Test: @test

@Symata.sym TimeOff()   # don't print hundreds of diagnostic lines

# For debugging
# @Symata.ex VersionInfo()

# Run tests for Julia-side interface
include("juliainterface_test.jl")
include("mxpr_test.jl")
include("known_bugs_test.jl")
include("flow_test.jl")
include("headdispatch_test.jl")
include("canonical_order_test.jl")
include("poly_test.jl")
include("doc_test.jl")

# Run Symata language tests
function runtests()
    eval(Meta.parse("@sym Tests()"))
end
@test (runtests() ; true)

# The Symata-language tests record their results rather than throwing.
# Fail here if any of them failed.
@testset "Symata language tests" begin
    t = Symata.symatatest
    @test t.total > 0
    @test t.pass == t.total
end

# Integration tests (longer examples) run only on request.
if get(ENV, "SYMATA_INTEGRATION", "") == "1"
    include("integration.jl")
end
