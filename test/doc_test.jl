# Docstrings of builtins that are not in Mathematica. Those have no documentation elsewhere.
@testset "Symata-specific docs" begin
    specific = [:ACosh, :ASinh, :ATanh, :Abs2, :Age, :ArcCosD, :ArcSinD, :ArcTan2, :ArcTanD,
        :BesselIx, :BesselJ0, :BesselJ1, :BesselJx, :BesselKx, :BesselSimp, :BesselY0, :BesselY1,
        :BesselYx, :CoefficientSympy, :CombSimp, :ContextSymbols, :CosD, :Cosc, :CosineTransform,
        :CotD, :CscD, :Cse, :Dawson, :Digamma, :Div, :DivRem, :DivisorCount, :Ei, :Erfcx, :Exp10,
        :Exp2, :ExpPolar, :ExpTrigSimp, :ExpandCos, :ExpandCosRule, :ExpandLog, :ExpandSin,
        :ExpandSinCos, :ExpandSinRule, :ExpandTrig, :Expm1, :Fibbonaci, :HankelH1x, :HankelH2x,
        :HyperExpand, :HyperSimp, :Hypot, :ISqrt, :InverseCosineTransform, :InverseDigamma,
        :InverseSineTransform, :IsPow2, :JuliaExpression, :JupyterForm, :LeviCivita, :Log1p,
        :LogBeta, :LogCombine, :LogFactorial, :MathematicaFullFormString, :NDigits, :NSimplify,
        :NextPow2, :PolarLift, :PowDenest, :PowSimp, :PrevPow2, Symbol("Reverse!"), :SecD,
        :SeparateVars, :SignBit, :SinD, :SineTransform, :Singularities, :SqrtDenest,
        :SwinnertonDyer, :TanD, :ToJuliaExpression, :Trigamma, :UnicodeForm, :Warn]
    for s in specific
        @test haskey(Symata.SJDOCS, s)
    end
    # every doc key names a builtin or a documented topic
    topics = Set([:Derivative, :J, :Regex, :TakeDrop, :Unicode_Input, :UpTo, :ans, :bf, :bi, :macros])
    builtins = Set(Symata.get_builtins())
    for k in keys(Symata.SJDOCS)
        @test k in builtins || k in topics
    end
end

@testset "Julia-level math functions" begin
    @test Symata.Sin([0.5, 1.0]) == sin.([0.5, 1.0])
    @test Symata.Sin(0.5) == sin(0.5)
end
