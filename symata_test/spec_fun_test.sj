# We wanted to use === to make sure we don't have a  float.
# But, if we have a BigInt returned, this does not work. We have
# to add some facilities for conversion.
# LambertW has been removed. So comment out the ProductLog tests
T ProductLog(0) == 0
T ProductLog(E) == 1
T ProductLog(-1/E) == -1
T ProductLog(-1/E, -1) == -1
T Abs(ProductLog(-.2, -1) + 2.5426413577735265) < 10^(-8)
T Abs(ProductLog(-.2) + 0.25917110181907377) < 10^(-8)

# TODO: This basically works, but we cant get the test to work
#T ProductLog(0,-1) ===  DirectedInfinity(-1)

# Numerical special functions computed by SpecialFunctions.jl
ClearAll(approxeq)
approxeq(x_, y_) := Abs(x-y) < 1.0*10^(-8)
T approxeq(Zeta(3.0), 1.2020569031595951)
T approxeq(InverseErf(0.5), 0.4769362762044699)
T approxeq(Erf(0.5), 0.5204998778130465)
T approxeq(Erfc(0.5), 0.4795001221869535)
T approxeq(BesselJ(1, 2.0), 0.5767248077568733)
T approxeq(BesselJ0(1.0), 0.7651976865579666)
T approxeq(AiryAi(1.0), 0.13529241631288147)
T approxeq(LogGamma(10.0), Log(362880.0))
T approxeq(LogFactorial(5.0), Log(120.0))
T approxeq(Beta(2.0,3.0), 1/12)
T approxeq(LogBeta(2.0,3.0), Log(1/12))
T approxeq(ArcTan2(1.0, 1.0), N(Pi/4))
T approxeq(PolyGamma(1, 2.0), N(Pi^2/6 - 1))
T approxeq(Digamma(2.0), 0.4227843350984672)
T approxeq(InverseErfc(0.5), 0.4769362762044699)
T NextPow2(5) == 8
T PrevPow2(5) == 4
T Head(Zeta(BF(3))) == BigFloat
ClearAll(approxeq)
