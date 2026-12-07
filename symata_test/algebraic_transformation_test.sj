### Cancel

T Cancel( (2*x^2-2)/(x^2-2*x+1)) == (-1 + x) ^ (-1) * (2 + 2 * x)

#### Collect

T  Args(Collect(a*x^2 + b*x^2 + a*x - b*x + c, x)) == [c,(a + -b) * x,(a + b) * (x ^ 2)]
T  Args(Collect(x^2 + y*x^2 + x*y + y + a*y, [x, y])) == [(1 + a) * y,x * y,(x ^ 2) * (1 + y)]
T  Collect(a*Sin(2*x) + b*Sin(2*x), Sin(2*x)) == (a + b) * Sin(2 * x)
T  Collect(a*x*Log(x) + b*(x*Log(x)), x*Log(x)) == (a + b) * x * Log(x)
T  Collect(a*x^c + b*x^c, x) == (a + b)*(x^c)
T  Collect(a*x^c + b*x^c, x^c) == (a + b)*(x^c)

T Collect(a*x + b*y + c*x, x) == (a + c) * x + b * y
T Collect(a*x^(2*c) + b*x^(2*c), x^c) == (a + b)*(x^(2*c))
T Collect(a*Exp(2*x) + b*Exp(2*x), Exp(x)) == (a + b)*(E^(2*x))

      q = x*y + x*y^2 + x^2*y + x
T  Collect(q,x) == (x^2)*y + x*(1 + y + y^2)
T  Collect(q,y) == x + (x + x^2)*y + x*(y^2)
      ClearAll(q,x,y)

T Collect((1+a+x)^4, x) == Collect(Expand((1+a+x)^4), x)
T Collect(Expand((1+a+x)^4), x) == 1 + 4*a + 6*(a^2) + 4*(a^3) + a^4 + (4 + 12*a + 12*(a^2) + 4*(a^3))*x + (6 + 12*a + 6*(a^2))*(x^2) + (4 + 4*a)*(x^3) + x^4

T Collect((x+1)^2 + (a+b)^2*x, x) == 1 + (2 + (a + b)^2)*x + x^2
T Collect(a*x + b*x + c, x, f) == f(c) + f(a + b)*x
T Collect([a*x + b*x, c*y + d*y], [x, y]) == [(a + b)*x, (c + d)*y]
T Collect(a/x + b/x, x) == (a + b)/x
T Collect(3, x) == 3
 ClearAll(f)

# This differs from sympy. We cannot quite do Derivative(1)f yet
T Collect( a*D(f(x),x) + b*D(f(x),x), D(f(x),x))  == (D(f(x),x))*(a + b)

#### Common subexpression

T Cse(Sqrt(Sin(x)+5)*Sqrt(Sin(x)+4)) == [[((4 + x0)^(1/2))*((5 + x0)^(1/2))],[x0 => Sin(x)]]
T Cse(Sqrt(Sin(x+1) + 5 + Cos(y))*Sqrt(Sin(x+1) + 4 + Cos(y)))  == [[((4 + x0)^(1/2))*((5 + x0)^(1/2))],[x0 => (Cos(y) + Sin(1 + x))]]
res = Cse((x-y)*(z-y) + Sqrt((x-y)*(z-y)))
T (res == [[x1 + x1^(1/2)],[x1 => ((x + x0)*(x0 + z)),x0 => (-y)]]) || (res == [[x0 + x0^(1/2)],[x0 => ((x - y)*(-y + z))]]) # For different versions of sympy
ClearAll(res)

foldcse1(ex_) := Fold(ReplaceAll, Splat(Cse(ex)))[1]

testcse(ex_) := ( Simplify(ex - foldcse1(ex)) == 0 )

foldcse(ex_) := Module([cse],
                 (cse = Cse(ex),
                  Fold(ReplaceAll, cse[1], cse[2])[1]))

testcse1(ex_) := Simplify(foldcse(ex) - ex) == 0

T testcse( Sqrt(Sin(x)+5)*Sqrt(Sin(x)+4) )
T testcse( Sqrt(Sin(x+1) + 5 + Cos(y))*Sqrt(Sin(x+1) + 4 + Cos(y)) )
T testcse( (x-y)*(z-y) + Sqrt((x-y)*(z-y)) )

T testcse1( Sqrt(Sin(x)+5)*Sqrt(Sin(x)+4) )
T testcse1( Sqrt(Sin(x+1) + 5 + Cos(y))*Sqrt(Sin(x+1) + 4 + Cos(y)) )
T testcse1( (x-y)*(z-y) + Sqrt((x-y)*(z-y)) )

ClearAll(testcse,testcse1, foldcse, foldcse1)

#### Factor, Expand

T  Factor(Expand( (a+b)^2 )) == (a+b)^2
T  Expand( (a + f(x)) ^2 ) == a ^ 2 + 2 * a * f(x) + f(x) ^ 2
T  Expand(  (x+y+z)^2 ) == x^2 + 2*x*y + y^2 + 2*x*z + 2*y*z + z^2
T  Expand( Exp(x+y) ) == E^(x+y)
T  Expand( Exp(x+y), deep => True ) == (E^x)*(E^y)
T  Expand((a+b+c)^3) == a^3 + 3*a^2*b + 3a*b^2 + b^3 + 3*a^2*c + 6a*b*c + 3*b^2*c + 3a*c^2 + 3b*c^2 + c^3
T  Expand((x+x^2+x^3)^2) == x^2 + 2*x^3 + 3*x^4 + 2*x^5 + x^6
T  Expand((a+b)^2/(c+d)) == a^2/(c+d) + 2*a*b/(c+d) + b^2/(c+d)
T  Expand(1/(a+b)^2) == 1/(a+b)^2
T  Expand(f((a+b)^2)) == f((a+b)^2)
T  Expand(Sin((a+b)^2)*(c+d)) == c*Sin((a+b)^2) + d*Sin((a+b)^2)
T  Expand((a+b)^(5/2)) == (a+b)^(5/2)
T  Expand((a*(b+c))^2) == a^2*b^2 + 2*a^2*b*c + a^2*c^2
T  Expand((1+(1+y)^2)*(1+x)) == 2 + 2x + 2y + 2x*y + y^2 + x*y^2
T  Expand((x+I)^2) == -1 + 2*I*x + x^2
T  Expand((1.5+x)^2) == 2.25 + 3.0*x + x^2
T  Expand((a+b)^20 - (b+a)^20) == 0
T  Expand((x+1)^2*(y+1)^2, x) == (1+y)^2 + 2x*(1+y)^2 + x^2*(1+y)^2
T  Expand((1+y)^2 + (x+1)^2, x) == 1 + 2x + x^2 + (1+y)^2
T  Expand((a+b)^2 == c*(d+e)) == (a^2 + 2a*b + b^2 == c*d + c*e)
T  Expand(3) == 3
T  ExpandA((a+b)^2) == a^2 + 2a*b + b^2
T  Expand(x + I * y, Complex => True) == I*Im(x) + -Im(y) + Re(x) + I*Re(y)
T  Expand(Sin(x + I*y), Complex => True) == Cosh(Im(x) + Re(y))*Sin(-Im(y) + Re(x)) + I*Cos(-Im(y) + Re(x))*Sinh(Im(x) + Re(y))
      p = Expand((x-1)*(x-2)*(x-3)*(x^2 + x + 1))
T  p == -6 + 5 * x + -1 * (x ^ 2) + 6 * (x ^ 3) + -5 * (x ^ 4) + x ^ 5
T  Collect( Expand(x + I *y, Complex => True), I) == -Im(y) + I*(Im(x) + Re(y)) + Re(x)

T  Factor(p) == (-3 + x) * (-2 + x) * (-1 + x) * (1 + x + x ^ 2)
T  Factor(2*x^5 + 2*x^4*y + 4*x^3 + 4*x^2*y + 2*x + 2*y) == 2*((1 + x^2)^2)*(x + y)
T  Factor(x^2 + 1, Modulus => 2) == (1 + x)^2
T  Factor(x^10 - 1, Modulus => 2) == ((1 + x)^2)*((1 + x + x^2 + x^3 + x^4)^2)
T  Factor(x^2 + 1, Gaussian => True) == (-1I + x)*(I + x)
T  Factor((x^2 + 4*x + 4)^10000000*(x^2 + 1)) == ((2 + x)^20000000)*(1 + x^2)
T  Factor( 2^(x^2 + 2*x + 1), Deep => True ) == 2^((1 + x)^2)
# T  Factor(x^2 - 2, extension => Sqrt(2))  FIXME #116. raises exception

 ClearAll(a,b,c,p,x,y,f)

#### ExpandFunc

T  ExpandFunc(Gamma(x+2)) == x*Gamma(x)*(1 + x)
T  Simplify(x*Gamma(x)*(1 + x)) == Gamma(x+2)
# FIXME #115  Canononical order should be  x*(1+x)*Gamma(x).  We get x*Gamma(x)*(1+x)

T  ExpandLog(Log(x^2), Force => True) == 2Log(x)
T  ExpandLog(Log(x/y), Force => True) == Log(x) + -Log(y)
T  ExpandLog(Log(x^n), Force => True) == n*Log(x)
T  LogCombine( Log(x) + Log(y), Force => True) == Log(x*y)
T  LogCombine( n*Log(z), Force => True) == Log(z^n)

#### ExpandTrig

T ExpandTrig(Sin(x + y)) == Cos(y)*Sin(x) + Cos(x)*Sin(y)

#### Together, Apart

# Note, Mma and others have this FullForm, but display a 1/(x*y), etc.
     z = ( 1/x + 1/(x+1))
T Together(z) == (x ^ -1) * ((1 + x) ^ -1) * (1 + 2 * x)
T Apart(Together(z)) == z
     ClearAll(z)
T Together(1/x + 1/y + 1/z) == (x^(-1))*(y^(-1))*(z^(-1))*(x*y + x*z + y*z)
T Together(1/(x*y) + 1/y^2) == (x^(-1))*(y^(-2))*(x + y)
T Together(1/(1 + 1/x) + 1/(1 + 1/y)) == ((1 + x)^(-1))*((1 + y)^(-1))*(x*(1 + y) + (1 + x)*y)
T Together(1/Exp(x) + 1/(x*Exp(x))) == (E^(-x))*(x^(-1))*(1 + x)
T Together(1/Exp(2*x) + 1/(x*Exp(3*x))) == (E^((-3)*x))*(x^(-1))*(1 + (E^x)*x)

T Together(Exp(1/x + 1/y), Deep => True) == E^((x^(-1))*(y^(-1))*(x + y))
T Together(Exp(1/x + 1/y)) == E^(x^(-1) + y^(-1))
T Factor((x^2 - 1)/(x^2 + 4*x + 4)) == (-1 + x)*(1 + x)*((2 + x)^(-2))

#### PowSimp

T PowSimp(x^a * x^b) == x^(a + b)
T PowSimp(t^c * z^c, Force => True) == (t*z)^c

#### PowDenest

T PowDenest( (x^a)^b, Force => True  ) ==  x^(a*b)

#### RatSimp

T RatSimp(1/x + 1/y) == (x^(-1))*(y^(-1))*(x + y)

### TrigSimp

T TrigSimp(2*Sin(x)^2 + 2* Cos(x)^2) == 2
T TrigSimp(f(2*Sin(x)^2 + 2* Cos(x)^2)) == f(2)
T TrigSimp( 3*Tanh(x)^7 - 2/Coth(x)^7) == Tanh(x)^7

### ExpTrigSimp

T  ExpTrigSimp(Exp(x) + Exp(-x)) == 2Cosh(x)
T  ExpTrigSimp(Exp(x) - Exp(-x)) == 2Sinh(x)
T  Map(ExpTrigSimp, [Cos(x) + I*Sin(x), Cos(x) - I * Sin(x), Cosh(x) - Sinh(x), Cosh(x) + Sinh(x)]) == [E^(I*x),E^(-I*x),E^(-x),E^x]

### Simplify

T Simplify( Cos(x)^2 + Sin(x)^2) == 1
T Simplify( (x + x^2)/(x*Sin(y)^2 + x*Cos(y)^2) ) == 1 + x
T Cancel(TrigSimp((x + x^2)/(x*Sin(y)^2 + x*Cos(y)^2))) == 1 + x

#### FullSimplify

## Seems to be change in sympy. This fails in the same way
## For Symata on Julia v0.5, v0.6, and v0.7
# T FullSimplify( -Sqrt(-2*Sqrt(2)+3)+Sqrt(2*Sqrt(2)+3) ) == 2

#### Rewrite

ClearAll(nu,z,p,a)

T Rewrite(Tan(x), Sin)  ==  2(Sin(2x)^(-1))*(Sin(x)^2)
# T Rewrite(ExpIntegralE(nu,z), gamma) == (z^(-1/2 + -a*(p^(-1))))*(Gamma((1/2 + a*(p^(-1))),z))

### HyperExpand

T HyperExpand(HypergeometricPFQ([],[], z)) == E^z
T HyperExpand(HypergeometricPFQ([-1/3,1/2],[2/3,3/2], -z)) == (1/5)*Pi^(1/2)*z^(-1/2)*Erf(z^(1/2)) + (-1/5)*z^(1/3)*(Gamma(-1/3) - Gamma((-1/3),z))
T HyperExpand(MeijerG([[],[]], [[0],[]], -z)) == E^z
T HyperExpand(MeijerG([[1,1],[]], [[1],[0]], z)) == Log(1+z)

### CoefficientSympy

## This differs from Mma. Expand is not needed to get the coefficient
T CoefficientSympy((x+y)^4, x*y^3) == 0
T CoefficientSympy(Expand((x+y)^4), x*y^3) == 4

## All Julia version. It much faster: no python translation

### Coefficient

T Coefficient(a,a) == 1
T Coefficient(a,b) == 0
T Coefficient(a^2,a,2) == 1
ex = Expand((x+y)^4)
T Coefficient(ex,x^4) == 1
T Coefficient(ex,x^2) == 6*y^2
T Coefficient(ex,x*y^3) == 4

T Coefficient(-x/8 + x*y, -x) == 1/8 - y

T Coefficient(x+1,x+1) == 1
T Head(Coefficient(3*x,0)) == Coefficient
T Coefficient(z*(1 + x)*x^2, 1 + x) == z*x^2
T Coefficient(1 + 2*x*x^(1 + x), x*x^(1 + x)) == 2
T Coefficient(3 + 2*x + 4*x^2, x) == 2
T Coefficient(3 + 2*x + 4*x^2, x^2) == 4
T Coefficient(3 + 2*x + 4*x^2, x^3) == 0
T Coefficient(-x/8 + x*y, x) == -1/8 + y
T Coefficient(-x/8 + x*y, -x) == 1/8 - y  ## agrees with Mma, sympy gives 1/8
T Coefficient(-x/8 + x*y, -2*x) == 1/16 - y/2
T Coefficient(4*x,2*x) == 2
T Coefficient(x*Infinity,-Infinity*x) == 0 ## agrees with Mma, for better or worse
T Coefficient(x*Infinity,Infinity*x) == 1
T Coefficient(x*Infinity,x) == Infinity
T Coefficient(2*g(x) + 3*g(x)^2,g(x)) == 2
T Head(Coefficient(0,0)) == Coefficient
T Coefficient(z*(x + y)^2 + z*(2*x + 2*y)^2, z) == (x + y)^2 + (2*x + 2*y)^2
T Coefficient(x + 2*y + 3,x,0) == 2*y + 3

#### Numerator, Denominator

T Numerator(3/4) == 3
T Denominator(-3/4) == 4
T Denominator(5) == 1
T Denominator(x) == 1
T Numerator(x^(-2)) == 1
T Denominator(x^(-2)) == x^2
T Denominator(x^(-n)) == x^n
T Denominator(x^n) == 1
T Numerator(3/(4*x*y^2)) == 3
T Denominator(3/(4*x*y^2)) == 4*x*y^2
T Numerator((a+b)/(c+d)) == a + b
T Denominator((a+b)/(c+d)) == c + d
T Denominator(Exp(-x)) == E^x
T Denominator(2^(-x)) == 2^x
T Denominator(x^(-3/2)*y) == x^(3/2)
T Denominator(x^(-1.5)) == x^1.5
T Denominator(1/x + 1/y) == 1
T Numerator(1/x + 1/y) == 1/x + 1/y
T Denominator(f(1/x)) == 1
T Denominator(2.5) == 1
T Numerator(1/2 + I/3) == 3 + 2*I
T Denominator(1/2 + I/3) == 6
T Numerator(3/4*I) == 3*I
T Numerator((1/2)^x) == 1
T Denominator((1/2)^x) == 2^x
T Numerator((2/3)^x) == 2^x
T Denominator((2/3)^x) == 3^x

### CoefficientList

T CoefficientList(x^3 + 2*x^2 + zz *x^5, x) == [0,0,2,1,0,zz]
T CoefficientList((1+x)^3, x) == [1,3,3,1]
T CoefficientList(0, x) == []
T CoefficientList(5, x) == [5]
T CoefficientList(1 + x + x*y + y^2, [x, y]) == [[1,0,1],[1,1,0]]
T CoefficientList((x+y)^2, [x,y]) == [[0,0,1],[0,2,0],[1,0,0]]
T Head(CoefficientList(Sin(x) + x, x)) == CoefficientList
T Head(CoefficientList(x^2 + 1/x, x)) == CoefficientList

 ClearAll(x,y,z,f,deep,gaussian,modulus)
