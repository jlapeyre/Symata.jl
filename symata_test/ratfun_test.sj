# Together, Cancel and Apart (src/ratfun.jl). Expected values are Mathematica's output.

#### Together

T Together(1/x + 1/(x + 1)) == (1 + 2*x)/(x*(1 + x))
T Together(1/x + 1/y + 1/z) == (x*y + x*z + y*z)/(x*y*z)
T Together(1/(x*y) + 1/y^2) == (x + y)/(x*y^2)
T Together(1/(1 + 1/x) + 1/(1 + 1/y)) == (x + y + 2*x*y)/((1 + x)*(1 + y))
T Together(1/Exp(x) + 1/(x*Exp(x))) == (1 + x)/(E^x*x)
T Together(1/Exp(2*x) + 1/(x*Exp(3*x))) == (1 + E^x*x)/(E^(3*x)*x)
T Together(Exp(1/x + 1/y)) == E^(x^(-1) + y^(-1))
T Together((x^2 - 1)/(x - 1)) == 1 + x
T Together(1/(x - 1) - 1/(x + 1)) == 2/((-1 + x)*(1 + x))
T Together(a/(x^2 - 1) + b/(x - 1)) == (a + b + b*x)/((-1 + x)*(1 + x))
T Together(x/2 + 1/3) == (2 + 3*x)/6
T Together(x/(2*y) + 3/(4*z)) == (3*y + 2*x*z)/(4*y*z)
T Together(1/(a + b)^2 + 1/(a + b)) == (1 + a + b)/(a + b)^2
T Together(Sqrt(2)/x + 1/(Sqrt(2)*x)) == 3/(Sqrt(2)*x)
T Together(1/x^(1/2) + 1/x) == (1 + Sqrt(x))/x
T Together(1/x^a + 1/x^(2*a)) == (1 + x^a)/x^(2*a)
T Together([1/x + 1, 1/y + 1]) == [(1 + x)/x, (1 + y)/y]
T Together(f(1/x + 1/y)) == f(x^(-1) + y^(-1))
T Together(1/(2*x + 2) + 1/(x + 1)) == 3/(2*(1 + x))
T Together((x^2 + 2*x + 1)/(x^2 - 1) + 1) == (2*x)/(-1 + x)
T Together(1.5/x + 1/y) == (x + 1.5*y)/(x*y)
T Together(I/x + 1/(x + I)) == (-1 + (1 + I)*x)/(x*(I + x))
T Together(1/(x^2 - 1)) == (-1 + x^2)^(-1)
T Together(1/(x^2 - 2*x + 1)) == (-1 + x)^(-2)
T Together(1/(x^2 - 1) + 1/(x^3 - 1)) == (2 + 2*x + x^2)/((-1 + x)*(1 + x)*(1 + x + x^2))
T Together(1/(x^2 + 3*x + 2) + 1) == (3 + 3*x + x^2)/(2 + 3*x + x^2)
T Together(1/(x^2 + 3*x + 2) + 1/(x + 1)) == (3 + x)/((1 + x)*(2 + x))
T Together(1/(x^2 + 3*x + 2) + 1/(x^2 + 4*x + 3)) == (5 + 2*x)/((1 + x)*(2 + x)*(3 + x))
T Together(x/(x^2 - 1)) == x/(-1 + x^2)
T Together((x + 1)^2/(x^2 - 1)) == (1 + x)/(-1 + x)
T Together(1 + x) == 1 + x
T Together((x + 1)^2) == (1 + x)^2
T Together((x + 1)^2 + 1/x) == (1 + x + 2*x^2 + x^3)/x
T Together((a + b)/c + d) == (a + b + c*d)/c
T Together(1/(2*x) + 1/(4*x^2)) == (1 + 2*x)/(4*x^2)
T Together(-(1 - x)^(-1) + 1/x) == (-1 + 2*x)/((-1 + x)*x)
T Together(1/(1 - x)) == (1 - x)^(-1)
T Together(1/(-1 - x)) == (-1 - x)^(-1)
T Together((-x - 1)/(y - 1)) == (-1 - x)/(-1 + y)
T Together(1/(x - I) + 1/(x + I)) == (2*x)/((-I + x)*(I + x))
T Together(1/x^2 + 1/x^(3/2)) == (1 + Sqrt(x))/x^2
T Together(1/x^(1/3) + 1/x^(1/2)) == (1 + x^(1/6))/Sqrt(x)
T Together(2^x/(2^(2*x) + 1) + 1) == (1 + 2^x + 2^(2*x))/(1 + 2^(2*x))
T SameQ(Together((x^2 - 1)/(x - 1) == y), 1 + x == y)
T Together((x + 1)/(x^2 + 3*x + 2)) == (2 + x)^(-1)
T Together((1 - x)/(2 - 2*x^2) + 1/y) == (2 + 2*x + y)/(2*(1 + x)*y)
T Together(1/(1 - x) + 1/(1 - x)^2) == (2 - x)/(-1 + x)^2
T Together(1/(x - y) + 1/(y - x)^2) == (1 + x - y)/(x - y)^2
T Together((x^2 - 1)/(1 + x) + 1/(x + 1)) == x^2/(1 + x)
T Together(x/(Sqrt(2) + x) + 1) == (Sqrt(2) + 2*x)/(Sqrt(2) + x)

#### Cancel

T Cancel((2*x^2 - 2)/(x^2 - 2*x + 1)) == (2*(1 + x))/(-1 + x)
T Cancel((x^2 - y^2)/(x - y)) == x + y
T Cancel((x^2 - 1)/(x - 1) + (x^2 - 4)/(x - 2)) == 3 + 2*x
T Cancel((x - 1)/(1 - x)) == -1
T Cancel((4*x^2 - 4)/(6*x - 6)) == (2*(1 + x))/3
T Cancel((x^2/2 - 1/2)/(x/3 - 1/3)) == (3*(1 + x))/2
T Cancel((Sin(y)^2 - 1)/(Sin(y) - 1)) == 1 + Sin(y)
T Cancel((x^3 - y^3)/(x^2 - y^2)) == (x^2 + x*y + y^2)/(x + y)
T Cancel((a*x + a)/(b*x + b)) == a/b
T Cancel(x/y) == x/y
T Cancel((x^2 + 2*x + 1)/(x + 1) + 1/x) == 1 + x^(-1) + x
T Cancel((Exp(2*x) - 1)/(Exp(x) - 1)) == 1 + E^x
T Cancel((x^(2*a) - 1)/(x^a - 1)) == 1 + x^a
T Cancel((x^2 + 1)/(x + I)) == -I + x
T Cancel((x^2 - I^2)/(x - I)) == I + x
T Cancel((1.5*x^2 - 1.5)/(x - 1)) == (1.5*(-1.0 + 1.0*x^2))/(-1.0 + x)
T Cancel((x^2 - 1)/(2.0*x - 2.0)) == (0.5*(-1.0 + 1.0*x^2))/(-1.0 + 1.0*x)
T SameQ(Cancel((x^2 - 1)/(x - 1) == y), 1 + x == y)
T Cancel([(x^2 - 1)/(x - 1)]) == [1 + x]
T Cancel((x + 1)/(1 - x)) == (-1 - x)/(-1 + x)
T Cancel((x^2 - 1)/(1 - x)) == -1 - x
T Cancel((x^2 - 1)/(2 - 2*x)) == (-1 - x)/2
T Cancel((-x - 1)/(y - 1)) == (-1 - x)/(-1 + y)
T Cancel(1/(x^2 - 2*x + 1)) == (1 - 2*x + x^2)^(-1)
T Cancel((x + 1)/(x^2 + 3*x + 2)) == (2 + x)^(-1)
T Cancel((2*x + 2)/(4*x^2 + 4*x)) == 1/(2*x)
T Cancel((x*y - y)/(x^2 - 1)) == y/(1 + x)
T Cancel((x^2 - 1)/(3*x - 3) + 1/(x - 1)) == (-1 + x)^(-1) + (1 + x)/3
T Cancel(a/b + (x^2 - 1)/(x - 1)) == 1 + a/b + x
T Cancel((1 - x^2)/(1 + x)) == 1 - x
T Cancel((x^2 - 1)/(x - 1)^3) == (1 + x)/(-1 + x)^2
T Cancel(((x^2 - 1)/(x - 1))^3) == (1 + x)^3
T Cancel((x^2 - 1)^2/(x - 1)) == (-1 + x)*(1 + x)^2
T Cancel((1 + x)^2*(x - 1)/(x^2 - 1)) == 1 + x
T Cancel((a^2 - b^2)/(a - b)/c) == (a + b)/c
T Cancel((1/2*x^2 - 1/2)/(x + 1)) == (-1 + x)/2
T Cancel((Sqrt(2)*x - Sqrt(2))/(x^2 - 1)) == Sqrt(2)/(1 + x)
T Cancel((x^2 - 2)/(x - Sqrt(2))) == (2 - x^2)/(Sqrt(2) - x)

#### Apart

T Apart(1/(x^2 - 1)) == 1/(2*(-1 + x)) - 1/(2*(1 + x))
T Apart((x + 2)/(x^2 - 3*x + 2)) == 4/(-2 + x) - 3/(-1 + x)
T Apart(1/((x - 1)^2*(x + 2))) == 1/(3*(-1 + x)^2) - 1/(9*(-1 + x)) + 1/(9*(2 + x))
T Apart(x^3/(x^2 - 1)) == 1/(2*(-1 + x)) + x + 1/(2*(1 + x))
T Apart(1/(x^2 + 1)/(x - 1)) == 1/(2*(-1 + x)) + (-1 - x)/(2*(1 + x^2))
T Apart(1/(x*(x + 1))) == x^(-1) - (1 + x)^(-1)
T Apart(1/(x^3 - 1)) == 1/(3*(-1 + x)) + (-2 - x)/(3*(1 + x + x^2))
T Apart(1/(x^4 - 1)) == 1/(4*(-1 + x)) - 1/(4*(1 + x)) - 1/(2*(1 + x^2))
T Apart(1/(x^2 - 2)) == (-2 + x^2)^(-1)
T Apart((2*x + 1)/(2*x^2 + 3*x + 1)) == (1 + x)^(-1)
T Apart(1/(x*y + y)) == 1/((1 + x)*y)
T Apart(1/(x*y + y), x) == 1/((1 + x)*y)
T Apart(1/((x + 1)*(x + 2)) + 1/(x - 3)) == (-3 + x)^(-1) + (1 + x)^(-1) - (2 + x)^(-1)
T Apart(1/(x^2 + x + 1)/x) == x^(-1) + (-1 - x)/(1 + x + x^2)
T SameQ(Apart((x^2 - 1)/(x - 1) == y), 1 + x == y)
T Apart(1/(x^2 - 1) + y/(y^2 - 1)) == 1/((-1 + x)*(1 + x)) + 1/(2*(-1 + y)) + 1/(2*(1 + y))
T Apart(1/(x^2 - 1) + y/(y^2 - 1), y) == 1/((-1 + x)*(1 + x)) + 1/(2*(-1 + y)) + 1/(2*(1 + y))
T Apart(1/((x^2 - 1)*(y + x))) == 1/((-1 + x)*(1 + x)*(x + y))
T Apart(1/((x^2 - 1)*(y + x)), x) == -1/2*1/((1 + x)*(-1 + y)) + 1/(2*(-1 + x)*(1 + y)) + 1/((-1 + y)*(1 + y)*(x + y))
T Apart(1/(x^2 - 1)^2) == 1/(4*(-1 + x)^2) - 1/(4*(-1 + x)) + 1/(4*(1 + x)^2) + 1/(4*(1 + x))
T Apart(1/((x^2 + 1)^2*(x - 1))) == 1/(4*(-1 + x)) + (-1 - x)/(2*(1 + x^2)^2) + (-1 - x)/(4*(1 + x^2))
T Apart(Sin(x)/(x^2 - 1)) == Sin(x)/((-1 + x)*(1 + x))
T Apart(1/(Sin(x)^2 - 1)) == 1/(2*(-1 + Sin(x))) - 1/(2*(1 + Sin(x)))
T Apart(1/(Sin(x)^2 - 1), Sin(x)) == 1/(2*(-1 + Sin(x))) - 1/(2*(1 + Sin(x)))
T Apart(1/(x^2 - 1.0)) == 0.5/(-1.0 + 1.0*x) - 0.5/(1.0 + 1.0*x)
T Apart((x^5 + 1)/(x^2 - 1)) == (-1 + x)^(-1) + x + x^3
T Apart(1/(x^2 + 2*x)) == 1/(2*x) - 1/(2*(2 + x))
T Apart(1/(4*x^2 - 1)) == 1/(2*(-1 + 2*x)) - 1/(2*(1 + 2*x))
T Apart(1/((2*x + 1)^2*(x - 3))) == 1/(49*(-3 + x)) - 2/(7*(1 + 2*x)^2) - 2/(49*(1 + 2*x))
T Apart(1/(x^3 - x)) == 1/(2*(-1 + x)) - x^(-1) + 1/(2*(1 + x))
T Apart((3*x + 5)/(x^2 + 2*x + 1)) == 2/(1 + x)^2 + 3/(1 + x)
T Apart(x^2/(x^2 + 1)) == 1 - (1 + x^2)^(-1)
T Apart(x) == x
T Apart((x^2 - 1)/(x - 1)) == 1 + x
T Apart(1/(x + 1) + 1/(x + 1)^2*x) == -(1 + x)^(-2) + 2/(1 + x)
T Apart(1/(x^4 + 4)) == (2 - x)/(8*(2 - 2*x + x^2)) + (2 + x)/(8*(2 + 2*x + x^2))
T Apart(1/(x^3 - 2)) == (-2 + x^3)^(-1)
T Apart(1/(x^2 + x)^2) == x^(-2) - 2/x + (1 + x)^(-2) + 2/(1 + x)
T Apart(1/((x + 1)*(x + I))) == (1/2 + I/2)/(I + x) - (1/2 + I/2)/(1 + x)
T Apart(2/(x*(x + y))) == 2/(x*(x + y))
T Apart(1/((x - 1)*(y - 1)*(x + 1))) == 1/((-1 + x)*(1 + x)*(-1 + y))
T Apart(1/((a - 1)*(b^2 - 1))) == 1/(2*(-1 + a)*(-1 + b)) - 1/(2*(-1 + a)*(1 + b))
T Apart(1/((b - 1)*(a^2 - 1))) == 1/((-1 + a)*(1 + a)*(-1 + b))
T Apart(1/(x^2 - 1), y) == 1/((-1 + x)*(1 + x))
T Apart(1/(x^2 - 1) + 1/(z^2 - 1), y) == (-2 + x^2 + z^2)/((-1 + x)*(1 + x)*(-1 + z)*(1 + z))
T Apart((x^2 + y)/(x^2 - 1), x) == 1 + (-1 - y)/(2*(1 + x)) + (1 + y)/(2*(-1 + x))
T Apart(1/((x^2 - 1)*Log(x))) == 1/((-1 + x)*(1 + x)*Log(x))
T Apart(Exp(y)/(x^2 - 1), x) == E^y/(2*(-1 + x)) - E^y/(2*(1 + x))
T Apart(1/(x^2 - 1) + 1/x + x + 3) == 3 + 1/(2*(-1 + x)) + x^(-1) + x - 1/(2*(1 + x))
T Apart(2*x^2/(x^2 - 1)) == 2 + (-1 + x)^(-1) - (1 + x)^(-1)
T Apart(1/(x^5 - x)) == 1/(4*(-1 + x)) - x^(-1) + 1/(4*(1 + x)) + x/(2*(1 + x^2))
T Apart((x^3 + 1)/(x^2*(x^2 + 1))) == x^(-2) + (-1 + x)/(1 + x^2)
T Apart(1/(x^6 - 1)) == 1/(6*(-1 + x)) - 1/(6*(1 + x)) + (-2 + x)/(6*(1 - x + x^2)) + (-2 - x)/(6*(1 + x + x^2))
#### Differences from Mathematica

# Mathematica rewrites 1/Sin(x) as Csc(x) along the way.
T Together(Sin(x)/(Cos(x) + 1) + 1/Sin(x)) == (1 + Cos(x) + Sin(x)^2)/((1 + Cos(x))*Sin(x))
# Equal to Mathematica's (1 + x + Sqrt(1 + x))/(1 + x)^(3/2), with the common factor cancelled.
T Together(1/Sqrt(1 + x) + 1/(1 + x)) == (1 + Sqrt(1 + x))/(1 + x)
# Mathematica does not split when the coefficients involve algebraic numbers. Here Sqrt(2) is
# treated as a symbol.
T Apart((x + Sqrt(2))/(x^2 - 1)) == (1 + Sqrt(2))/(2*(-1 + x)) + (1 - Sqrt(2))/(2*(1 + x))

#### Other cases

T Together(0) == 0
T Together(x) == x
T Cancel(1/(x - y) - 1/(x - y)) == 0
T Together(1/(x - y) - 1/(x - y)) == 0
T Apart(1/(x^2 - 1), Sin(x)) == 1/((-1 + x)*(1 + x))
T Together(Cancel(Apart(1/(x^5 - x)))) == 1/((-1 + x)*x*(1 + x)*(1 + x^2))
# The denominator is split by SymPy (degree 4, no rational roots).
T Apart(1/(x^4 + 4)) == (2 - x)/(8*(2 - 2*x + x^2)) + (2 + x)/(8*(2 + 2*x + x^2))
