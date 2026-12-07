# Test printing of expressions
 savestate = CompactOutput(True)

T ToString((-27/64)^(2/3)) == "(9/16)*(-1)^(2/3)"

T ToString( (a+b)*x ) == "(a + b)*x"
T ToString( -2 * a) == "-2a"
T ToString( -2a) == "-2a"
T ToString( -1 * a) == "-a"
T ToString(a - b) == "a - b"
T ToString(a + -3 * b) == "a - 3b"

T ToString(3 * 3^(1/3)) == "3*3^(1/3)"

# Times with a negative numeric coefficient inside Plus keeps the "*" before a power
T ToString(4 - 2*Sqrt(2)) == "4 - 2*2^(1/2)"
T ToString(a - 3*b^2) == "a - 3*b^2"
T ToExpression(ToString(4 - 2*Sqrt(2))) == 4 - 2*Sqrt(2)

T ToString((I+1)* a) == "(1 + I)*a"

T ToExpression(ToString(Expand((a-b)^5))) == Expand((a-b)^5)

T ToString( -I ) == "-I"
T ToString(-1 * I) == "-I"
T ToString(-2 * I) == "-2I"
T ToString("1/5 * I") == "1/5 * I"
T ToString( (-1)^n ) == "(-1)^n"
T ToString( -1^n ) == "-1^n"
# FIXME
T If(BigIntInput(), True, ToString( - 1.0 * I ) == "-0.0 + -1.0I")
#T ToString( - 1.0 * I ) == "-0.0 + -1.0I"
T ToString(-I * a) == "-I*a"

T ToString(Infinity) == "Infinity"
T ToString(-Infinity) == "-Infinity"
T ToString(1/0) == "ComplexInfinity"
T ToString(0/0) == "Indeterminate"

### HoldForm

f(x_) := HoldForm(x^2)

## FIXME. The first expression is what we want. If we don't evaluate the summand before doing
## the sum, we do get the first version.
#T ToString(Sum(f(i), [i,1,10])) == "1^2 + 2^2 + 3^2 + 4^2 + 5^2 + 6^2 + 7^2 + 8^2 + 9^2 + 10^2"
T ToString(Sum(f(i), [i,1,10])) == "1 + 4 + 9 + 16 + 25 + 36 + 49 + 64 + 81 + 100"

T Map(ReleaseHold, Sum(f(i), [i,1,10])) == 385

### Compound head

T ToString((f+g)(x)) == "(f + g)(x)"

### Format
T Format("{1}, {2}, {1}", (a+b)^3, 10) == "(a + b)^3, 10, (a + b)^3"
T Format("{1:04d} {2:*>10}",10,f+g) == "0010 *****f + g"

## Bug is in format
T If(BigIntInput(), True, Isa(Format(1/2, Conversion => "e"), String))
T If(BigIntInput(), True, Format(1/2, Conversion => "e") ==  "5e-01")
T Format(1.0, Conversion => "e") == "1e+00"
T If(BigIntInput(), True, Format(1, Conversion => "e") == "1e+00")

##  Issue #56
ClearAll(f, x, y)
T ToString(FullForm(f(x)(y))) == "f(x)(y)"

T ToString(FullForm(1/2)) == "Rational(1, 2)"
T ToString(FullForm(1 + I)) == "Complex(1, 1)"
T ToString(FullForm(1/2 + 2*I)) == "Complex(Rational(1, 2), Rational(2, 1))"

CompactOutput(savestate)

ClearAll(a,b,x,savestate,f,x,ex,n)

# FloatFormat uses Format.cfmt
FloatFormat(5)
T ToString(N(Pi)) == "3.1416"
T ToString(1.0) == "1."
FloatFormat(Full)
T ToString(N(Pi)) == "3.141592653589793"
BigFloatFormat(20)
T ToString(N(Pi,40)) == "3.1415926535897932385"
BigFloatFormat(Full)

# ^ is right associative
ClearAll(x, a, b)
T ToString((x^a)^b) == "(x^a)^b"
T ToString(x^(a^b)) == "x^a^b"
