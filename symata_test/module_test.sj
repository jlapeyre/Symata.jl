T Module([], 1) == 1

T Module([x],(Return(0);x)) == 0
T Module([x],(Return();x)) == Null

# This returns gensyms
T Not(Module([x],x) === Module([x],x))

# This returns the same variable.
T Module([x],y) === Module([x],y)

# Again, different gensym, each time the Module is evaluated.
 f := Module([x],x)
T  Not(f === f)

# Mma gives these variables the attribute 'Temporary'
T Module([x], (Attributes(x))) == [Temporary]

 x = 3
T Module([x=x], x = x + 2) == 5
T x == 3

 y = x^2
T Module([x=5], x + y) == 5 + x^2
T y == x^2

 ClearAll(f,x0,x)
 f(x0_) := Module([x = x0], (While(x > 0, x = Log(x)), x))
T Chop(f(2.0) + 0.36651292058166435) == 0

# FIXME. Does not work. Maybe Mod is defined differently ?
# gcd(m0_, n0_) :=
#  Module([m = m0, n = n0, ntmp, cnt = 0],
#   (While(n != 0, (Increment(cnt), ntmp = n, n = Mod(m, n), m = ntmp, Println(m," ",n), If(cnt>10,Break()) )), m))

ClearAll(incr,x,y)

T ReplaceAll( incr(y), incr(x_) => Module([y = 1], x + y)) == y + 1

ClearAll(gcd, incr, f,g,x,y)

f(x_) := Module([], (If(x < 10, x*f(x+1), x)))
T f(1) == 3628800
T f(9) == 90
T f(10) == 10
## FIXME: behavior changed after replacing Comparison with Less
#T f("dog") == "dog"
 ClearAll(f,x)

# With: values substituted into the unevaluated body; nothing assigned.
 ClearAll(b,c,x,f,g)
T With([b = 2], b + 1) == 3
T Head(b) == Symbol
T With([b = 2, c = b], [b, c]) == [2, b]
 x = 5
T With([x = 1], Hold(x)) == Hold(1)
T x == 5
T With([b := 1 + 1], Hold(b)) == Hold(1 + 1)
 f(y_) := With([z = y^2], z + 1)
T f(3) == 10
T With([b = 2], Function(b, b + 1)(10)) == 11
T With([b = 2], Function(c, b + c)(10)) == 12
T With([b = 2], With([b = 3], b)) == 3
T With([b = 2], Module([c = b], c + 1)) == 3
 g(n_) := With([m = n - 1], If(m <= 0, 0, g(m) + 1))
T g(5) == 4
T Catch(With([b = Throw(7)], b)) == 7
 ClearAll(b,c,x,f,g)

 ClearTemporary()

# Block localizes values, not names
ClearAll(a, i, f, g)
a := i^2
i = 3
T Block([i = 5], a) == 25
T a == 9
T i == 3
T Block([i], i) == i
T Block([i = i + 1], i) == 4
f(x_) := x + 1
T Block([f], Hold(f(1))) == Hold(f(1))
# The result is evaluated again after the values are restored, as in Mma
T Block([f], f(1)) == 2
T f(1) == 2
g(x_) := Block([i = x], a)
T g(7) == 49
T Catch(Block([i = 10], Throw(a))) == 100
T i == 3
T Attributes(Block) == [HoldAll, Protected]
ClearAll(a, i, f, g)
