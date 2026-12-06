T Function(x,x^2)(3) == 9
T Function(x,x^2)(y) == y^2
T Function(x,y)(z) == y
T Function(x,3)(z) == 3
T Function([u,v],3)(z, w) == 3
T Function([u,v],x)(z, w) == x
# Too few arguments: warns, as in Mma, and stays unevaluated
T Head(Function([u,v],x)(z)) == Function([u,v],x)
T Function([x,y],x+y)(2,3) == 5
T Function([x,y],x+y)(u,v) == u+v
T Array(Function([x,y],x^2+y^2), [3,3]) == [[2,5,10],[5,8,13],[10,13,18]]

T Map(Function(x,x^2), [1,2,c]) == [1,4,c^2]

## Syntax
T ([x,y] -> x+y)(2,3) == 5
T ( x -> x^2)(a) == a^2
T Function(x,x) == x -> x
T Function(x,x^2) == x -> x^2
T Function(x,(3,x^2)) == x -> (3,x^2)
T Function([x,y],(3,x^2+y)) == [x,y] -> (3,x^2+y)

Apply(ClearAll,UserSyms())

# The body of x -> (a; b) has both statements.
T Map(x -> (If(x > 1, 0); x), [1, 2, 3]) == [1, 2, 3]
T Function(x, (y = x; y + 1))(2) == 3
T (x -> (y = x; y + 1))(2) == 3
ClearAll(y)

# (u, v) -> body is a function of two arguments
T ((u, v) -> u + v)(1, 2) == 3
T Fold((u, v) -> 2 * u + v, 0, [1, 0, 1]) == 5

# Function with attributes
ClearAll(a, f, g, t, x, y)
T Function(t, g(t, [3, 4, 5]), [Listable])([1, 2]) == [g(1, [3, 4, 5]), g(2, [3, 4, 5])]
# A held argument that the body does not use is never evaluated
n = 0
Function(t, 1, HoldFirst)(n += 1)
T n == 0
Function(t, 1, [HoldAll])(n += 1)
T n == 0
Function(t, 1)(n += 1)
T n == 1
ClearAll(n)
# In a rule, the pattern variable is substituted into a Function with attributes
f(n_) := Function(x, x + n, Listable)
T f(1)([1, 2]) == [2, 3]
# Function(body) with slots
T Function(Slot(1)^2)(3) == 9
T Function(Plus(SlotSequence()))(1, 2, 3) == 6
T Function(Slot(1) * Plus(SlotSequence(2)))(2, 3, 4, 5) == 24
T Function(Sort(Slot(1), Function(First(Slot(1)) <= First(Slot(2)))))([[2, 3], [1, 4]]) == [[1, 4], [2, 3]]
T Array(Function(1), 3) == [1, 1, 1]
# A variable of an outer Function in the head of an inner application
T Function([x, y], Function(t, g(t, y))(x))(1, 5) == g(1, 5)
ClearAll(a, f, g, t, x, y)

# Options
ClearAll(f, a, b)
T Options(f) == []
Options(f) = [a => 1, b => 2]
T SetOptions(f, b => 3) == [a => 1, b => 3]
T Options(f) == [a => 1, b => 3]
T Head(SetOptions(f, c => 3)) == SetOptions
T Options(f) == [a => 1, b => 3]
T OptionQ(a => 1)
T OptionQ([a => 1, [b :> 2]])
T OptionQ([])
T ! OptionQ(5)
T ! OptionQ([a => 1, 5])
ClearAll(f, a, b)
