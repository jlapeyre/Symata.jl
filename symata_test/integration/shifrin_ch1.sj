# Examples from L. Shifrin, "Mathematica Programming: An Advanced Introduction" (2008),
# chapter I, introduction (pp. 26-33).
# Not tested: TreeForm (not implemented), Trace(expr) (Symata's Trace is a switch).

# pg 26, atoms and normal expressions
ClearAll(a, b, f, g, h, x, y, z, z1, x1, y1)
T [AtomQ(x), AtomQ(Sin(x)), AtomQ(1 + I*2), AtomQ(2/3)] == [True, False, True, True]
T ToString(FullForm(z*Sin(x + y))) == "Times(z,Sin(Plus(x,y)))"

# pg 27, heads
a = z*Sin(x + y)
T Head(a) == Times
b = f(g)(h)(x)
T Head(b) == f(g)(h)
T Head(f(g)(h)) == f(g)
T Head(f(g)) == f

# pg 28. The heads of numbers differ: Mma has Integer, Real, Rational, Complex; Symata gives
# Julia types. Head(f), Head(Pi), Head("abc") agree.
T [Head(f), Head(Pi), Head("abc")] == [Symbol, Symbol, String]
T [a[0], a[1], a[2], a[2, 0], a[2, 1], a[2, 1, 0], a[2, 1, 1], a[2, 1, 2]] == [Times, z, Sin(x + y), Sin, x + y, Plus, x, y]

# pg 28-29, levels
ClearAll(a)
a = z*Sin(x + y) + z1*Cos(x1 + y1)
T ToString(FullForm(a)) == "Plus(Times(z1,Cos(Plus(x1,y1))),Times(z,Sin(Plus(x,y))))"
T Level(a, [0]) == [z1*Cos(x1 + y1) + z*Sin(x + y)]
T Level(a, [1]) == [z1*Cos(x1 + y1), z*Sin(x + y)]
T Level(a, [2]) == [z1, Cos(x1 + y1), z, Sin(x + y)]
T Level(a, [3]) == [x1 + y1, x + y]
T Level(a, [4]) == [x1, y1, x, y]
T Level(a, [-1]) == [z1, x1, y1, z, x, y]
T Level(a, [-2]) == [x1 + y1, x + y]
T Level(a, [-3]) == [Cos(x1 + y1), Sin(x + y)]
T Level(a, [-4]) == [z1*Cos(x1 + y1), z*Sin(x + y)]

# pg 30
T [Plus(1, 2, 3, 4), Times(1, 2, 3, 4)] == [10, 24]
ClearAll(a, b, c, d, e)
T [a, c, d, c] ./ (a => b) == [b, c, d, c]
ClearAll(f)
f(x_) := x^2
T [f(2), f("word"), f(Newton)] == [4, "word"^2, Newton^2]

# pg 31, DownValues, restricted patterns
T DownValues(f) == [HoldPattern(f(x_)) :> x^2]
ClearAll(f)
f(x_Integer) := x^2
T [f(2), f(Pi), f("word"), f(Newton)] == [4, f(Pi), f("word"), f(Newton)]
ClearAll(f)
f(x_`EvenQ`) := x
f(x_`OddQ`) := x^2
f(x_) := Sin(x)

# pg 32
T [f(1), f(2), f(3), f(4), f(3/2), f(Newton), f(Pi)] == [1, 2, 9, 4, Sin(3/2), Sin(Newton), 0]
T [EvenQ(2), EvenQ(3), OddQ(2), OddQ(3)] == [True, False, False, True]
T [EvenQ(Newton), OddQ(Newton)] == [False, False]

# Automatic rule reordering: the general rule, defined first, is tried last
ClearAll(f)
f(x_) := Sin(x)
f(x_`EvenQ`) := x
f(x_`OddQ`) := x^2
T [f(1), f(2), f(3), f(4), f(3/2), f(Newton)] == [1, 2, 9, 4, Sin(3/2), Sin(Newton)]
T DownValues(f) == [HoldPattern(f(x_`EvenQ`)) :> x, HoldPattern(f(x_`OddQ`)) :> x^2, HoldPattern(f(x_)) :> Sin(x)]

# pg 33
T ToString(FullForm(Sin(Pi + Pi))) == "0"
ClearAll(a, b, f, g, h, x, y, z, z1, x1, y1)
