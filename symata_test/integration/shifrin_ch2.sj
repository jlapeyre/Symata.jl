# Examples from L. Shifrin, "Mathematica Programming: An Advanced Introduction" (2008),
# chapter II, elementary operations (pp. 34-57).
# Mma's `?a` is `Help(a)`; `x =!= y` is `UnsameQ(x, y)`; Mma's `Print` is `Println`
# (Symata's `Print` adds no newline, as in Julia). Not tested: `Remove` (not implemented),
# `SubValues` (Symata lists them with the DownValues of the symbol), messages, Timing.

# pg 34, legitimate symbol names
ClearAll(a, b, c, d, x, y, z, f, test, inc)
T Head(a && True) == Symbol
T Head(Unevaluated(a && True)) == And

# pg 36, OwnValues and DownValues
a = 3
T OwnValues(a) == [HoldPattern(a) :> 3]
b(1) = 1
b(2) = 4
b(3) = 9
T OwnValues(b) == []
T DownValues(b) == [HoldPattern(b(1)) :> 1, HoldPattern(b(2)) :> 4, HoldPattern(b(3)) :> 9]

# pg 37-39, SubValues, Unset, ValueQ
ClearAll(a, b, c, x, y, z)
a(b)(1) = x
a(b)(2) = y
a(c)(1) = z
T Head(Unevaluated(a(b)(1))) == a(b)
T DownValues(a) == [HoldPattern(a(b)(1)) :> x, HoldPattern(a(b)(2)) :> y, HoldPattern(a(c)(1)) :> z]
Unset(a(b)(1))
T DownValues(a) == [HoldPattern(a(b)(2)) :> y, HoldPattern(a(c)(1)) :> z]
Options(b) = [Heads => True]
Attributes(b) = HoldAll
Clear(b)
T Attributes(b) == [HoldAll]
T Options(b) == [Heads => True]
ClearAll(b)
T Attributes(b) == []
T [ValueQ(a(b)(2)), ValueQ(a(b))] == [True, False]

# pg 40
ClearAll(a)
T a == a
T Head(Sin(a)) == Sin

# pg 41, Set and SetDelayed
ClearAll(a, b)
a = RandomInteger([1, 10])
T Length(Union(Table(a, [5]))) == 1
b := RandomInteger([1, 100000])
T Length(Union(Table(b, [5]))) > 1

# pg 42, chain assignments
ClearAll(a, b, c)
a = b = c = 2
T [a, b, c] == [2, 2, 2]
ClearAll(a, b, c)
a := b := c := 2
T [a, b, c] == [Null, Null, 2]

# pg 43
ClearAll(f, a, b, c)
T f(Sequence(a, b, c)) == f(a, b, c)

# pg 44, Equal
ClearAll(a, b, c, d)
a = b = c = 2
d = 3
T [a == b, b == d, a == b == c, Equal(a, b, c), Equal(a, b, c, d)] == [True, False, True, True, False]
ClearAll(a, b, c, d, x)
T Head(Sin(x)^2 + Cos(x)^2 == 1) == Equal
T Simplify(Sin(x)^2 + Cos(x)^2) == 1

# pg 45
T Simplify(Sin(x)^2 + Cos(x)^2 == 1) == True
T Solve(x^2 - 3x + 2 == 0, x) == [[x => 1], [x => 2]]
ClearAll(x, test)
test = Sin(x) == 0
x = Pi
T test == True
ClearAll(x)
T Head(test) == Equal

# pg 46, side effects
T OwnValues(test) == [HoldPattern(test) :> (Sin(x) == 0)]
ClearAll(a, inc)
a = 5
inc(x_) := x = x + 1
Attributes(inc) = [HoldAll]
T (inc(a) == inc(a)) == False
T a == 7

# pg 47-48, SameQ, Equal of exact and approximate numbers
ClearAll(x)
T SameQ(Sin(x)^2 + Cos(x)^2, 1) == False
T (Pi/2 == Pi/2.) == True
T SameQ(Pi/2, Pi/2.) == False

# pg 48, TrueQ
ClearAll(a, b, c, d)
a := Equal(c, d)
b := SameQ(c, d)
T [a, b] == [c == d, False]
c = Pi/2
d = Pi/2.
T [a, b] == [True, False]
ClearAll(a, b, c, d)
a := TrueQ(Equal(c, d))
T a == False
c = Pi/2
d = Pi/2.
T a == True

# pg 49, logical operators
ClearAll(a, b, c, d)
T Head(And(a, b)) == And
T TrueQ(And(a, b)) == False
T Length(And(a, b, c)) == 3
T Head(Or(a, b, c)) == Or

# pg 50-51, If
ClearAll(a, b, c, d)
T Head(If(a, b, c)) == If
T If(a, b, c, d) == d
ClearAll(a, b, x, y)
a := If(EvenQ(b), x, y)
T a == y
b = 2
T a == x
b = 3
T a == y
ClearAll(a, x, y, test)
a := If(test, x, y)
test := (Sin(x) == Cos(x))
T Head(a) == If
x = Pi/2
T a == y
x = Pi/4
T a == Pi/4

# pg 52-53, loops
ClearAll(i, a, x)
res = []
For(i = 1, i <= 5, Increment(i), AppendTo(res, i))
T res == [1, 2, 3, 4, 5]
res = []
i = 1
While(i <= 5, (AppendTo(res, i); Increment(i)))
T res == [1, 2, 3, 4, 5]
ClearAll(i)
res = []
Do(AppendTo(res, i), [i, 5])
T res == [1, 2, 3, 4, 5]
a := i^2
res = []
Do(AppendTo(res, a), [i, 1, 5])
T res == [1, 4, 9, 16, 25]
T i == i
i = 1
res = []
Do((AppendTo(res, "*"); If(Increment(i) > 3, Break())), [50])
T res == ["*", "*", "*", "*"]

# pg 54
ClearAll(i, sm)
sm = 0
Do(sm = sm + i, [i, 100000])
T sm == 5000050000
T Apply(Plus, Range(100000)) == 5000050000

# pg 55-56
ClearAll(a, b, c, lst)
T SameQ([a, b, c], List(a, b, c))
T Sin(Pi) == 0
T Head(Sin(5)) == Sin
lst = [1, 2, 3, 4, 5]
T lst[1] == 1
ClearAll(a, b, c, d, x, y, z, f, test, inc, i, lst, res, sm)
