## Some other tests should be moved here perhaps.

# Issue #151
  ClearAll(n, g, f)
  n = 1
  f = g
  f(n) = 2
T g(1) == 2
  Clear(f)
T Head(f(n)) == f
  ClearAll(n, g, f)

# Set to a protected head or a raw object warns and returns the rhs (was a Julia error / unevaluated)
ClearAll(f, a)
f(x_) := (x = 5)
T f(a) == 5
T f(a) == 5
ClearAll(a)
T f(2a) == 5
T Sin(0) == 0
# Unset removes the value, not the DownValues
ClearAll(f)
f(x_) := x^2
f = Sin
T f(5) == Sin(5)
Unset(f)
T f(5) == 25
T f == f
ClearAll(f, a)

# Unset of a SubValue; ValueQ (Shifrin pp. 38-39). Help holds its argument.
ClearAll(a, b, c, x, y, z, f)
a(b)(1) = x
a(b)(2) = y
Unset(a(b)(1))
T DownValues(a) == [HoldPattern(a(b)(2)) :> y]
T [ValueQ(a(b)(2)), ValueQ(a(b))] == [True, False]
z = 3
T [ValueQ(z), ValueQ(c), ValueQ(1)] == [True, False, False]
f(2) = 5
T [ValueQ(f(2)), ValueQ(f(1 + 1)), ValueQ(f(3)), ValueQ(Sin(Pi)), ValueQ(Sin(x))] == [True, True, False, True, False]
T MemberQ(Attributes(Help), HoldAll)
ClearAll(a, b, c, x, y, z, f)
