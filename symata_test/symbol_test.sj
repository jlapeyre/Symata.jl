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
