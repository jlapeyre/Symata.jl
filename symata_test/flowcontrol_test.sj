### Do

 ClearAll(a,i,x,q)

 a = 0
 Do(a = a + 1 , [10])
T a == 10

 (i = 0; Do( (i += 1; If(i>3, Break())) , [10]))
T i == 4

# Test that i is localized
 a = 0
 i = "zebra"
 Do(a = a + i , [i,10])

T  a == 55
T i == "zebra"
 a = 0
 Do(a = a + i , [i,10,1,-1])
T  a == 55
 a = 0
## FIXME: broken in v0.6
#  Do(a = a + x , [x,q, 5*q,q])
# T a == 15*q

   a = 0
## FIXME: broken in v0.6
#   Do(a = a + x , [x,5*q,q,-q])
# T  a == 15*q

 a = 0
 Do(a = a + x , [x,[1,2,3]])
T a == 6
 ClearAll(a,i,x,q)

### For

 m = [0,0,0]
 For(i=1, i <= 3, i = i + 1, m[i] = i + 1)
T [2,3,4] == m

 For(i=1,i<10, (Increment(i); If(i>3, Break())))
T i == 4
 For(i=10,i>0, (Decrement(i); If(i<5, Break())))
T i == 4

# Giving the wrong number of arguments
# TODO. Implement Quiet to silence the warning messages.
T Head(For(1)) == For
T Head(For(1,2,3,4,5)) == For

ClearAll(m,i,res)

### While

  ClearAll(i)
  i = 0
  While(i < 5, i = i + 1)
T i == 5
  i = 0
T While(i < 5, (i = i + 1; If(i>2, Break()))) == Null
T i == 3
  ClearAll(i)
  n = 1
  While(n<10, (n += 1; If(n>3, Break()); n))
T n == 4
  ClearAll(n, i, sum)
  sum = 0
  Do(sum += i, [i, [1, 2, 3, 4, 5]])
T Head(i) == Symbol
T sum == 15
  ClearAll(i, sum)

 n = 1
T While( (n += 1) < 4) == Null
T n == 4
 ClearAll(n)

 (m = 0; n = 0)
T While( (n += 1) < 10, ( If(n>3, Continue()); m += n) ) == Null
T n == 10
T m == 6

### If

T If(True,1) == 1
T If(False,1,True)
T If("cat",1,2,True)
T If(False,1) == Null
T Head(If(a == b, 1, 2)) == If

ClearAll(retv)

#### Break, Continue, Return

T (1;2;Return(0);3;4) == Return(0)

 n = 0
T Do( (n += i; If(n>3, Return("dog"))) , [i,10]) == "dog"

 n = 0
T For(i=1, i<100, i += 1, (If(i>3, Continue()); n += i)) == Null
T i == 100
T n == 6

T For(i=1, i<100, i += 1, If(i>3,Return(0))) == Return(0)
T i == 4

 ClearAll(n,i)

 n = 0
T Do( ( If(i>3, Continue()); n += i ) , [i,100]) == Null
T n == 6
T Head(i) == Symbol

ClearAll(n,i,m)

# Break and Continue in a function called from a loop act on the loop.
g(x_) := (If(x > 2, Break()); x)
 n = 0
T Do(n += g(i), [i, 10]) == Null
T n == 3
g(x_) := (If(OddQ(x), Continue()); x)
 n = 0
T Do(n += g(i), [i, 10]) == Null
T n == 30

# Continue in Do over a symbolic range still advances the iterator.
 n = 0
T Do((If(i == a + 1, Continue()); n += i), [i, a, a + 3]) == Null
T n == 3a + 5

# Return returns from the function whose rule fired.
g(x_) := (If(x > 0, Return(1)); -1)
T g(3) == 1
T g(-3) == -1
g(x_) := (Return(x + 1); 0)
T g(1) == 2
g(x_) := For(i = 1, i < 10, i += 1, If(i > x, Return(i)))
T g(3) == 4
g(x_) := h(x)
h(x_) := Return(x)
T g(5) == 5
g(x_) := (Do(If(i > x, Return(i)), [i, 10]); 99)
T g(3) == 99
T Function(x, (Return(x); 0))(7) == 7
T Map(x -> (If(x > 1, Return(0)); x), [1, 2, 3]) == [1, 0, 0]

# A chain of more than 10 rule applications
ClearAll(g, h)
g(0) = 0
g(n_) := g(n - 1)
T g(3000) == 0

ClearAll(n,i,m,g,h,a)
ClearTemporary()

#### Throw, Catch

T Catch(a) == a
T Catch(Throw(a)) == a
T Catch(Do( Throw(z), [i,10])) == z
T Catch(For(i=1, i<20, i += 1, If(i>3, Throw(i)))) == 4
T Catch((a;b;Throw(c);d)) == c

ClearAll(a,b,c,z,f,i)

f(x_):=(If((x > 3),Throw(z),x, "thirdbranch"))

T Catch(Nest(f,4,5)) == z
T Catch(Nest(f,3,5)) == 3
T Catch(NestList(f,3,5)) == [3,3,3,3,3,3]
T Catch(NestList(f,4,5)) == z

T Catch(Throw(x,u),u) == x
T Catch(Catch(Throw(x,u)),u) == x
T Catch(Catch(Throw(x,u),v),u) == x
T Catch(Throw(x,g(1)),g(_)) == x

# A Throw anywhere in the evaluation is caught, not only directly in the body of Catch.
T Catch(Map(x -> If(x == 2, Throw(x), x), [1,2,3])) == 2
T Catch(Table(If(i == 2, Throw(i), i), [i, 5])) == 2
T Catch(Plus(Throw(3), 4)) == 3
T Catch(Sum(If(i == 2, Throw(i), i), [i, 1, 5])) == 2
T Head(i) == Symbol
T Catch(Throw(x) + Throw(y)) == x
T Catch(Catch(Throw(y), u) + 1) == y

# After a Throw, the remaining arguments are not evaluated.
 n = 0
T Catch(f(Throw(1), n = 5)) == 1
T n == 0
p := (n += 1)
T Catch(Throw(a) + p) == a
T n == 0

# Expressions evaluated while a Throw unwinds are not cached as evaluated.
g(x_) := If(x == 1, Throw(x), x^2)
T Catch(Map(g, [2, 1, 3])) == 1
T Map(g, [2, 3]) == [4, 9]
T Catch(g(1)) == 1
T g(2) == 4
 n = 0
T Catch(Throw(p)) == 1
T p == 2

# Matching the tag can evaluate a test.
T Catch(Catch(Throw(x, 3), _`EvenQ`), _Integer) == x
T Catch(Catch(Throw(x, 4), _`EvenQ`), _Integer) == x
# A Throw while evaluating the lhs of Set stores nothing.
T Catch(gs(Throw(1)) = 3) == 1
T Length(DownValues(gs)) == 0
 lst = [1, 2, 3]
T Catch(lst[Throw(1)] = 5) == 1
T lst == [1, 2, 3]
ClearAll(g, gs, p, n, lst)


ClearAll(f,x,z,u)
ClearTemporary()

# Reap and Sow
T Reap(Sow(1)) == [1, [[1]]]
T Reap((Sow(1, a); Sow(2, b); Sow(3, a); 4)) == [4, [[1, 3], [2]]]
T Reap((Sow(1, a); Sow(2, b); Sow(3, a); 4), a) == [4, [[1, 3]]]
T Reap(Reap((Sow(1, a); Sow(2, b); 4), a), _) == [[4, [[1]]], [[2]]]
T Reap((Sow(1, [a, b]); 0), _, List) == [0, [[a, [1]], [b, [1]]]]
T Reap(x) == [x, []]
T Sow(5) == 5
T Catch(Reap((Sow(1); Throw(2)))) == 2
T Reap(Sow(7)) == [7, [[7]]]
ClearAll(a, b, x)

### Switch

T Switch(-0.5, _`Negative`, -1, _`NonNegative`, 1) == -1
T Switch(0.5, _`Negative`, -1, _`NonNegative`, 1) == 1
T Switch(3, 1, a, 3, b) == b
T Head(Switch(4, 1, a, 3, b)) == Switch
ClearAll(a, b)
n = 0
T Switch(2 + 2, 4, Increment(n), _, Increment(n)) == 0 && n == 1
ClearAll(n)

### Which

ClearAll(x, y)
T Which(False, 1, True, 2) == 2
T Which(1 == 2, a, 1 == 1, b) == b
T Which(False, 1) == Null
T Which(False, 1, x, 2, True, 3) == Which(x, 2, True, 3)
y = 0
Which(True, y = 1, True, y = 2)
T y == 1
ClearAll(y)
