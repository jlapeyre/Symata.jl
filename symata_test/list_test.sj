Apply(ClearAll,UserSyms())

### Union

## TODO: sorting
T Head(Union(a)) == Union
T Union([1,1]) == [1]
T Union(Range(10)) == Range(10)
T Union(Range(10),Range(10)) == Range(10)
T Union([a,b,c],[a],[c,d,e]) == [a,b,c,d,e]
T Union(f(a, b), f(c, a), f(b, b, a)) == f(a,b,c)

### Intersection

T Head(Intersection(a)) == Intersection
T Intersection([1,1]) == [1]
T Intersection(Range(10)) == Range(10)
T Intersection(Range(10),Range(10)) == Range(10)
T Intersection([a,b,c],[a],[c,d,e]) == []
T Intersection(f(a, b), f(c, a), f(b, b, a)) == f(a)

### Complement

T Head(Complement(a)) == Complement
T Complement(Range(10), [3], [4,6]) == [1,2,5,7,8,9,10]
T Complement(Range(10), f(3), [4,6]) == [1,2,5,7,8,9,10]
T Complement(Apply(f, Range(10)), f(3), [4,6]) == f(1,2,5,7,8,9,10)

### Accumulate

T Accumulate([a,b,c]) == [a,a + b,a + b + c]

### Array

ClearAll(f,g,b,a)

T Array(f,3) == [f(1),f(2),f(3)]

g = J( x -> mplus(x^2 , :a))
T Array(g,3) == [1 + a,4 + a,9 + a]

## We have reenabled + from within julia. But, + is an unexported Symata methods
g = J( x -> x^2 + :a )
T Array(g,3) == [1 + a,4 + a,9 + a]

b = 3
g = J( x -> mplus(x^2, :b))
T Array(g,3) == [4,7,12]
T Array(a,[2,3]) == [[a(1,1),a(1,2),a(1,3)],[a(2,1),a(2,2),a(2,3)]]

f = Compile([x,y], x^2 + 2*y)
Array(f, [3,4]) == [[3,5,7,9],[6,8,10,12],[11,13,15,17]]

T Array( J( x -> x^2 ), 5) == [1,4,9,16,25]
T Array(a, 5, 0) == [a(0),a(1),a(2),a(3),a(4)]
T Array(a, 5, [0,1])  == [a(0),a(1/4),a(1/2),a(3/4),a(1)]
T Array(J((x,y)->0),[2,2]) == [[0,0],[0,0]]

ClearAll(f)

T Array(f, [3,3], [-3,0])  == [[f((-3),0),f((-3),1),f((-3),2)],[f((-2),0),f((-2),1),f((-2),2)],[f((-1),0),f((-1),1),f((-1),2)]]
T Array(f, [2,2,2], [-2,2,-2]) == [[[f((-2),2,-2),f((-2),2,-1)],[f((-2),3,-2),f((-2),3,-1)]],[[f((-1),2,-2),f((-1),2,-1)],[f((-1),3,-2),f((-1),3,-1)]]]

T Array(f, [2,2], [[-1/2,1/2], [-1/2,1/2]]) == [[f(-1/2,-1/2),f(-1/2,1/2)],[f(1/2,-1/2),f(1/2,1/2)]]
T Array(f, [2,3], [[0,1], [0,1]]) == [[f(0,0),f(0,1/2),f(0,1)],[f(1,0),f(1,1/2),f(1,1)]]
T Array(f, [2,2], 0) == [[f(0,0),f(0,1)],[f(1,0),f(1,1)]]
T Array(f, 0) == []
# f is applied to each index, not once to symbolic indices
n = 0
T Array(x -> Increment(n), [3]) == [0,1,2]
T Array(Function(Increment(n)), [2, 2]) == [[3,4],[5,6]]
ClearAll(n)

ClearAll(f,g,b)

### First

T First([1,2,3]) == 1
T First(f(a,b,c)) == a

### Join

T Join([1,2,3],[4,5,6]) == [1,2,3,4,5,6]
T Head(Join(f(1,2,3),[4,5,6])) == Join
T Join(f(1,2,3),f(4,5,6)) == f(1,2,3,4,5,6)

### Last

T Last([a,b,c]) == c
T Last(f(a,b,c)) == c
n = 1
T Last([x],Increment(n)) == x
T n == 1
T Last([],Increment(n)) == 1
T n == 2

### Most

T Most(Range(5)) == [1,2,3,4]

### Rest

T Rest([1]) == []
T Rest([1,2,3]) == [2,3]
T Rest(f(a,b,c)) == f(b,c)

### Flatten

T  Flatten( [ [a, b], [c, [d], e], [f, [g, h]]] , 1) == [a,b,c,[d],e,f,[g,h]]
T  Flatten( [ [a, b], [c, [d], e], [f, [g, h]]] , 2) == [a,b,c,d,e,f,g,h]
T Flatten(f(1,2,3,f(4,5,f(f(6)))), 1 ) == f(1,2,3,4,5,f(f(6)))
T Flatten(f(1,2,3,f(4,5,f(f(6)))), 2 ) == f(1,2,3,4,5,f(6))
T Flatten(f(1,2,3,f(4,5,f(f(6)))), 3 ) == f(1,2,3,4,5,6)
T Flatten(f(1,2,3,f(4,5,f(f(6))))) == f(1,2,3,4,5,6)
T Flatten(f(1,2,3,f(4,5,f(f(6)))), Infinity) == f(1,2,3,4,5,6)
T Flatten(f(g(u, v), f(x, y)), Infinity, g) == f(u,v,f(x,y))
T Flatten(f(g(u, v), f(x, y)), Infinity, f) == f((g(u,v)),x,y)

ex = Range(5)
T Flatten([ex,x,ex,x]) == [1,2,3,4,5,x,1,2,3,4,5,x]

### FlattenAt

ex = [[1,2],[3,4], [a,b,c,[d,1]]]
T FlattenAt(ex,1) == [1,2,[3,4],[a,b,c,[d,1]]]
T FlattenAt(ex,[[1],[2]]) == [1,2,3,4,[a,b,c,[d,1]]]
T FlattenAt(ex,3) == [[1,2],[3,4],a,b,c,d,1]
T FlattenAt(ex,[3,4]) == [[1,2],[3,4],[a,b,c,d,1]]
T FlattenAt(ex,[3,3]) == ex
## FIXME: New bug, or regression ? Need to run this twice in order to evaluate.
## Present at commit cfbe9f80cc09571b94014c89f52c06c023a80054
#   FlattenAt([[1],[3,4]])(ex) == [1,2,[3,4],[a,b,c,d,1]]
# T FlattenAt([[1],[3,4]])(ex) == [1,2,[3,4],[a,b,c,d,1]]
T ex == [[1,2],[3,4], [a,b,c,[d,1]]]
T Table(FlattenAt(f([a],[b],[c],[d]),i), [i,4]) == [f(a,[b],[c],[d]),f([a],b,[c],[d]),f([a],[b],c,[d]),f([a],[b],[c],d)]

ClearAll(a,b,c,d,e,f,g,h,x,ex,n)

### Fold

T Fold(f,x,[a,b,c]) == f((f((f(x,a)),b)),c)
T Fold(f,[a,b,c]) == f((f(a,b)),c)
T Fold(f,p(a,b,c)) == f((f(a,b)),c)
T Fold(Plus,0,Range(10^3)) == 500500
T Apply(Plus,Range(10^3))  == 500500

### FoldList

T FoldList(f,x,[a,b,c]) == [x,f(x,a),f((f(x,a)),b),f((f((f(x,a)),b)),c)]
T FoldList(f,[a,b,c]) == [a,f(a,b),f((f(a,b)),c)]
T FoldList(f,x, p(a,b,c)) == p(x,f(x,a),f((f(x,a)),b),f((f((f(x,a)),b)),c))

ClearAll(a,b,c,f,x,p)

### Nest

T Nest(f,x,0) == x
T Nest(f,x,1) == f(x)
T Nest(f,x,3) == f(f(f(x)))
T Nest(J( x -> mplus(x, 1)), x,100) == 100 + x
T Chop(Nest( J( x -> (x + 2/x)/2 ), 1.0, 5) - Sqrt(2.0)) == 0

ClearAll(f,x)

### NestList

T NestList(f,x,0) == [x]
T NestList(f,x,1) ==  [x,f(x)]
T NestList(f,x,3) == [x,f(x),f(f(x)),f(f(f(x)))]

### NestWhile

T NestWhile(Log,100, Function(xx, N(xx)>0)) == Log(Log(Log(Log(100))))
T NestWhile( x -> x/2 , 123456, EvenQ) == 1929

### NestWhileList

T NestWhileList( x -> x/2 , 123456, EvenQ) == [123456,61728,30864,15432,7716,3858,1929]
T NestWhileList(Log, 100, x -> N(x) > 0) == [100,Log(100),Log(Log(100)),Log(Log(Log(100))),Log(Log(Log(Log(100))))]
T [res = NestWhileList( y -> Mod(2*y, 19) , 2, x -> x != 1 ), Length(res)] == [[2,4,8,16,13,7,14,9,18,17,15,11,3,6,12,5,10,1],18]

# The test is applied to expr first
T NestWhile(x -> x + 1, 1, EvenQ) == 1
T NestWhileList(x -> x + 1, 1, EvenQ) == [1]
T NextPrime(7) == 11
# m most recent results, All, [mmin, m]
T NestWhileList(x -> x + 1, 0, (a, b) -> a + b < 10, 2) == [0,1,2,3,4,5,6]
T NestWhile(x -> x + 1, 0, (a, b) -> a + b < 10, 2) == 6
T NestWhileList(x -> x + 1, 0, Function(Length([SlotSequence()]) < 4), All) == [0,1,2,3]
T NestWhileList(x -> x + 1, 0, Function(Length([SlotSequence()]) < 2), [1, 2]) == [0,1]
T NestWhileList(x -> x + 1, 0, Function(Plus(SlotSequence()) < 10), [1, 3]) == [0,1,2,3,4,5]
# max, and n more (or fewer) applications
T NestWhileList(x -> x + 1, 0, x -> True, 1, 5) == [0,1,2,3,4,5]
T NestWhileList(x -> x + 1, 0, x -> x < 3, 1, Infinity, 2) == [0,1,2,3,4,5]
T NestWhileList(x -> x + 1, 0, x -> x < 3, 1, Infinity, -2) == [0,1]
T FixedPoint(x -> x/2, 100, 3) == 25/2
T FixedPointList(x -> Floor(x/2), 100) == [100,50,25,12,6,3,1,0,0]
T FixedPointList(x -> Floor(x/2), 100, 3) == [100,50,25,12]
T FixedPointList(x -> Floor(x/2), 100, 0) == [100]
T Abs(Cos(FixedPoint(Cos, 1.0)) - FixedPoint(Cos, 1.0)) < 10^(-12)
fpl = FixedPointList(x -> (x + 3/x)/2, 5.0)
T Length(fpl) < 12
T Abs(fpl[-1]^2 - 3) < 10^(-14)
T fpl[-1] === fpl[-2]
ClearAll(fpl)
T Length(FixedPointList(x -> (x + 2/x)/2, 1.0, SameTest => ((u, v) -> Abs(u - v) < 10^(-4)))) == 5
T Length(FixedPointList(x -> (x + 2/x)/2, 1.0, 2, SameTest => ((u, v) -> Abs(u - v) < 10^(-4)))) == 3
T NestWhile(x -> x + 1, 0, x -> x < 3, 1, Infinity, 2) == 5
T NestWhile(x -> x + 1, 0, x -> x < 3, 1, Infinity, -2) == 1
T Catch(NestWhile(x -> If(x > 5, Throw(x), x + 1), 0, x -> True)) == 6
T Head(NestWhile(x -> x + 1, 0, x -> x < 3, -1)) == NestWhile

ClearAll(f,x)

### Range

T  Range(0) == []
T  Range(-2) == []
T  Range(1, 5, -1) == []
T  Range(5, 1, 2) == []
T  Table(i, [i, 1, 5, -1]) == []
T  Range(1) == [1]
T  Range(3) == [1,2,3]
T  Range(2,4) == [2,3,4]
T  Range(2,12,3) == [2,5,8,11]
T  Range(5,1,-1) == [5,4,3,2,1]
T  Range(5,1,-2) == [5,3,1]
T  Range(3.0) == [1.0,2.0,3.0]
T  Range(100,102.1) == [100,101,102]  # Mma returns integers, as well.

T  Range(3.0,1,-.5) == [3.0,2.5,2.0,1.5,1.0]
T  Abs(Apply(Plus, Range(1,2,.2) -[1,1.2,1.4,1.6,1.8,2.0])) < 1e-15

T  Range(x, x + 4,1) == [x,1 + x,2 + x,3 + x,4 + x]

# Not putting paren around argument to T causes gensym to appear
# in UserSyms(). No idea why
T (m = Range(x, x + 5) == [x,1 + x,2 + x,3 + x,4 + x,5 + x])

# T  Syms(m) == [x]  FIXME
T  Range(x+y, x + y  + 4) == [x + y,1 + x + y,2 + x + y,3 + x + y,4 + x + y]

# T  Range(5,1)  FIXME, do something or graceful error
T  Range(5+x,x,-1) == [5 + x,4 + x,3 + x,2 + x,1 + x,x]

# For some reason, this, but not the examples above, triggered a bug.
T Map(Function(x,Range(x+1,2*x)), Range(4)) == [[2],[3,4],[4,5,6],[5,6,7,8]]

## FIXME: Mma can do this
# Range(0,10,Pi)

## FIXME: can't do this
## Range[a, b, (b - a)/4]

ClearAll(x,y,a,b,c,d,m,p,z,f,j)

### ConstantArray

a = ConstantArray(1+d^2,3)
a[2,2,2] = 3
T a[2] == 1 + d^3
T a[1] == 1 + d^2
T a[3] == 1 + d^2

T ConstantArray(0,[2,3,4]) == Array(x -> 0,[2,3,4])
T ConstantArray(c,[2,3,4]) == Array(x -> c,[2,3,4])
T ConstantArray(1+d^2,[2,3,4]) == Array(x -> 1+d^2,[2,3,4])
T Head(ConstantArray(0,[a,b])) == ConstantArray

ClearAll(a,d,i)

### Map

a = J( [1,2,3] )
f = J( x -> x^2 )
T Map(f,a) == [1,4,9]

T Map(g)([1,a,"cat"]) == [g(1),g(a),g("cat")]
T Map(EvenQ)(Range(4)) == [False,True,False,True]

## fix bug because Sqrt had no rule (only translated on input)
T Map(Sqrt,[4]) == [2]

ClearAll(f,a,b,c,d,e)

T Map(f,[a,b,c,d,e]) == [f(a),f(b),f(c),f(d),f(e)]
T Function(x,x^2) % [1,2,3,4] == [1,4,9,16]
T Map(f, [[a,b],[c,d]])  == [f([a,b]),f([c,d])]
T Map(f, [[a,b],[c,d]],[2]) == [[f(a),f(b)],[f(c),f(d)]]
T Map(f,[[a,b],[c,d]],2) == [f([f(a),f(b)]),f([f(c),f(d)])]
T Map(f)([a,b,c,d,e]) == [f(a),f(b),f(c),f(d),f(e)]
ex = [[[[[a]]]]]
T Map(f,ex) == [f([[[[a]]]])]
T Map(f,ex,2) == [f([f([[[a]]])])]
T Map(f,ex,[2]) == [[f([[[a]]])]]
T Map(f,ex,[0,2]) == f([f([f([[[a]]])])])
T Map(f,ex,3) == [f([f([f([[a]])])])]
T Map(f,ex,Infinity) == [f([f([f([f([f(a)])])])])]
T Map(f,ex,[0,Infinity]) == f([f([f([f([f([f(a)])])])])])
T Map(f,ex,-1) == [f([f([f([f([f(a)])])])])]
T Map(f,ex,-2) == [f([f([f([f([a])])])])]
T Map(f,ex,-3) == [f([f([f([[a]])])])]
T Map(f,ex,[2,-3]) == [[f([f([[a]])])]]
T Map(f, h0(h1(h2(h3(h4(a))))), [2, -3]) == h0(h1(f(h2(f(h3(h4(a)))))))
T Map(f, a + b + c + d) == f(a) + f(b) + f(c) + f(d)
T Map(f, x^2 + y^2, 2) == f(f(x)^f(2)) + f(f(y)^f(2))

ClearAll(a, b, c, d, e, f, x, y, ex)

###

T MapAt(f, [a, b, c, d], 2) == [a, f(b), c, d]
T MapAt(f, [a, b, c, d], [[1], [4]]) == [f(a), b, c, f(d)]
T MapAt(f, [[a, b, c], [d, e]], [2, 1]) == [[a, b, c], [f(d), e]]
# FIXME: returns unevaluated
# T MapAt(f, [[a, b, c], [d, e]], [All, 2]) == [[a, f(b), c], [d, f(e)]]

# FIXME: Mysterious failure, only on the first time through this file.
# The LHS returns unevaluated the first time through
# T MapAt(f, 1)([a, b, c, d]) == [f(a), b, c, d]

# This works, including first time through, but only in cli
# mapat = MapAt(f, 1)
# T mapat([a, b, c, d]) == [f(a), b, c, d]

T MapAt(f, a + b + c + d, 2) == a + c + d + f(b)
T MapAt(f, x^2 + y^2, [[1, 1], [2, 1]]) == f(x)^2 + f(y)^2

# TODO: what is syntax for Function with no argument ?
T MapAt(Function(zz, x), [[a, b, c], [d, e, f]], [2, 1]) == [[a,b,c],[x,e,f]]

### Apply

  ClearAll(t)
  t = Range(10)
  Apply(Plus, t)
T t == Range(10)
  ClearAll(t)

### Nothing

T Nothing() == Nothing
T Nothing(a,b) == Nothing
T Nothing(1,[3,4]) == Nothing
T [Nothing] == []
T [1,Nothing] == [1]
T [a,Nothing,b,Nothing,Nothing,c] == [a,b,c]
T Length(f(a,Nothing,b)) == 3

# Hold prevents removal of Nothing
ex = Hold([Nothing,1,2])
T ex[1,3] == 2

T  ReplaceAll([a,b,c,d], c => Nothing) == [a,b,d]

T [[ a, b, Nothing], [c, d, Nothing]] == [[a,b],[c,d]]

T ReplaceAll( Range(20) ,  _`PrimeQ` => Nothing) == [1,4,6,8,9,10,12,14,15,16,18,20]

ClearAll(a,b,c,d,f,ex)

### Riffle

T Riffle([1,2,3],x) == [1,x,2,x,3,x]
T Riffle([1,2,3],[a,b,c]) == [1,a,2,b,3,c]
T Riffle([1,2,3],[a,b,c,d]) == [1,a,2,b,3,c]

### Subdivide

T Subdivide(5) == [0,1/5,2/5,3/5,4/5,1]
T Subdivide(2,5) == [0,2/5,4/5,6/5,8/5,2]
T Subdivide(1,2,5) == [1,6/5,7/5,8/5,9/5,2]


### Take

ClearAll(a,b,c,d,e,f,expr)

expr = a + b + c + d + e + f

T Take(expr,1) == a
T Take(expr,2) == a + b
T Take(expr,3) == a + b + c
T Take(expr,None) == 0
T Take(expr,All) == expr
T Take(expr,-1) == f
T Take(expr,-2) == e + f
T Take(expr,[2,4]) == b + c + d
T Take(expr,[1,6,2]) == a + c + e
T Take(Range(3), UpTo(4)) == Range(3)
T Take(Range(10), [-1,1,-1]) == Reverse(Range(10))
T Args(Reverse(a+b+c)) == [a,b,c]
expr = Array(f,[3,3,3])
Take(r,[2],[2],[2]) == [[[f(2,2,2)]]]

### Drop

T Drop(Range(10),5) == Range(6,10)
T Drop(Range(10),-1) == Range(9)
T Drop(Range(10),1) == Range(2,10)
T Drop(Range(10),10) == []
T Drop(Range(10),-10) == []
T Drop(Range(10),11) == []   # Mma gives an error here
T Drop(Range(10),UpTo(11)) == []
T Drop(Range(10),[3,6]) == [1,2,7,8,9,10]

# FIXME: overflow error
## Drop({a, b, c, d, e, f, g, h}, {2, -4, 2})

T TakeDrop(Range(10),[3,6]) == [Take(Range(10),[3,6]), Drop(Range(10),[3,6])]


T Split([a,a, b,b,b,b,c,c,c,c]) == [[a,a],[b,b,b,b],[c,c,c,c]]

### Partition

ClearAll(a,b,c,d,e,f,expr,unflatten,lst,ftest)

# Convert a flat list into an array with dimensions d = [n1,n2,...]
ftest(x_) :=  IntegerQ(x) && Positive(x)
unflatten(e_, [d__`ftest`]) :=  Condition(
           Fold(Partition, e,
             Take([d], [-1, 2, -1])), (Length(e) == Times(d)) == True)
lst = [a,b,c,d,e,f]

# Note: Length(e) == Times(d) fails if BigIntInput(True)
# FIXME: d__`ftest` does not correctly apply the test
T unflatten(lst , [2,3])  == [[a,b,c],[d,e,f]]
T unflatten(lst , [3,2])  == [[a,b],[c,d],[e,f]]
T Head(unflatten(lst , [3,3])) == unflatten
T Dimensions(unflatten(Range(Apply(Times,[8,9,10])), [8,9,10])) == [8,9,10]
T ListCorrelate([x,y], Range(10)) == [x + 2y,2x + 3y,3x + 4y,4x + 5y,5x + 6y,6x + 7y,7x + 8y,8x + 9y,9x + 10y]
T ListConvolve([x,y], Range(10)) == [2x + y,3x + 2y,4x + 3y,5x + 4y,6x + 5y,7x + 6y,8x + 7y,9x + 8y,10x + 9y]

### ComposeList

T ComposeList([f,g,h],x) == [h(x),g(h(x)),f(g(h(x)))]

### Thread

T Thread(f([a, b, c], x)) == [f(a,x),f(b,x),f(c,x)]
T Thread(f([a, b, c], [x, y, z])) == [f(a,x),f(b,y),f(c,z)]
T Thread([a, b, c] == [x, y, z]) == [a == x,b == y,c == z]
T Thread(Log(x == y), Equal) == (Log(x) == Log(y))
T Thread(f([a, b], [r, s], [u, v], [x, y]), List) == [f(a,r,u,x),f(b,s,v,y)]
T Thread(f([a, b], [r, s], [u, v], [x, y]), List, All) == [f(a,r,u,x),f(b,s,v,y)]
T Thread(f([a, b], [r, s], [u, v], [x, y]), List, None) == f(([a,b]),([r,s]),([u,v]),[x,y])
T Thread(f([a, b], [r, s], [u, v], [x, y]), List, 2) == [f(a,r,([u,v]),[x,y]),f(b,s,([u,v]),[x,y])]
T Thread(f([a, b], [r, s], [u, v], [x, y]), List, -2) == [f(a,r,u,[x,y]),f(b,s,v,[x,y])]
T Thread(f([a, b], [r, s], [u, v], [x, y]), List, [2]) == [f(([a,b]),r,([u,v]),[x,y]),f(([a,b]),s,([u,v]),[x,y])]
T Thread(f([a, b], [r, s], [u, v], [x, y]), List, [2, 4]) == [f(([a,b]),r,u,x),f(([a,b]),s,v,y)]
T Thread(f([a, b], [r, s], [u, v], [x, y]), List, [1, -1, 2]) == [f(a,([r,s]),u,[x,y]),f(b,([r,s]),v,[x,y])]
T Thread(f([a, b], [c, d])) == [f(a,c),f(b,d)]
T Thread(f([a, b], [c, d]), List) == [f(a,c),f(b,d)]
T Thread(f(a + b, c + d)) == f((a + b),c + d)
T Thread(f(a + b, c + d), Plus) == f(a,c) + f(b,d)
T Thread(f([a, b, c], h, [x, y, z])) == [f(a,h,x),f(b,h,y),f(c,h,z)]
T Thread([a, b, c] => [1, 2, 3]) == [a => 1,b => 2,c => 3]
T Thread([[a, b, c], [x, y, z]])  == Transpose([[a, b, c], [x, y, z]])
T Thread(Unevaluated(D([x, x * y, x * z], [x, y, z]))) == [1,x,x]

### MapThread

T MapThread(D, [[x, x * y, x * z], [x, y, z]]) == [1,x,x]

Apply(ClearAll, UserSyms())

#### Sort

# Same order for symbols as in Plus
T Sort([b,B,a,A]) == [a,A,b,B]
T Apply(List, a + A + b + B) == Sort([b,B,a,A])
T Sort([3,1,2.5,1//2]) == [1//2,1,2.5,3]
T Sort([[2,1],[1,2],[1]]) == [[1],[1,2],[2,1]]
T Sort([y, x^2, x]) == [x,x^2,y]

# Split with a test (the test was ignored)
T Split([3, 0, 3, 1, 0], Function([x, y], x != 0)) == [[3, 0], [3, 1, 0]]
T Split([1, 2, 5, 6, 7, 9], Function([x, y], y == x + 1)) == [[1, 2], [5, 6, 7], [9]]
# Union, Intersection, Complement sort their result
T Union([c, a, b, a]) == [a, b, c]
T Intersection([c, b, a], [b, c]) == [b, c]
T Complement([c, a, b, d], [b]) == [a, c, d]
# Sort with an ordering function
T Sort([3, 1, 2], Greater) == [3, 2, 1]
T Sort([3, 1, 2, 1], LessEqual) == [1, 1, 2, 3]
T Sort([[a, 2], [b, 1], [c, 3]], Function([u, v], u[2] < v[2])) == [[b, 1], [a, 2], [c, 3]]
ClearAll(x, y, a, b, c, d, u, v)

# MemberQ
T MemberQ([4, 6, 7], _`PrimeQ`)
T ! MemberQ([4, 6, 8], _`PrimeQ`)
T [MemberQ([[1], [1, 2]], _Integer), MemberQ([[1], [1, 2]], _List)] == [False, True]
T [MemberQ([[1], [1, 2]], _Integer, [2]), MemberQ([[1], [1, 2]], _List, [2])] == [True, False]
T [MemberQ([[1], [1, 2]], _Integer, 2), MemberQ([[1], [1, 2]], _List, 2)] == [True, True]
T ! MemberQ(x, x)
T MemberQ(_`PrimeQ`)([4, 5])
# Cases with a maximum count; DeleteCases with a level specification
T Cases([1, 2, 3, 4, 5, 6], _`EvenQ`, 1, 2) == [2, 4]
T Cases([1, 2, 3, 4, 5, 6], x_`EvenQ` :> g(x), 1, 2) == [g(2), g(4)]
T DeleteCases([[3, 0], [3, 1, 0], [0]], 0, [2]) == [[3], [3, 1], []]
T DeleteCases([[0], 0, 1], 0, 2) == [[], 1]
T DeleteCases(f(g(0), 0), 0, Infinity) == f(g())
# FromDigits, RealDigits
T FromDigits([1, 0, 0], 2) == 4
T FromDigits([1, 2, 3]) == 123
T FromDigits(Table(9, [30])) == 10^30 - 1
T FromDigits("ff", 16) == 255
T Head(FromDigits([a, 1])) == FromDigits
T RealDigits(123) == [[1, 2, 3], 3]
T RealDigits(0.0125) == [[1, 2, 5], -1]
T RealDigits(-3.25) == [[3, 2, 5], 1]
T RealDigits(1.5e20) == [[1, 5], 21]
T Take(RealDigits(N(Pi, 30))[1], 10) == [3, 1, 4, 1, 5, 9, 2, 6, 5, 3]
ClearAll(a, f, g, x)

# Transpose exchanges the first two levels, whatever the elements are
T Transpose([[[1, 2], [3, 4]], [[5, 6], [7, 8]]]) == [[[1, 2], [5, 6]], [[3, 4], [7, 8]]]
T Transpose([[[1, 5, 9], [1, 6, 9]], [[4], [41]]]) == [[[1, 5, 9], [4]], [[1, 6, 9], [41]]]
# Take out of range is left unevaluated (was a Julia BoundsError)
T Head(Take([1], 2)) == Take

# Pick
T Pick([a, b, c], [True, False, True]) == [a, c]
T Pick([a, b, c], [1, 2, 3], _`OddQ`) == [a, c]
T Head(Pick([a, b], [True])) == Pick
ClearAll(a, b, c)

# Append, Prepend, AppendTo, PrependTo
ClearAll(q, r, f, a, b, c, g)
T Append([], 1) == [1]
T Append(f(a), b) == f(a, b)
T Prepend([1], 0) == [0, 1]
q = [0]
T AppendTo(q, 1) == [0, 1]
T PrependTo(q, -1) == [-1, 0, 1]
T q == [-1, 0, 1]
T Module([r = []], (Map(x -> AppendTo(r, x^2), [1, 2]); r)) == [1, 4]
# Subsets
T Subsets([a, b, c]) == [[], [a], [b], [c], [a, b], [a, c], [b, c], [a, b, c]]
T Subsets([a, b, c], 1) == [[], [a], [b], [c]]
T Subsets([a, b, c], [2]) == [[a, b], [a, c], [b, c]]
T Subsets([a, b, c], [2, 3]) == [[a, b], [a, c], [b, c], [a, b, c]]
# Map on an atom; Map at a level evaluates the results
T Map(f, a) == a
T Map(Sort, [[[3, 1], [2, 1]]], [2]) == [[[1, 3], [1, 2]]]
# MapAt
T MapAt(f, [a, b, c], -1) == [a, b, f(c)]
T MapAt(f, [a, b, c], [[1], [3]]) == [f(a), b, f(c)]
T MapAt(g, Range(5), [[1], [2], [4], [2], [4], [4]]) == [g(1), g(g(2)), 3, g(g(g(4))), 5]
T MapAt(f, [[1, 2], 3], [[1], [1, 2]]) == [f([1, f(2)]), 3]
T MapAt(f, [2])([a, b]) == [a, f(b)]
T Head(MapAt(f, [a, b], [2, 3])) == MapAt
ClearAll(q, r, f, a, b, c, g)

# MapIndexed, MapAll, Scan, Tally, Dispatch
ClearAll(f, g, a, b, s, c, x)
T MapIndexed(f, [a, b]) == [f(a, [1]), f(b, [2])]
T MapIndexed((u, p) -> p, [[0, 0], [0, 0]], [2]) == [[[1, 1], [1, 2]], [[2, 1], [2, 2]]]
T MapIndexed(f, a) == a
T MapAll(f, [[1, 2], 3]) == f([f([f(1), f(2)]), f(3)])
T Scan(x -> x^2, Range(3)) == Null
s = 0
Scan(x -> (s += x), Range(4))
T s == 10
T Module([t = 0], Scan(x -> If(x <= 3, t += x, Return(t)), Range(10))) == 6
s = []
Scan(x -> AppendTo(s, x), [[1, 2], 3], Infinity)
T s == [1, 2, [1, 2], 3]
T Tally([a, b, a, 1, 1.0]) == [[a, 2], [b, 1], [1, 1], [1.0, 1]]
T ([1, 2] ./ Dispatch([1 => a])) == [a, 2]
# Replace at levels works bottom-up
T Replace([[[], a], b], [x_, y_] => [x, y^2], [0, Infinity]) == [[[], a^2], b^2]
T Replace(a, [b => 1, a => 2]) == 2
# Assignment operators on parts
c = [0, 0]
c[2] += 1
T c == [0, 1]
T Increment(c[1]) == 0
T c == [1, 1]
c[1] *= 5
T c == [5, 1]
# Det
T Det([[1, 2], [3, 4]]) == -2
T Det([[x^2, x^3, x^4], [x^3, x^4, x^5], [x^4, x^5, x^6]]) == 0
ClearAll(f, g, a, b, s, c, x)

# Part with All, lists of indices, spans
ClearAll(m, f, g, h, x, a, b)
m = [[1, 2, 3], [4, 5, 6]]
T m[All, 2] == [2, 5]
T m[[2, 1], [1, 3]] == [[4, 6], [1, 3]]
T m[1:2, 1] == [1, 4]
T m[[2, 1]] == [[4, 5, 6], [1, 2, 3]]
T Part([[[1, 2]], [[3, 4]]], All, All, 2) == [[2], [4]]
ClearAll(m)
# Apply at levels
T Apply(f, [[1, 2], [3]], 1) == [f(1, 2), f(3)]
T Apply(f, [[1, 2], [3]], [1]) == [f(1, 2), f(3)]
T Apply(Times, [[2, 3], [4, 5]], 1) == [6, 20]
T Apply(f, g(h(a), b), [0, 1]) == f(f(a), b)
T Apply(f, a, 1) == a
# Subtract, RotateLeft, RotateRight
T Subtract(5, 3) == 2
T Subtract(x, 3) == x - 3
T RotateLeft([1, 2, 3]) == [2, 3, 1]
T RotateRight([1, 2, 3, 4], 3) == [2, 3, 4, 1]
# Equal with more than two arguments
T Equal(3, 3, 3)
T Equal(3, 3, 4) == False
T Head(Equal(x, 3, 3)) == Equal
T Equal(x)
# A compound pattern inside Condition, with another definition
ClearAll(mt)
mt(Condition(f_(x__List), Apply(Equal, Map(Length, [x])))) := Apply(f, Transpose([x]), 1)
mt(x_List) := x
T mt(g([1, 2], [3, 4], [5, 6])) == [g(1, 3, 5), g(2, 4, 6)]
T mt([1]) == [1]
ClearAll(mt, f, g, h, x, a, b)

# Inner
ClearAll(f, g, a, b, c, d, x)
T Inner(f, [a, b], [c, d], g) == g(f(a, c), f(b, d))
T Inner(Times, [a, b], [c, d]) == a * c + b * d
T Inner(Times, [[1, 2], [3, 4]], [[5, 6], [7, 8]], Plus) == Dot([[1, 2], [3, 4]], [[5, 6], [7, 8]])
T Inner(Times, [1, 2], [[5, 6], [7, 8]], Plus) == Dot([1, 2], [[5, 6], [7, 8]])
T Dot([1, 2], [[5, 6], [7, 8]]) == [19, 22]
T VectorQ(1) == False
T Inner(Times, [[1, 2], [3, 4]], [5, 6], Plus) == Dot([[1, 2], [3, 4]], [5, 6])
T Inner(Rule, [1, 2], [3, 4], List) == [1 => 3, 2 => 4]
T Head(Inner(f, [a, b], [c], g)) == Inner
# Negative, NonNegative, NonPositive
T Map(NonNegative, [2, 0, -1]) == [True, True, False]
T Map(NonPositive, [2, 0, -1]) == [False, True, True]
T Map(Negative, [2, 0, -1]) == [False, False, True]
T Head(Negative(x)) == Negative
# ReplacePart(expr, new, n)
T ReplacePart([1, 2, 3], a, 2) == [1, a, 3]
# Subtract is Listable
T Subtract([5, 6], [1, 2]) == [4, 4]
T Subtract([5, 6], 1) == [4, 5]
# Sequence in And and Or
T And(True, Sequence(True, True))
T And(True, Sequence(True, False)) == False
T Or(False, Sequence(False, True))
T And(x, Sequence(True, a)) == And(x, a)
ClearAll(f, g, a, b, c, d, x)

# StringTake, StringDrop
T StringTake("abcde", 2) == "ab"
T StringTake("abcdé", -2) == "dé"
T StringTake("abcde", [2]) == "b"
T StringTake("abcde", [2, -2]) == "bcd"
T StringDrop("abcde", 2) == "cde"
T StringDrop("abcde", -2) == "abc"
T StringDrop("abcde", [2]) == "acde"
T Head(StringTake("abc", 5)) == StringTake

# Delete
ClearAll(a, b, c, d, f, g, x, y)
T Delete([a, b, c], 2) == [a, c]
T Delete([a, b, c], -1) == [a, b]
T Delete([[a, b], c], [1, 2]) == [[a], c]
T Delete([a, b, c, d], [[1], [3]]) == [b, d]
T Delete([], []) == []
T Head(Delete([a], 3)) == Delete
# Position with a level and a count
T Position([3, 8, 9, 8], 8, 1, 1) == [[2]]
T Position([1, [1]], 1, [2]) == [[2, 1]]
T Position([1, [1], 1], 1, 1) == [[1], [3]]
# Distribute
T Distribute(f(a + b, c + d)) == f(a, c) + f(a, d) + f(b, c) + f(b, d)
T Distribute(f([a, b], [c, d]), List) == [f(a, c), f(a, d), f(b, c), f(b, d)]
T Distribute(f(a, b)) == f(a, b)
# Expand and the other SymPy simplifiers map over lists
T Expand([(x + 1)^2, x * (x + 1)]) == [1 + 2x + x^2, x + x^2]
# SubValues: definitions for f(a)(b)
ClearAll(g)
g(n_)(x_) := n + x
T g(2)(3) == 5
T Head(g(2)) == g
T Nest(g(1), 0, 3) == 3
ClearAll(g)
# A definition with a Condition goes before the same definition without one
f(x_) := 1
f(x_) := Condition(2, x > 0)
T [f(-1), f(1)] == [1, 2]
ClearAll(f, a, b, c, d, x, y)

### Differences

T Differences([1, 4, 9, 16]) == [3, 5, 7]
T Differences([1, 4, 9, 16], 2) == [2, 2]
T Differences([a, b, c]) == [b - a, c - b]
T Differences([1]) == []
T Differences([[1, 2], [4, 6]]) == [[3, 4]]
ClearAll(a, b, c)

# Range with a float step: imin + k*di, as in Mma (Shifrin p. 59)
T Range(0, 1, 0.1) == [0.0, 0.1, 0.2, 0.30000000000000004, 0.4, 0.5, 0.6000000000000001, 0.7000000000000001, 0.8, 0.9, 1.0]
T Length(Range(0, 0.3, 0.1)) == 4
T Length(Table(i, [i, 0, 0.3, 0.1])) == 4
T Range(1, 2, 1/3) == [1, 4/3, 5/3, 2]
T Range(1, 0, 0.1) == []

# Part assignment with All and lists of indices; Extract with an integer (Shifrin pp. 66, 69)
ClearAll(m, lst, a, b, c, d, e, f, z, p, q)
m = Map(x -> Range(5*x, 5*x + 4), Range(3))
Part(m, All, 2) = [b, c, d]
T m == [[5, b, 7, 8, 9], [10, c, 12, 13, 14], [15, d, 17, 18, 19]]
m[All, 1] = z
T m[All, 1] == [z, z, z]
m[[1, 3], 3] = [p, q]
T m[All, 3] == [p, 12, q]
lst = Range(5)
lst[[2, 4]] = 0
T lst == [1, 0, 3, 0, 5]
T Extract(Range(1, 20, 3), 1) == 1
T Extract(m, -1) == [z, d, q, 18, 19]
# A symbolic index leaves Part unevaluated (was a Julia MethodError)
T Head(lst[x]) == Part
ClearAll(m, lst, a, b, c, d, e, f, z, p, q)

# Ordering, Insert, Union with SameTest (Shifrin pp. 76, 88)
T Ordering([a, d, e, b, g, t, f, d, a, b, f, c]) == [1, 9, 4, 10, 12, 2, 8, 3, 7, 11, 5, 6]
T Ordering([3, 1, 2], 2) == [2, 3]
T Ordering([3, 1, 2], -1) == [1]
T Insert(Range(3, 15, 2), a, 5) == [3, 5, 7, 9, a, 11, 13, 15]
T Insert([1, 2, 3], a, -1) == [1, 2, 3, a]
T Insert([1, 2, 3], a, -2) == [1, 2, a, 3]
T Union([9, 7, 4, 3, 1, 1, 8, 2, 2, 10, 7, 4, 9, 1, 4], SameTest => ((x, y) -> Mod(x - y, 3) == 0)) == [1, 2, 3]

# An out-of-range part assignment warns and changes nothing (was a Julia BoundsError)
ClearAll(lst)
lst = Range(3)
T (lst[5] = 1) == 1
T lst == [1, 2, 3]
ClearAll(lst)

### PadLeft, PadRight

ClearAll(x, f, a, b)
T PadLeft([1, 2, 3], 5) == [0, 0, 1, 2, 3]
T PadLeft([1, 2, 3], 2) == [2, 3]
T PadRight([1, 2, 3], 5, x) == [1, 2, 3, x, x]
T PadRight([1, 2, 3], 2) == [1, 2]
T PadLeft(f(a, b), 4) == f(0, 0, a, b)

### OrderedQ

ClearAll(f, a, b, x)
T OrderedQ([1, 2, 2, 3])
T ! OrderedQ([3, 1])
T OrderedQ(f(a, b))
T ! OrderedQ([b, a])
T OrderedQ([3, 2, 1], Greater)
T OrderedQ([])
T Head(OrderedQ(x)) == OrderedQ
