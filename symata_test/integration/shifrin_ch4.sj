# Examples from L. Shifrin, "Mathematica Programming: An Advanced Introduction" (2008),
# chapter IV, from p. 121 on. Pages 26-121 are in ../shifrin_test.sj.
# Random data in the book is replaced by the values printed there.

# pg 121, Pattern
T [x, 2, Pi, 3/2, 2/5, 4, Sin(y), 8, Cos(z)] ./ (x::(_Integer | _Rational) => Sqrt(x)) ==
    [x, 2^(1/2), Pi, 2^(-1/2)*3^(1/2), 2^(1/2)*5^(-1/2), 2, Sin(y), 2*2^(1/2), Cos(z)]

# pg 122, Optional
T f([a], [a, b], [a, b, c]) ./ [[x_] :> [x + 1], [x__] :> [Plus(x)]] == f([1 + a], [a + b], [a + b + c])
T f([a], [a, b], [a, b, c]) ./ [[x__] :> [Plus(x)], [x_] :> [x + 1]] == f([a], [a + b], [a + b + c])
T f([a], [a, b], [a, b, c]) ./ ([x__, Optional(y_, 1)] :> [x + y]) == f([1 + a], [a + b], [a + b + c])

# pg 122, Repeated
T f(3/5, 4, 5, 2/3) ./ (f(x::Repeated(_Integer | _Rational)) :> [x]) == [3/5, 4, 5, 2/3]
T [[1, 0, 0], [0, 1, 0], [1, 1, 1], [2, 0, 1], [1, 0], [1, 0, 3]] ./ (x::[Repeated(1 | 0)] :> FromDigits(x, 2)) ==
    [4, 2, 7, [2, 0, 1], 2, [1, 0, 3]]

# pg 123, Cases
testlist = [3/2, Pi, 3, 1.4142135, 10, 99.99, 15, 25]
T Cases(testlist, _Integer) == [3, 10, 15, 25]
eps = 0.3
data = [0.558611, 0.087393, 0.699237, 0.393591, 0.815213, 0.251073, 0.756381, 0.383772, 0.24806, 0.721713]
T Cases(data, Condition(x_, x > eps)) == [0.558611, 0.699237, 0.393591, 0.815213, 0.756381, 0.383772, 0.721713]
T Cases(testlist, x_Integer => [x, Mod(x, 5) == 0]) == [[3, False], [10, True], [15, True], [25, True]]
T Cases(testlist, x_Integer :> [x, Mod(x, 5) == 0]) == [[3, False], [10, True], [15, True], [25, True]]

# pg 124
testlist = [-9, -4, 2, 4, -2, -7, 10, -6, -4, 6, -9, 3, -4, -4, 5]
T Cases(testlist, _`Positive`) == [2, 4, 10, 6, 3, 5]
T Cases(testlist, Condition(x_, x > 5)) == [10, 6]
T Cases(testlist, Condition(x_, Mod(x, 3) == 0)) == [-9, -6, 6, -9, 3]

# pg 125
testlist = Table(i + j, [i, 1, 4], [j, 1, 3])
T testlist == [[2, 3, 4], [3, 4, 5], [4, 5, 6], [5, 6, 7]]
T Cases(testlist, x_`EvenQ`) == []
T Cases(testlist, x_`EvenQ`, 2) == [2, 4, 4, 4, 6, 6]
T Cases(testlist, x_`EvenQ`, [2]) == [2, 4, 4, 4, 6, 6]
T Cases(testlist, _List) == testlist
T Cases(testlist, x_List :> found(x)) == [found([2, 3, 4]), found([3, 4, 5]), found([4, 5, 6]), found([5, 6, 7])]
T Cases(testlist, Condition(x_List, UnsameQ(Cases(x, 4), []))) == [[2, 3, 4], [3, 4, 5], [4, 5, 6]]

# pg 126
T Cases(testlist, _List, [2]) == []
testlist = Map(Range, Range(6))
T Cases(testlist, Condition(x_List, OddQ(Count(x, _`OddQ`)))) == [[1], [1, 2], [1, 2, 3, 4, 5], [1, 2, 3, 4, 5, 6]]
T Cases(testlist, Condition(x_List, OddQ(Count(x, _`OddQ`))) :> [Count(x, _`EvenQ`), x]) ==
    [[0, [1]], [1, [1, 2]], [2, [1, 2, 3, 4, 5]], [3, [1, 2, 3, 4, 5, 6]]]

# pg 127
testlist = [94, 27, 84, 57, 40, 12, 20, 76, 35, 47, 51, 62, 14, 71, 16, 87, 20, 29, 52, 46, 56, 20, 42, 18, 94, 71, 73, 86, 54, 99]
T Cases(testlist, _`PrimeQ`, 3) == [47, 71, 29, 71, 73]
T Cases(testlist, _`PrimeQ`, 1, 3) == [47, 71, 29]
ClearAll(a, x, y)
res = Cases(Expand((1 + x)^10 * (1 + y)^10), a_ * x^_`OddQ` * y^_`EvenQ`, Infinity)
T Length(res) == 20
T Count(res, 52920 * x^5 * y^4) == 1
T MemberQ(res, 52920 * x^5 * y^4)

# pg 128, DeleteCases
testlist = Range(15)
T DeleteCases(Range(15), _`OddQ`) == [2, 4, 6, 8, 10, 12, 14]
T testlist == Range(15)
T Length(DeleteCases(Range(100000), Condition(x_, Mod(x, 5) <= 2))) == 40000

# pg 129
testdata = [3, 0, 3, 1, 3, 1, 0, 0, 3, 2, 1, 2, 1, 2, 1, 3, 1, 3, 2, 3]
step1 = Split(testdata, Function([x, y], x != 0))
T step1 == [[3, 0], [3, 1, 3, 1, 0], [0], [3, 2, 1, 2, 1, 2, 1, 3, 1, 3, 2, 3]]
step2 = DeleteCases(step1, 0, [2])
T step2 == [[3], [3, 1, 3, 1], [], [3, 2, 1, 2, 1, 2, 1, 3, 1, 3, 2, 3]]
T DeleteCases(step2, []) == [[3], [3, 1, 3, 1], [3, 2, 1, 2, 1, 2, 1, 3, 1, 3, 2, 3]]
nonzeroSubsequences(x::[__Integer]) := DeleteCases(DeleteCases(Split(x, Function([u, v], u != 0)), 0, [2]), [])
T nonzeroSubsequences(testdata) == [[3], [3, 1, 3, 1], [3, 2, 1, 2, 1, 2, 1, 3, 1, 3, 2, 3]]

# pg 130, MemberQ
T ! MemberQ([4, 6, 8, 9, 10], _`PrimeQ`)
T MemberQ([a, b, c, d, e], a)
testlist = Map(Range, Range(6))
T ! MemberQ(testlist, _Integer)
T MemberQ(testlist, _List)
T [MemberQ(testlist, _Integer, [2]), MemberQ(testlist, _List, [2])] == [True, False]
T [MemberQ(testlist, _Integer, 2), MemberQ(testlist, _List, 2)] == [True, True]

# pg 131
list1 = [30, 13, 12, 15, 12, 1, 23, 26, 25, 26, 20, 5, 13, 30, 26, 12, 8, 6, 21, 6]
list2 = [20, 5, 23, 17, 7, 7, 2, 8, 15, 7, 19, 6, 28, 3, 15, 14, 12, 11, 28, 18]
T Cases(list1, Apply(Alternatives, list2)) == [12, 15, 12, 23, 20, 5, 12, 8, 6, 6]
T Cases(list1, Condition(x_, MemberQ(list2, x))) == [12, 15, 12, 23, 20, 5, 12, 8, 6, 6]

# pg 132, Position
T Position(Range(30), Condition(x_, Mod(x, 3) == 0)) == [[3], [6], [9], [12], [15], [18], [21], [24], [27], [30]]
expr = Expand((1 + x)^10)
T Position(expr, x^_`OddQ`) == [[4, 2], [6, 2], [8, 2], [10, 2]]
T Extract(expr, Position(expr, x^_`OddQ`)) == [x^3, x^5, x^7, x^9]
T Cases(expr, x^_`OddQ`, Infinity) == [x^3, x^5, x^7, x^9]

# pg 133
T Extract(expr, Position(expr, x^_`OddQ`) ./ ([y__Integer, z_Integer] :> [y])) == [120*x^3, 252*x^5, 120*x^7, 10*x^9]

# Count
T Count(Range(30), Condition(x_, Mod(x, 6) == 0)) == 5
chars = Characters("she sells sea shells on the sea shore")
T Count(chars, "s") == 8
alphabet = Union(chars)
freqchars = Table([alphabet[i], Count(chars, alphabet[i])], [i, Length(alphabet)])
T freqchars == [[" ", 7], ["a", 2], ["e", 7], ["h", 4], ["l", 4], ["n", 1], ["o", 2], ["r", 1], ["s", 8], ["t", 1]]
T Map(Last, Sort(freqchars, Function([u, v], u[2] < v[2]))) == [1, 1, 1, 2, 2, 4, 4, 7, 7, 8]

# pg 134, FreeQ. The head is Mat, not Matrix: _Matrix means the Julia type Matrix.
ourTimes(a__, x__Mat, b___) := Condition(Times(a, ourTimes(x, b)), FreeQ([a], Mat))
ourTimes(a___, x__Mat, b__, c___) := Condition(Times(b, ourTimes(a, x, c)), FreeQ([b], Mat))
T ourTimes(a, Mat([1, 2], [3, 4]), b, c, Mat([5, 6], [7, 8]), d, Mat([9, 10], [11, 12])) ==
    a * b * c * d * ourTimes(Mat([1, 2], [3, 4]), Mat([5, 6], [7, 8]), Mat([9, 10], [11, 12]))

# pg 135, digits of Pi
T Take(RealDigits(N(Pi, 20))[1], 20) == [3, 1, 4, 1, 5, 9, 2, 6, 5, 3, 5, 8, 9, 7, 9, 3, 2, 3, 8, 4]
digits = RealDigits(N(Pi, 2000))[1]
T MemberQ([digits], [x___, 1, 2, 3, y___])
T ! MemberQ([Take(digits, 1000)], [x___, 1, 2, 3, y___])
T Position(Partition(digits, 3, 1), [1, 2, 3]) == [[1925]]
pos = First(First(Position(Partition(digits, 3, 1), [1, 2, 3])))
T Take(digits, [pos, pos + 2]) == [1, 2, 3]

# pg 136
digits = Take(RealDigits(N(Pi, 1010))[1], 1000)
partdigits = Partition(digits, 3, 1)
pos = Position(partdigits, [1, _, 9])
# The book also has [998]: N(Pi, 1000) rounds digits 998-1000 (1, 9, 8, then 9) to 1, 9, 9.
T pos == [[4], [41], [207], [439], [495], [500], [526], [548], [705], [713], [731], [923], [985]]
T Extract(partdigits, pos) == Cases(partdigits, [1, _, 9])
T Map(x -> x[2], Cases(partdigits, [1, _, 9])) == [5, 6, 0, 7, 1, 2, 3, 7, 9, 2, 5, 5, 1]
indexedcombs = Transpose([Extract(partdigits, pos), pos])
# pg 137
T Take(indexedcombs ./ ([x_Integer] => x), 2) == [[[1, 5, 9], 4], [[1, 6, 9], 41]]

# pg 138, functions
ClearAll(f, x)
f(x_) := x^3
T [f(a), f(Pi), f(Einstein)] == [a^3, Pi^3, Einstein^3]
T Head(f(a, b)) == f

# pg 139, function names
ClearAll(f, x)
f(x_) := x^3
T Head(f(t)) == Power
T Head(Unevaluated(f(t))) == f
# pg 140, a definition without a pattern
ClearAll(f)
f(x) := x^3
T [f(x), f(y)] == [x^3, f(y)]
T [f(1), f(2), f(Pi), f(x)] == [f(1), f(2), f(Pi), x^3]
x = 5
T f(x) == f(5)
ClearAll(f, x)
T FullForm([Sin, Sin * (Pi)]) == FullForm(List(Sin, Times(Pi, Sin)))
# pg 141, Set versus SetDelayed
ClearAll(f, x)
f(x_) = x^2
T [f(1), f(2), f(Pi), f(y)] == [1, 4, Pi^2, y^2]
ClearAll(f, x)
x = 5
f(x_) = x^2
T [f(1), f(2), f(Pi), f(y)] == [25, 25, 25, 25]
T DownValues(f) == [HoldPattern(f(x_)) :> 25]
ClearAll(f, x)
# pg 142-143
g1(x_) = Integrate(Sqrt(1 + z^2), [z, 0, x])
T g1(2) == Sqrt(5) + ASinh(2)/2
Module([x], g2(x_) = Integrate(Sqrt(1 + z^2), [z, 0, x]))
T g2(2) == Sqrt(5) + ASinh(2)/2
# pg 143, a function symbol with a value
ClearAll(f)
f(x_) := x^2
f = Sin
T f(5) == Sin(5)
T DownValues(f) == [HoldPattern(f(x_)) :> x^2]
T OwnValues(f) == [HoldPattern(f) :> Sin]
Unset(f)
T f(5) == 25
# pg 145, parameter passing
ClearAll(f, x, a, b, c, h)
f(x_) := (x = 5)
f(a)
T a == 5
b = c
f(b)
T [b, c] == [5, 5]
ClearAll(c)
T b == c
ClearAll(a)
T f(a) == 5
T f(a) == 5
ClearAll(a)
T f(2a) == 5
ClearAll(a)
f(h(a))
T h(a) == 5
T DownValues(h) == [HoldPattern(h(a)) :> 5]
# pg 147, HoldFirst
ClearAll(ff, a, b, c, h)
SetAttributes(ff, HoldFirst)
ff(x_) := (x = 5)
ff(a)
T a == 5
a = 10
ff(a)
T a == 5
b = c
ff(b)
T [b, c] == [5, c]
ClearAll(a)
h(x_) := x^3
a = 5
ff(h(a))
T [h(5), h(2)] == [5, 8]
ClearAll(f, ff, a, b, c, h)
# pg 149, postfix: x |> f in place of Mma's x // f. Mma's prefix f @ x has no counterpart.
f(x_) := x^2
T [f(7), 7 |> f] == [49, 49]
T [f(f(f(f(2)))), 2 |> f |> f |> f |> f] == [65536, 65536]
ClearAll(f)

# pg 152
ClearAll(f, g, a)
f(x_) := IntegerPart(x)
T [f(Pi), f(3/2), f(1)] == [3, 1, 1]
g = IntegerPart
T [g(Pi), g(3/2), g(1)] == [3, 1, 1]
T DownValues(g) == []
T OwnValues(g) == [HoldPattern(g) :> IntegerPart]
a = 5
Increment(a)
T a == 6
ourInc(x_) := Increment(x)
T Head(ourInc(a)) == Increment
ourInc1 = Increment
ourInc1(a)
T a == 7
ClearAll(f, g, a, ourInc, ourInc1)
# pg 153
f(x_) := Sin(Cos(Exp(x)))
T f(1) == Sin(Cos(E))
T Abs(f(1.0) + 0.790567) < 10^(-6)
ClearAll(f)
f(x_String) := StringReverse(x)
T f("madam I am Adam") == "madA ma I madam"
# pg 154
ClearAll(f, g, x)
x = 5
f(g(x_)) := x * g(x)
T [f(Sin(x)), f(g(y)), f(g(elephant))] == [f(Sin(5)), y * g(y), elephant * g(elephant)]
ClearAll(f, g, x)
f(g_(x_)) := x * g(x)
T [f(Sin(x)), f(g(y)), f(g(elephant))] == [x * Sin(x), y * g(y), elephant * g(elephant)]
h(x_) := 1/x
T [f(h(y)), f(Unevaluated(h(y)))] == [f(1/y), 1]
# pg 155
ClearAll(f, g, h, x)
f(g_(x_)) := x(g)
T [f(g(h)), f(f(g(h))), f(x)] == [h(g), g(h), f(x)]
h(g) := "Changed"
T [g(h), f(g(h)), f(f(g(h))), f(x)] == [g(h), "Changed", f("Changed"), f(x)]
ClearAll(f, g, h)
fact(0) = 1
fact(n_Integer`Positive`) := n * fact(n - 1)
T [fact(0), fact(5), fact(-2)] == [1, 120, fact(-2)]
T Length(DownValues(fact)) == 2
# pg 156, infinite iteration: see dev/shifrin_survey.md
# pg 157, a self-destructive function
z = 5
f(x_) := (ClearAll(f); x)
T f(z) == 5
T DownValues(f) == []
T f(z) == f(5)
ClearAll(f, z)
# pg 158
f(x_) := Sin(x)
T D(f(x), x) == Cos(x)
T MemberQ(Solve(f(x) == 0, x), [x => 0])
ClearAll(f)
# pg 159, functions of several variables
f(x_List) := Power(x[1], x[2])
T [f([2, 3]), f([5, 2]), f([10, 3]), f(3, 4)] == [8, 25, 1000, f(3, 4)]
ClearAll(f)
f(Condition(x_List, Length(x) == 2)) := Power(x[1], x[2])
T [f([1]), f([3, 4]), f([2, 3, 4])] == [f([1]), 81, f([2, 3, 4])]
ClearAll(f)
f([base_, power_]) := Power(base, power)
T [f([1]), f([3, 4]), f([2, 3, 4])] == [f([1]), 81, f([2, 3, 4])]
# pg 160
ClearAll(f, a, b)
f(x_, y_) := Power(x, y)
T [f(1), f(2, 3), f(5, 2), f(1, 2, 3), f(a, b), f(1.5, 2.0), f(E, Pi)] == [f(1), 8, 25, f(1, 2, 3), a^b, 2.25, E^Pi]
ClearAll(f)
f(x_Integer, y_Integer) := Power(x, y)
T [f(1), f(2, 3), f(5, 2), f(1, 2, 3), f(a, b), f(1.5, 2.0), f(E, Pi)] == [f(1), 8, 25, f(1, 2, 3), f(a, b), f(1.5, 2.0), f(E, Pi)]
ClearAll(f)
f(x_`NumberQ`, y_`NumberQ`) := Power(x, y)
T [f(1), f(2, 3), f(5, 2), f(1, 2, 3), f(a, b), f(1.5, 2.0), f(E, Pi)] == [f(1), 8, 25, f(1, 2, 3), f(a, b), 2.25, f(E, Pi)]
ClearAll(f)
f(x_`NumericQ`, y_`NumericQ`) := Power(x, y)
T [f(1), f(2, 3), f(5, 2), f(1, 2, 3), f(a, b), f(1.5, 2.0), f(E, Pi)] == [f(1), 8, 25, f(1, 2, 3), f(a, b), 2.25, E^Pi]
ClearAll(f)
# pg 161
f(Condition(x_, NumericQ(x) && 1 <= x <= 3), y_`NumericQ`) := Power(x, y)
T [f(1), f(2, 3), f(5, 2), f(1, 2, 3), f(a, b), f(1.5, 2.0), f(E, Pi)] == [f(1), 8, f(5, 2), f(1, 2, 3), f(a, b), 2.25, E^Pi]
ClearAll(f)
g(x_, y_) := Condition(x - y, x == y^2)
T [g(1, 2), g(9, 3), g(a, b), g(a^2, a)] == [g(1, 2), 6, g(a, b), a^2 - a]
ClearAll(g)
g(x_`NumberQ`, y_`NumberQ`) := Condition(x - y, x == y^2)
T [g(1, 2), g(9, 3), g(a, b), g(a^2, a)] == [g(1, 2), 6, g(a, b), g(a^2, a)]
ClearAll(g)
# pg 162
grab(x_, n_) := Condition(Take(x, n), n <= Length(x))
T [grab([1, 2, 3, 4, 5], 3), grab([1, 2, 3, 4, 5], 6)] == [[1, 2, 3], grab([1, 2, 3, 4, 5], 6)]
T Head(grab([1, 2, 3, 4, 5], 2.5)) == Take
ClearAll(grab)
grab(x_List, n_Integer) := Condition(Take(x, n), n <= Length(x))
T [grab([1, 2, 3, 4, 5], 2), grab(1, 5), grab([1, 2, 3, 4, 5], 2.5)] == [[1, 2], grab(1, 5), grab([1, 2, 3, 4, 5], 2.5)]
grab(x__) := "Mistake in the type(s) of arguments"
T [grab([1, 2, 3, 4, 5], 4), grab(1, 5)] == [[1, 2, 3, 4], "Mistake in the type(s) of arguments"]
# pg 163
T grab([1, 2, 3, 4, 5], -3) == [3, 4, 5]
ClearAll(grab)
# pg 164, StringJoin in place of Mma's <>
findWordsWith(textwords_List, str_String) := Pick(textwords, Map(w -> StringMatchQ(w, StringJoin("*", str, "*")), textwords))
wlist = ["Most", "of", "this", "Part", "assumes", "no", "specific", "prior", "knowledge", "of", "computer", "science",
         "Nevertheless", "some", "of", "it", "ventures", "into", "some", "fairly", "complicated", "issues", "You", "can",
         "probably", "ignore", "these", "issues", "unless", "they", "specifically", "affect", "programs", "you", "are", "writing"]
T findWordsWith(wlist, "om") == ["computer", "some", "some", "complicated"]
T findWordsWith(wlist, "ss") == ["assumes", "Nevertheless", "issues", "issues", "unless"]
T findWordsWith(wlist, "th") == ["this", "Nevertheless", "these", "they"]
findWordsWithSafer([textwords__String], str_String) := Pick([textwords], Map(w -> StringMatchQ(w, StringJoin("*", str, "*")), [textwords]))
T findWordsWithSafer(wlist, "om") == ["computer", "some", "some", "complicated"]
T Head(findWordsWithSafer([1, "a"], "om")) == findWordsWithSafer
ClearAll(findWordsWith, findWordsWithSafer, wlist)
# pg 165
convertToDecimal(x_Integer, Condition(base_Integer, base < 10)) := Fold((u, v) -> base * u + v, 0, IntegerDigits(x))
T [convertToDecimal(10001, 2), convertToDecimal(10001, 3)] == [17, 82]
T Map(z -> convertToDecimal(z, 2), [100, 10, 1, 1011, 11101]) == [4, 2, 1, 11, 29]
commonSequences(x_Integer, y_Integer, size_Integer) := Apply(Intersection, Map(z -> Partition(IntegerDigits(z), size, 1), [x, y]))
nm1 = 12349086754356712345
nm2 = 12378695435348712356
T commonSequences(nm1, nm2, 3) == [[1, 2, 3], [3, 5, 6], [4, 3, 5], [5, 4, 3], [7, 1, 2]]
T commonSequences(nm1, nm2, 4) == [[5, 4, 3, 5], [7, 1, 2, 3]]
T commonSequences(nm1, nm2, 5) == []
ClearAll(convertToDecimal, commonSequences, nm1, nm2)

# pg 166, numbers and intervals
numbers = [18, 6, 12, 19, 7, 11, 8, 7, 17, 18, 11, 6, 13, 10, 16, 19, 13, 3, 6, 3]
ints = [[5, 7], [2, 7], [13, 20], [10, 15], [14, 24], [17, 21]]
numsInIntervals(nums_List, ints_List) := Map(z -> MapAt(Sort, z, 2),
    Reap(Map(Function([x], Sow(x, Select(ints, i -> i[1] <= x <= i[2]))), nums), _, List)[2])
T numsInIntervals(numbers, ints) == [[[13, 20], [13, 13, 16, 17, 18, 18, 19, 19]], [[14, 24], [16, 17, 18, 18, 19, 19]],
    [[17, 21], [17, 18, 18, 19, 19]], [[5, 7], [6, 6, 6, 7, 7]], [[2, 7], [3, 3, 6, 6, 6, 7, 7]], [[10, 15], [10, 11, 11, 12, 13, 13]]]
# pg 167
intervalsForNums1(nums_List, ints_List) := Map(z -> Map(Union, z), Map(Transpose,
    Outer((n, iv) -> If(iv[1] <= n <= iv[2], [n, iv], [n, []]), Union(nums), ints, 1))) ./ [[x___, [], y___] :> [x, y], [x_Integer] :> x]
T intervalsForNums1(numbers, ints) == [[3, [[2, 7]]], [6, [[2, 7], [5, 7]]], [7, [[2, 7], [5, 7]]], [8, []], [10, [[10, 15]]],
    [11, [[10, 15]]], [12, [[10, 15]]], [13, [[10, 15], [13, 20]]], [16, [[13, 20], [14, 24]]], [17, [[13, 20], [14, 24], [17, 21]]],
    [18, [[13, 20], [14, 24], [17, 21]]], [19, [[13, 20], [14, 24], [17, 21]]]]
# The body of Module is in parentheses: in Julia syntax, `;` in a call's arguments starts keyword arguments.
intervalsForNums2(nums_List, ints_List) := Module([y], (
    y = Reap(Map(iv -> Sow(iv, Select(nums, Function([x], iv[1] <= x <= iv[2]))), ints), _, List)[2];
    y = Join(y, Map(z -> [z, []], Complement(nums, Transpose(y)[1])));
    Sort(y)))
res = intervalsForNums2(numbers, ints)
T Take(res, 2) == [[3, [[2, 7], [2, 7]]], [6, [[5, 7], [5, 7], [5, 7], [2, 7], [2, 7], [2, 7]]]]
T res[4] == [8, []]
# pg 168-169, argument checks
intervalsForNumsWithCheck(nums_List, ints_List) := Condition(intervalsForNums1(nums, ints),
    And(Apply(And, Map(NumericQ, nums)), Union(Map(Length, ints)) === [2], Apply(And, Map(NumericQ, Flatten(ints)))))
intervalsForNumsWithCheckPattern(nums::[__`NumericQ`], ints::[Repeated([_`NumericQ`, _`NumericQ`])]) := intervalsForNums1(nums, ints)
T intervalsForNumsWithCheck([1, 2, 3, 4, 5, 6, 7], [[2, 6], [3, 8]])[1] == [1, []]
T intervalsForNumsWithCheckPattern([1, 2, 3, 4, 5, 6, 7], [[2, 6], [3, 8]])[1] == [1, []]
ClearAll(a)
T Head(intervalsForNumsWithCheck([1, 2, 3, a, 5, 6, 7], [[2, 6], [3, 8]])) == intervalsForNumsWithCheck
T Head(intervalsForNumsWithCheckPattern([1, 2, 3, a, 5, 6, 7], [[2, 6], [3, 8]])) == intervalsForNumsWithCheckPattern
T Head(intervalsForNumsWithCheck([1, 2, 3, 4, 5, 6, 7], [[2, a], [3, 8]])) == intervalsForNumsWithCheck
T Head(intervalsForNumsWithCheckPattern([1, 2, 3, 4, 5, 6, 7], [[2, a], [3, 8]])) == intervalsForNumsWithCheckPattern
T Head(intervalsForNumsWithCheck([1, 2, 3, 4, 5, 6, 7], [[2, 6], [3, 8], [1]])) == intervalsForNumsWithCheck
T Head(intervalsForNumsWithCheckPattern([1, 2, 3, 4, 5, 6, 7], [[2, 6], [3, 8], [1]])) == intervalsForNumsWithCheckPattern
ClearAll(numbers, ints, numsInIntervals, intervalsForNums1, intervalsForNums2, intervalsForNumsWithCheck, intervalsForNumsWithCheckPattern, res)

# pg 171, variable number of arguments
ourPlus(x__) := Plus(x)
T [ourPlus(1), ourPlus(1, 2), ourPlus(1, 2, 3)] == [1, 3, 6]
T Plus() == 0
T Head(ourPlus()) == ourPlus
ClearAll(ourPlus)
ourPlus(x___) := Plus(x)
T ourPlus() == 0
firstMultiply(x_, y___) := x * Plus(y)
T [firstMultiply(1), firstMultiply(1, 2), firstMultiply(1, 2, 3)] == [0, 2, 5]
firstMultiplyAlt(x__) := First([x]) * Apply(Plus, Rest([x]))
T [firstMultiplyAlt(1), firstMultiplyAlt(1, 2), firstMultiplyAlt(1, 2, 3)] == [0, 2, 5]
f(x__, y__) := Plus(x) * Plus(y)
T [f(1, 2), f(1, 2, 3), f(1, 2, 3, 4)] == [2, 5, 9]
ClearAll(ourPlus, firstMultiply, firstMultiplyAlt, f)

# pg 173, multiple definitions
f(x_Integer) := 1
f(x_) := -1
T [f(1), f(1.5), f(2), f(2.5), f(4), f(Pi), f(E)] == [1, -1, 1, -1, 1, -1, -1]
# pg 174. As in Mma 6 and later, the more specific rule is tried first.
f(x_Integer`EvenQ`) := 2
T [f(1), f(1.5), f(2), f(2.5), f(4), f(Pi), f(E)] == [1, -1, 2, -1, 2, -1, -1]
# pg 175
f(x_Integer`EvenQ`) := 4
T f(2) == 4
f(y_Integer`EvenQ`) := 6
T Length(DownValues(f)) == 3
T f(2) == 6
# pg 176, Unset(f(...)) for Mma's f(...) =.
Unset(f(y_Integer`EvenQ`))
T Length(DownValues(f)) == 2
T f(2) == 1
ClearAll(f)
# pg 176-178, word weights
wlist = Map(ToLowerCase, ["Most", "of", "this", "Part", "assumes", "no", "specific", "prior", "knowledge", "of", "computer", "science",
    "Nevertheless", "some", "of", "it", "ventures", "into", "some", "fairly", "complicated", "issues", "You", "can",
    "probably", "ignore", "these", "issues", "unless", "they", "specifically", "affect", "programs", "you", "are", "writing"])
wordFunction(x_String, y_String) := Length(Intersection(Characters(x), Characters(y)))
T wordFunction("word", "word") == 4
wlist1 = Table([wlist[i], wordFunction("computer", wlist[i])], [i, 1, Length(wlist)])
T Take(wlist1, 5) == [["most", 3], ["of", 1], ["this", 1], ["part", 3], ["assumes", 3]]
T Map(Last, Take(Sort(wlist1, (u, v) -> u[2] > v[2]), 4)) == [8, 6, 4, 4]
wordFunction("computer", "programs") = 20
wordFunction("computer", "science") = 15
wordFunction("computer", "knowledge") = 10
T Take(Sort(Table([wlist[i], wordFunction("computer", wlist[i])], [i, Length(wlist)]), (u, v) -> u[2] > v[2]), 4) ==
    [["programs", 20], ["science", 15], ["knowledge", 10], ["computer", 8]]
Unset(wordFunction("computer", "programs"))
Unset(wordFunction("computer", "science"))
Unset(wordFunction("computer", "knowledge"))
T Length(DownValues(wordFunction)) == 1
# pg 179
giveDefinitions(f_, args_List, values_List) := Condition(
    (MapThread(Set, [Map(a -> Unevaluated(f(Apply(Sequence, a))), args), values]); Null), Length(args) == Length(values))
giveDefinitions(wordFunction, [["computer", "programs"], ["computer", "science"], ["computer", "knowledge"]], [20, 15, 10])
T Length(DownValues(wordFunction)) == 4
T wordFunction("computer", "science") == 15
ClearAll(wordFunction, wlist, wlist1, giveDefinitions)

# pg 181, Module
ClearAll(numberSum, sum, i)
numberSum(n_Integer) := Module([sum = 0, i], (For(i = 1, i <= n, i += 1, sum = sum + i); sum))
T numberSum(10) == 55
T [i, sum] == [i, sum]
ClearAll(numberSum)
# pg 181, Block
ClearAll(a, i)
a := i^2
i = 3
T a == 9
T Block([i = 5], a) == 25
T a == 9
ClearAll(a, i)
# pg 182, With
T With([i = 2], i = 3) == 3   # warns: cannot assign to raw object 2
# pg 183, Listable
ClearAll(flst)
flst(x_) := x^2
SetAttributes(flst, Listable)
testlist = Range(10)
testlist1 = Map(Range, Range(5))
T flst(testlist) == [1, 4, 9, 16, 25, 36, 49, 64, 81, 100]
T flst(testlist1) == [[1], [1, 4], [1, 4, 9], [1, 4, 9, 16], [1, 4, 9, 16, 25]]
# `end` is a Julia keyword
ClearAll(intervalLength)
intervalLength([start_, stop_]) := stop - start
SetAttributes(intervalLength, Listable)
T intervalLength([[1, 4], [2, 7], [5, 10]]) == [[intervalLength(1), intervalLength(4)],
    [intervalLength(2), intervalLength(7)], [intervalLength(5), intervalLength(10)]]
ClearAll(intervalLength)
# pg 184. Warns about unequal lengths
ClearAll(f)
SetAttributes(f, Listable)
T Head(f([1, 2], [3, 4, 5])) == f
ClearAll(f)
# pg 185
T Length([[1, 2], [3, 4, 5], [6]] + [[1], [2, 3], [4, 5, 6]]) == 3
T Head(([[1, 2], [3, 4, 5], [6]] + [[1], [2, 3], [4, 5, 6]])[1]) == Plus
T Abs(Exp(Sin(N(Range(5)))^3)[1] - 1.81452) < 10^(-5)
# pg 185-186, Clear and ClearAll
Clear(flst)
T flst([1, 2, 3]) == [flst(1), flst(2), flst(3)]
ClearAll(flst)
T Head(flst([1, 2, 3])) == flst
# pg 186, Orderless
ClearAll(fsort)
SetAttributes(fsort, Orderless)
T Apply(fsort, [13, 13, 15, 11, 10, 6, 5, 13, 3, 5]) == fsort(3, 5, 5, 6, 10, 11, 13, 13, 13, 15)
ClearAll(fsort)
# pg 186-187, Flat
ClearAll(f, x)
testlist = NestList(f, x, 5)
SetAttributes(f, Flat)
T testlist == [x, f(x), f(x), f(x), f(x), f(x)]
ClearAll(a, b, c, d, e, g, h, i, j)
T f(a, b, f(c, d, e, f(f(g, h))), i, f(f(j))) == f(a, b, c, d, e, g, h, i, j)
T Attributes(Plus) == [Flat, Listable, NumericFunction, OneIdentity, Orderless, Protected]
ClearAll(f, testlist, testlist1)
# pg 187-188, Protected
T (a + b = c) == c   # warns
T Head(a + b) == Plus
Unprotect(Plus)
Plus(a, b) = c
Protect(Plus)
T a + b == c
Unprotect(Plus)
Clear(Plus)
Protect(Plus)
T Head(a + b) == Plus
T 1 + 2 == 3
# pg 189-191, Hold attributes and pattern matching
ClearAll(f, a)
f(x_Sin) := x^2
f(x_) := "Not sine"
T [f(Sin(a)), f(a), f(Sin(Pi))] == [Sin(a)^2, "Not sine", "Not sine"]
SetAttributes(f, HoldFirst)
T [f(Sin(a)), f(a), f(Sin(Pi))] == [Sin(a)^2, "Not sine", 0]
a = Sin(b)
T [a, f(a)] == [Sin(b), "Not sine"]
ClearAll(f)
f(x_) := Condition(x^2, Head(Evaluate(x)) === Sin)
f(x_) := "Not sine"
SetAttributes(f, HoldFirst)
T [a, f(a)] == [Sin(b), Sin(b)^2]
T f(Sin(Pi)) == "Not sine"
ClearAll(f)
f(x_) := Condition(x^2, Head(Evaluate(x)) === Sin)
f(x_Sin) := x^2
f(x_) := "Not sine"
SetAttributes(f, HoldFirst)
T [f(a), f(Sin(Pi))] == [Sin(b)^2, 0]
ClearAll(f, a)
# pg 191
T Attributes(Set) == [HoldFirst, Protected, SequenceHold]
T Attributes(SetDelayed) == [HoldAll, Protected, SequenceHold]
T MemberQ(Attributes(Module), HoldAll)
T MemberQ(Attributes(Block), HoldAll)
T MemberQ(Attributes(With), HoldAll)
# pg 193
ClearAll(fMHold)
Attributes(fMHold) = [HoldAll]
T Attributes(fMHold) == [HoldAll]
ClearAll(fMHold)

# pg 195-205, pure functions. Mma's `#^2 &` is `x -> x^2` or `Function(Slot(1)^2)`.
T Map(x -> x^2, [1, 2, Pi, 10]) == [1, 4, Pi^2, 100]
ClearAll(f)
f = (x -> x^2)
T [f(1), f(2), f(Pi), f(10)] == [1, 4, Pi^2, 100]
T DownValues(f) == []
f = (x -> x^4)
T f(2) == 16
ClearAll(f)
takeFirst = (x -> x[1])
T takeFirst(Range(10)) == 1
takeFirst = (x -> If(AtomQ(x), x, x[1]))
T [takeFirst(5), takeFirst([3, 4, 5, 6])] == [5, 3]
takeFirstP(x_) := Condition(x[1], Not(AtomQ(x)))
T [takeFirstP(5), takeFirstP([3, 4, 5, 6])] == [takeFirstP(5), 3]
T ((x, y) -> Intersection(x, y))([1, 2, 3, 4], [3, 4, 5, 6]) == [3, 4]
ClearAll(a, b, c, a1, b1, c1)
T ((x, y) -> Outer(Times, x, y))([a, b, c], [a1, b1, c1]) == [[a*a1, a*b1, a*c1], [a1*b, b*b1, b*c1], [a1*c, b1*c, c*c1]]
T (x -> [x, Length(x)])([5, 6, 7, 8, 9, 10]) == [[5, 6, 7, 8, 9, 10], 6]
# pg 198, extra arguments are ignored; too few: a warning
T (x -> x[1])([1, 2], [3, 4]) == 1
T Head(Function(Slot(1)^2)) == Function
ourPlus = Function(Plus(SlotSequence()))
T [ourPlus(1), ourPlus(1, 2), ourPlus(1, 2, 3)] == [1, 3, 6]
firstTimesSumRest = Function([SlotSequence()][1] * Total(Drop([SlotSequence()], 1)))
T [firstTimesSumRest(1), firstTimesSumRest(1, 2), firstTimesSumRest(1, 2, 3), firstTimesSumRest(2, 3, 4, 5)] == [0, 2, 5, 24]
firstTimesSumRest1 = Function(Slot(1) * Plus(SlotSequence(2)))
T [firstTimesSumRest1(1), firstTimesSumRest1(1, 2), firstTimesSumRest1(1, 2, 3), firstTimesSumRest1(2, 3, 4, 5)] == [0, 2, 5, 24]
# pg 200, nested slot functions
sortFirstElem = Function(Sort(Slot(1), Function(First(Slot(1)) <= First(Slot(2)))))
T sortFirstElem([[2, 3], [1, 4], [5, 7], [3, 8]]) == [[1, 4], [2, 3], [3, 8], [5, 7]]
T Head(Array(1, 3)[2]) == 1   # 1(2); in Julia syntax `1(2)` is a product
T Array(Function(1), 10) == [1, 1, 1, 1, 1, 1, 1, 1, 1, 1]
ClearAll(f)
f(x_, y_) := Sin(x * y)
T Function(f(Pi, Slot(1)))(1) == 0
ClearAll(f, takeFirst, takeFirstP, ourPlus, firstTimesSumRest, firstTimesSumRest1, sortFirstElem)
# pg 201-202, Function
f = Function(x, x^2)
T [f(1), f(2), f(Pi), f(10)] == [1, 4, Pi^2, 100]
takeFirst = Function(x, If(AtomQ(x), x, First(x)))
T [takeFirst(a), takeFirst([1, 2, 3])] == [a, 1]
intSets = Function([x, y], Intersection(x, y))
T [intSets([1, 2, 3], [2, 3, 4]), intSets([1, 2, 3], [4, 5, 6])] == [[2, 3], []]
ClearAll(extMultiply, a, b, c, d, e, f)
extMultiply = Function([x, y], Outer(Times, x, y))
T extMultiply([a, b, c], [d, e, f]) == [[a*d, a*e, a*f], [b*d, b*e, b*f], [c*d, c*e, c*f]]
nestedF = Function(x, Function(y, x + y))
add3 = nestedF(3)
T [add3(1), add3(5), add3(7)] == [4, 8, 10]
T nestedF(3)(1) == 4
# pg 204, Function with attributes
ClearAll(f)
halfListable(f_, x_, y_) := Function(t, f(t, y), [Listable])(x)
T halfListable(f, [1, 2], [3, 4, 5]) == [f(1, [3, 4, 5]), f(2, [3, 4, 5])]
makeHalfListable(f_) := Function([x, y], Function(t, f(t, y), [Listable])(x))
newf = makeHalfListable(f)
T newf([1, 2], [3, 4, 5]) == [f(1, [3, 4, 5]), f(2, [3, 4, 5])]
T newf([1, 2, 3], [4, 5]) == [f(1, [4, 5]), f(2, [4, 5]), f(3, [4, 5])]
# pg 203, a pure function that changes the variable passed to it
incrementByN(n_) := Function(x, x += n, HoldFirst)
aa = 1
incrementByN(2)(aa)
T aa == 3
T Function(t, Hold(t))(2) == Hold(2)
ClearAll(incrementByN, aa)
ClearAll(takeFirst, intSets, extMultiply, nestedF, add3, halfListable, makeHalfListable, newf)

# pg 205-206, defaults
ClearAll(f, g, a, b, c, d)
f(x_, y_:1, z_:2) := x + y + z
T [f(1), f(1, 3), f(1, 3, 5)] == [4, 6, 9]
g(x_, y_:1, z_, t_:2) := [x, y, z, t]
T [g(a), g(a, b), g(a, b, c), g(a, b, c, d)] == [g(a), [a, 1, b, 2], [a, b, c, 2], [a, b, c, d]]
ClearAll(f, g)
# pg 207-209, options. Mma's `opts___?OptionQ` is opts___`OptionQ`.
ClearAll(findPrimes, printOption, showPrimes, searchNumber)
findPrimes(x_List, opts___`OptionQ`) := Module([snumber], (
    snumber = searchNumber ./ Flatten([opts]) ./ (searchNumber => 10);
    Cases(x, _`PrimeQ`, 1, snumber)))
showPrimes(x_List, opts___`OptionQ`) := Module([res, printq], (
    printq = printOption ./ Flatten([opts]) ./ (printOption => True);
    res = findPrimes(x, opts);
    If(printq, Print("This is the printed result: ", res));
    res))
T showPrimes(Range(50), printOption => False) == [2, 3, 5, 7, 11, 13, 17, 19, 23, 29]
T showPrimes(Range(50), searchNumber => 5, printOption => False) == [2, 3, 5, 7, 11]
T Head(findPrimes(Range(50), 5)) == findPrimes
ClearAll(findPrimes, showPrimes)
# pg 210
ClearAll(f)
Options(f) = [Heads => True, anotherOption => someValue]
T Options(f) == [Heads => True, anotherOption => someValue]
SetOptions(f, anotherOption => differentValue)
T Options(f) == [Heads => True, anotherOption => differentValue]
T Head(SetOptions(f, thirdOption => itsValue)) == SetOptions   # warns
ClearAll(f)
