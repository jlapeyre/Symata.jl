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
ClearAll(a, x, y)
res = Cases(Expand((1 + x)^10 * (1 + y)^10), a_ * x^_`OddQ` * y^_`EvenQ`, Infinity)
T Length(res) == 20
T Count(res, 52920 * x^5 * y^4) == 1

# pg 128, DeleteCases
testlist = Range(15)
T DeleteCases(Range(15), _`OddQ`) == [2, 4, 6, 8, 10, 12, 14]
T testlist == Range(15)
T Length(DeleteCases(Range(100000), Condition(x_, Mod(x, 5) <= 2))) == 40000

# pg 129
testdata = [3, 0, 3, 1, 3, 1, 0, 0, 3, 2, 1, 2, 1, 2, 1, 3, 1, 3, 2, 3]
step1 = Split(testdata, Function([x, y], x != 0))
T step1 == [[3, 0], [3, 1, 3, 1, 0], [0], [3, 2, 1, 2, 1, 2, 1, 3, 1, 3, 2, 3]]
T DeleteCases([[1], [], [2]], []) == [[1], [2]]

# pg 131
list1 = [30, 13, 12, 15, 12, 1, 23, 26, 25, 26, 20, 5, 13, 30, 26, 12, 8, 6, 21, 6]
list2 = [20, 5, 23, 17, 7, 7, 2, 8, 15, 7, 19, 6, 28, 3, 15, 14, 12, 11, 28, 18]
T Cases(list1, Apply(Alternatives, list2)) == [12, 15, 12, 23, 20, 5, 12, 8, 6, 6]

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

# pg 138, functions
ClearAll(f, x)
f(x_) := x^3
T [f(a), f(Pi), f(Einstein)] == [a^3, Pi^3, Einstein^3]
T Head(f(a, b)) == f
