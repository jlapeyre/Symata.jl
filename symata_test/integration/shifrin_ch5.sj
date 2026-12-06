# Examples from L. Shifrin, "Mathematica Programming: An Advanced Introduction" (2008),
# chapter V, functional programming. Random data in the book is replaced by the values printed there.
# Mma's `f /@ x` is `Map(f, x)`, `#^2 &` is `x -> x^2`, and `i++` inside a list is `Increment(i)`.

# pg 216, Map
ClearAll(f, a, b, c, d, e, g, h)
T Map(f, a) == a
T Map(f, [a, b, c]) == [f(a), f(b), f(c)]
f(x_) := x^2
T Map(f, [a, b, c]) == [a^2, b^2, c^2]
T Map(f, a) == a
T Module([i, len, expr, newexpr], (
    For((i = 1; expr = [a, b, c]; len = Length(expr); newexpr = Table(0, [len])), i <= len, i += 1,
        newexpr[i] = f(expr[i]));
    newexpr)) == [a^2, b^2, c^2]
# pg 217-218
T Map(x -> x^2, [a, b, c]) == [a^2, b^2, c^2]
T Map(x -> x^2, Map(f, [a, b, c])) == [a^4, b^4, c^4]
T Map(f, Map(f, [a, b, c])) == [a^4, b^4, c^4]
ClearAll(f)
T Map(g, Map(g, [a, b, c])) == [g(g(a)), g(g(b)), g(g(c))]
T Map(Range, Range(4)) == [[1], [1, 2], [1, 2, 3], [1, 2, 3, 4]]
T Map(First, [[a, b], [c, d], [e, f], [g, h]]) == [a, c, e, g]
T Map(Subsets, [[a, b, c], [d, e]]) == [[[], [a], [b], [c], [a, b], [a, c], [b, c], [a, b, c]], [[], [d], [e], [d, e]]]
# pg 219
ClearAll(f, g)
f(x_, y_) := Sin(x + y)
g(x_) := f(x, a)
T Map(g, Range(5)) == [Sin(1 + a), Sin(2 + a), Sin(3 + a), Sin(4 + a), Sin(5 + a)]
T Map(x -> f(x, a), Range(5)) == [Sin(1 + a), Sin(2 + a), Sin(3 + a), Sin(4 + a), Sin(5 + a)]
ClearAll(f, g)
# pg 220, leaving Map early
testlist = [1, 2, 10, -1, 7, 9, 6, 5, 6, 4, 1, 0, 9, -1, 0]
T Module([result = []], Catch(Map(x -> If(x > 0, AppendTo(result, x^2), Throw(result)), testlist))) == [1, 4, 100]
# pg 221, side effects in the mapped function
T Module([sum = 0], Map(x -> (sum += x), Range(10))) == [1, 3, 6, 10, 15, 21, 28, 36, 45, 55]
partSum(x_List) := Module([sum = 0], Map(y -> (sum += y), x))
T partSum(Range(15)) == [1, 3, 6, 10, 15, 21, 28, 36, 45, 55, 66, 78, 91, 105, 120]
T Module([pos = 1], Map(x -> f(x, [Increment(pos)]), Range(10, 13))) == [f(10, [1]), f(11, [2]), f(12, [3]), f(13, [4])]
myMapIndexed(f_, x_List) := Module([pos = 1], Map(y -> f(y, [Increment(pos)]), x))
T myMapIndexed(g, [a, b]) == [g(a, [1]), g(b, [2])]
T Module([avlist = [], result], Map(x -> (AppendTo(avlist, x);
        If(Length(avlist) >= 5, (result = Total(avlist)/5; avlist = Rest(avlist); result))), Range(15))) ==
    [Null, Null, Null, Null, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13]
# pg 222-223, moving average
movAverage(x_List, m_Integer) := Condition(Drop(Module([avlist = [], result], Map(x -> (AppendTo(avlist, x);
        If(Length(avlist) >= 2m + 1, (result = Total(avlist)/(2m + 1); avlist = Rest(avlist); result))), x)), 2m),
    Length(x) > 2m)
T movAverage(Range(10)^2, 1) == [14/3, 29/3, 50/3, 77/3, 110/3, 149/3, 194/3, 245/3]
movAverageAlt(x_List, m_Integer) := Condition(Module([n = 1],
    Map(Function(Total(Take(x, [n, 2m + Increment(n)]))/(2m + 1)), Drop(x, 2m))), Length(x) > 2m)
T movAverageAlt(Range(10)^2, 1) == [14/3, 29/3, 50/3, 77/3, 110/3, 149/3, 194/3, 245/3]
movingAverage(x_List, m_Integer) := Map(y -> Apply(Plus, y)/Length(y), Partition(x, 2m + 1, 1))
T movingAverage(Range(10)^2, 1) == [14/3, 29/3, 50/3, 77/3, 110/3, 149/3, 194/3, 245/3]
ClearAll(testlist, partSum, myMapIndexed, movAverage, movAverageAlt, movingAverage)
# pg 223-224, Map at levels
ClearAll(f, testexpr)
testexpr = Outer(List, Range(2), Range(3))
T testexpr == [[[1, 1], [1, 2], [1, 3]], [[2, 1], [2, 2], [2, 3]]]
T Map(f, testexpr) == [f([[1, 1], [1, 2], [1, 3]]), f([[2, 1], [2, 2], [2, 3]])]
T Map(f, testexpr, 2) == [f([f([1, 1]), f([1, 2]), f([1, 3])]), f([f([2, 1]), f([2, 2]), f([2, 3])])]
T Map(f, testexpr, [1, 2]) == Map(f, testexpr, 2)
T Map(f, testexpr, [2, 3]) == [[f([f(1), f(1)]), f([f(1), f(2)]), f([f(1), f(3)])], [f([f(2), f(1)]), f([f(2), f(2)]), f([f(2), f(3)])]]
T Map(f, testexpr, [3]) == [[[f(1), f(1)], [f(1), f(2)], [f(1), f(3)]], [[f(2), f(1)], [f(2), f(2)], [f(2), f(3)]]]
T Map(f, testexpr, [-1]) == Map(f, testexpr, [3])
T Map(f, testexpr, -1) == [f([f([f(1), f(1)]), f([f(1), f(2)]), f([f(1), f(3)])]), f([f([f(2), f(1)]), f([f(2), f(2)]), f([f(2), f(3)])])]
T Map(f, testexpr, -2) == Map(f, testexpr, 2)
T Map(f, testexpr, -3) == Map(f, testexpr)
# pg 224-226, sorting a nested list
testexpr = [[[1, 7, 9], [3, 3, 3]], [[5, 10, 1], [9, 5, 2]], [[3, 6, 10], [8, 8, 3]]]
T Map(Sort, testexpr, [2]) == [[[1, 7, 9], [3, 3, 3]], [[1, 5, 10], [2, 5, 9]], [[3, 6, 10], [3, 8, 8]]]
T Map(x -> Sort(x, (u, v) -> u >= v), testexpr, [2]) == [[[9, 7, 1], [3, 3, 3]], [[10, 5, 1], [9, 5, 2]], [[10, 6, 3], [8, 8, 3]]]
critF(x_, y_) := x >= y
sortF(x_List) := Sort(x, critF)
T Map(sortF, testexpr, [2]) == [[[9, 7, 1], [3, 3, 3]], [[10, 5, 1], [9, 5, 2]], [[10, 6, 3], [8, 8, 3]]]
result = Map(x -> Sort(x, GreaterEqual), testexpr, [2])
T result == [[[9, 7, 1], [3, 3, 3]], [[10, 5, 1], [9, 5, 2]], [[10, 6, 3], [8, 8, 3]]]
result1 = Map(x -> Sort(x, (u, v) -> u[1] <= v[1]), result)
T result1 == [[[3, 3, 3], [9, 7, 1]], [[9, 5, 2], [10, 5, 1]], [[8, 8, 3], [10, 6, 3]]]
T Total(Flatten(result1[1])) == 26
result2 = Sort(result1, (u, v) -> Total(Flatten(u - v)) >= 0)
T result2 == [[[8, 8, 3], [10, 6, 3]], [[9, 5, 2], [10, 5, 1]], [[3, 3, 3], [9, 7, 1]]]
sortNested(x_List) := Module([result, result1], (
    result = Map(y -> Sort(y, GreaterEqual), x, [2]);
    result1 = Map(y -> Sort(y, (u, v) -> u[1] <= v[1]), result);
    Sort(result1, (u, v) -> Total(Flatten(u - v)) >= 0)))
T sortNested(testexpr) == result2
ClearAll(critF, sortF, result, result1, result2, sortNested)
# pg 227-229, MapAt
ourlist = [a, b, c, d]
T MapAt(Sin, ourlist, 2) == [a, Sin(b), c, d]
T MapAt(Sin, ourlist, [[2], [3]]) == [a, Sin(b), Sin(c), d]
T Head(MapAt(Sin, ourlist, [2, 3])) == MapAt   # warns: no part [2, 3]
testexpr = [[[3, 1, 7], [3, 4, 10]], [[2, 7, 3], [1, 4, 5]], [[3, 8, 2], [1, 2, 3]]]
T MapAt(f, testexpr, 2) == [[[3, 1, 7], [3, 4, 10]], f([[2, 7, 3], [1, 4, 5]]), [[3, 8, 2], [1, 2, 3]]]
T MapAt(f, testexpr, [[2], [3]]) == [[[3, 1, 7], [3, 4, 10]], f([[2, 7, 3], [1, 4, 5]]), f([[3, 8, 2], [1, 2, 3]])]
T MapAt(f, testexpr, [3, 2]) == [[[3, 1, 7], [3, 4, 10]], [[2, 7, 3], [1, 4, 5]], [[3, 8, 2], f([1, 2, 3])]]
T MapAt(f, testexpr, [[2, 1], [3, 2]]) == [[[3, 1, 7], [3, 4, 10]], [f([2, 7, 3]), [1, 4, 5]], [[3, 8, 2], f([1, 2, 3])]]
T MapAt(f, testexpr, [[2, 1, 1], [3, 2, 3]]) == [[[3, 1, 7], [3, 4, 10]], [[f(2), 7, 3], [1, 4, 5]], [[3, 8, 2], [1, 2, f(3)]]]
T Map(x -> MapAt(f, x, 2), testexpr, [2]) == [[[3, f(1), 7], [3, f(4), 10]], [[2, f(7), 3], [1, f(4), 5]], [[3, f(8), 2], [1, f(2), 3]]]
T Map(x -> MapAt(f, x, 2), testexpr) == [[[3, 1, 7], f([3, 4, 10])], [[2, 7, 3], f([1, 4, 5])], [[3, 8, 2], f([1, 2, 3])]]
T MapAt(f, testexpr, Position(testexpr, _`EvenQ`)) == [[[3, 1, 7], [3, f(4), f(10)]], [[f(2), 7, 3], [1, f(4), 5]], [[3, f(8), f(2)], [1, f(2), 3]]]
T MapAt(f, testexpr, Position(testexpr, Condition(x_, Mod(x, 3) == 0))) == [[[f(3), 1, 7], [f(3), 4, 10]], [[2, 7, f(3)], [1, 4, 5]], [[f(3), 8, 2], [1, 2, f(3)]]]
# pg 229-230, random walkers, with a fixed walk
T FoldList((u, v) -> MapAt(z -> z + 1, u, v), [0, 0, 0], [1, 3, 3, 2]) == [[0, 0, 0], [1, 0, 0], [1, 0, 1], [1, 0, 2], [1, 1, 2]]
ClearAll(g)
T MapAt(g, Range(5), [[1], [2], [4], [2], [4], [4]]) == [g(1), g(g(2)), 3, g(g(g(4))), 5]
ClearAll(f, g, ourlist, testexpr)

# pg 231, imitating DeleteCases
testexpr = [[[8, 6, 6], [3, 7, 1]], [[3, 2, 5], [7, 9, 8]], [[8, 10, 6], [6, 5, 3]]]
myDeleteCases(expr_, patt_) := MapAt(z -> ReplaceAll(z, z => Sequence()), expr, Position(expr, patt))
T myDeleteCases(testexpr, Condition(x_, Mod(x, 3) == 0)) == [[[8], [7, 1]], [[2, 5], [7, 8]], [[8, 10], [5]]]
T DeleteCases(testexpr, Condition(x_, Mod(x, 3) == 0), Infinity) == [[[8], [7, 1]], [[2, 5], [7, 8]], [[8, 10], [5]]]
ClearAll(myDeleteCases)
# pg 232, MapAll
ClearAll(f)
testexpr = [[[7, 4], [10, 7]]]
T MapAll(f, testexpr) == f([f([f([f(7), f(4)]), f([f(10), f(7)])])])
tst = Fold(List, [], [a, b, c, d])
T tst == [[[[[], a], b], c], d]
# Depth first: the parts are visited before the expressions containing them.
visited = []
ShowIt(x_) := (AppendTo(visited, x); x)
T MapAll(ShowIt, tst) == tst
T visited == [[], a, [[], a], b, [[[], a], b], c, [[[[], a], b], c], d, tst]
ClearAll(visited, ShowIt)
# pg 233-235
ourrule = ([x_, y_] => [x, y^2])
T (tst ./ ourrule) == [[[[[], a], b], c], d^2]
T (tst ./ ourrule ./ ourrule) == [[[[[], a], b], c], d^4]
ournewrule = ([x_, Condition(y_, Not(MatchQ(y, Power(_, 2))))] :> [x, y^2])
T (tst ./ ournewrule ./ ournewrule) == [[[[[], a], b], c^2], d^2]
T MapAll(z -> z ./ ourrule, tst) == [[[[[], a^2], b^2], c^2], d^2]
T With([rule = ourrule], MapAll(z -> z ./ rule, tst)) == [[[[[], a^2], b^2], c^2], d^2]
T Replace(tst, ourrule, [0, Infinity]) == [[[[[], a^2], b^2], c^2], d^2]
ClearAll(tst, ourrule, ournewrule)
# pg 235-236, Scan
T Scan(x -> x^2, Range(10)) == Null
T Module([sumsq = 0], (Scan(x -> (sumsq += x^2), Range(10)); sumsq)) == 385
T Module([sumsq = 0], Scan(x -> If(x <= 6, sumsq += x^2, Return(sumsq)), Range(10))) == 91
splitWhen(x_List, cond_) := Module([n = 0], (Scan(z -> If(cond(z), Return(), n += 1), x); [Take(x, n), Drop(x, n)]))
T splitWhen(Range(10), z -> z > 4) == [[1, 2, 3, 4], [5, 6, 7, 8, 9, 10]]
ClearAll(splitWhen)
# pg 236-237, MapIndexed
testlist = [7, 1, 7, 2, 6, 2, 2, 0, 2, 5, 8, 7, 8, 7, 7]
T Module([n = 0], Map(x -> (-1)^Increment(n) * Sin(x), Take(testlist, 3))) == [Sin(7), -Sin(1), Sin(7)]
T MapIndexed((x, n) -> (-1)^n[1] * Sin(x), Take(testlist, 3)) == [-Sin(7), Sin(1), -Sin(7)]
g(x_, [n_Integer]) := (-1)^n * Sin(x)
T MapIndexed(g, Take(testlist, 3)) == [-Sin(7), Sin(1), -Sin(7)]
T MapIndexed(List, Take(testlist, 3)) == [[7, [1]], [1, [2]], [7, [3]]]
# pg 237-239, matrices
result = MapIndexed((x, p) -> Sin(p[1] - p[2]), IdentityMatrix(4), [2])
T result == [[0, -Sin(1), -Sin(2), -Sin(3)], [Sin(1), 0, -Sin(1), -Sin(2)], [Sin(2), Sin(1), 0, -Sin(1)], [Sin(3), Sin(2), Sin(1), 0]]
T MapIndexed((x, p) -> p, IdentityMatrix(2), [2]) == [[[1, 1], [1, 2]], [[2, 1], [2, 2]]]
T MapIndexed((u, p) -> If(Abs(p[1] - p[2]) == 1, a, u), result, [2]) ==
    [[0, a, -Sin(2), -Sin(3)], [a, 0, a, -Sin(2)], [Sin(2), a, 0, a], [Sin(3), Sin(2), a, 0]]
result3 = MapIndexed((u, p) -> x^Total(p), IdentityMatrix(3), [2])
T result3 == [[x^2, x^3, x^4], [x^3, x^4, x^5], [x^4, x^5, x^6]]
T Det(result3) == 0
T MapIndexed((u, p) -> Simplify(If(p[1] == p[2], Integrate(u, x), D(u, x))), result3, [2]) ==
    [[x^3/3, 3x^2, 4x^3], [3x^2, x^5/5, 5x^4], [4x^3, 5x^4, x^7/7]]
# pg 239, imitating Position
testexpr = [[[5, 1, 3], [5, 5, 1]], [[5, 3, 2], [4, 8, 7]], [[3, 2, 4], [8, 8, 2]]]
T Flatten(MapIndexed((u, p) -> If(Mod(u, 3) == 0, p, u ./ (u :> Sequence())), testexpr, [3]), 2) == [[1, 1, 3], [2, 1, 2], [3, 1, 1]]
T Position(testexpr, Condition(x_, Mod(x, 3) == 0)) == [[1, 1, 3], [2, 1, 2], [3, 1, 1]]
ClearAll(g, result, result3, testexpr)
# pg 239-240, imitating Partition. `struct` is a Julia keyword.
testlist = [1, 1, 4, 8, 9, 9, 10, 3, 8, 7, 1, 8, 10, 8, 9]
myPartition(lst_List, size_Integer) := Module([len = Length(lst), strct], (
    strct = Table(0, [IntegerPart(len/size)], [size]);
    MapIndexed((u, p) -> lst[p[2] + (p[1] - 1) * size], strct, [2])))
T myPartition(testlist, 4) == [[1, 1, 4, 8], [9, 9, 10, 3], [8, 7, 1, 8]]
T myPartition(testlist, 3) == [[1, 1, 4], [8, 9, 9], [10, 3, 8], [7, 1, 8], [10, 8, 9]]
T myPartition(Range(10), 2) == [[1, 2], [3, 4], [5, 6], [7, 8], [9, 10]]
T myPartition(testlist, 4) == Partition(testlist, 4)
ClearAll(myPartition)
# pg 240-241, unsorted union
testlist = [1, 4, 5, 8, 2, 5, 1, 3, 6, 3, 6, 3, 6, 2, 7, 2, 1, 7, 10, 2]
rules = MapIndexed(Rule, testlist)
T Take(rules, 3) == [1 => [1], 4 => [2], 5 => [3]]
un = Union(testlist)
T un == [1, 2, 3, 4, 5, 6, 7, 8, 10]
T (un ./ rules) == [[1], [5], [8], [2], [3], [9], [15], [4], [19]]
T Extract(testlist, Sort(un ./ rules)) == [1, 4, 5, 8, 2, 3, 6, 7, 10]
unsortedUnion(x_List) := Extract(x, Sort(Union(x) ./ Dispatch(MapIndexed(Rule, x))))
T unsortedUnion(testlist) == [1, 4, 5, 8, 2, 3, 6, 7, 10]
ClearAll(rules, un, unsortedUnion)
# pg 242-244, frequencies
testlist = [11, 17, 16, 6, 8, 12, 17, 3, 18, 1, 13, 14, 2, 15, 19, 16, 19, 11, 4, 4]
frequencies(x_List) := With([un = Union(x)], Module([counters = Array(Function(0), [Length(un)])], (
    Scan(z -> counters[z] += 1, ReplaceAll(x, Dispatch(MapIndexed((u, p) -> Rule(u, First(p)), un))));
    MapIndexed((u, p) -> [u, counters[p[1]]], un))))
frequenciesAlt(x_List) := Map(z -> [First(z), Length(z)], Split(Sort(x)))
T frequencies(testlist) == frequenciesAlt(testlist)
T Take(frequencies(testlist), 4) == [[1, 1], [2, 1], [3, 1], [4, 2]]
T Sort(Tally(testlist)) == frequencies(testlist)
ClearAll(frequencies, frequenciesAlt, testlist)
# pg 244-245, Apply
T Apply(List, a + b + c) == [a, b, c]
T Apply(Plus, a * b * c) == a + b + c
T Apply(Plus, Range(10)) == 55
T Apply(Times, Range(10)) == 3628800
T Apply(Times, Range(1000)) == Factorial(1000)
# Symata shows Sqrt(385) as 5^(1/2)*7^(1/2)*11^(1/2)
tensorNorm(tensor_List) := Sqrt(Apply(Plus, Flatten(tensor^2)))
T tensorNorm(Range(10))^2 == 385
T tensorNorm(Table(i + j, [i, 1, 3], [j, 1, 4]))^2 == 266
ClearAll(tensorNorm)
# pg 246-247, conditions
numlist = Range(10)
T Map(EvenQ, numlist) == [False, True, False, True, False, True, False, True, False, True]
T Apply(And, Map(EvenQ, numlist)) == False
sumListEven(x_List) := Condition(Apply(Plus, x), Apply(And, Map(EvenQ, x)))
T sumListEven([2, 4, 6, 8]) == 20
T Head(sumListEven([2, 4, 6, 7, 8])) == sumListEven
sumList1(x_List) := Condition(Apply(Plus, x), Apply(And, EvenQ(x)))
sumList1(x_List) := Condition(Apply(Times, x), Apply(And, OddQ(x)))
T Length(DownValues(sumList1)) == 2
T [sumList1([2, 4]), sumList1([3, 5])] == [6, 15]
ClearAll(numlist, sumListEven, sumList1)
