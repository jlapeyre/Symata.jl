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
# pg 248-250, words containing given letters
ClearAll(x, a, b, f, g)
wordlist = ["Most", "of", "this", "Part", "assumes", "no", "specific", "prior", "knowledge", "of", "computer",
   "science", "Nevertheless", "some", "of", "it", "ventures", "into", "some", "fairly", "complicated", "issues",
   "You", "can", "probably", "ignore", "these", "issues", "unless", "they", "specifically", "affect",
   "programs", "you", "are", "writing"]
ourword = "fairly"
T Map(z -> MemberQ(Characters(ourword), z), ["a", "k"]) == [True, False]
T Apply(Or, Map(z -> MemberQ(Characters(ourword), z), ["a", "k"]))
T Cases(wordlist, Condition(x_String, Apply(Or, Map(z -> MemberQ(Characters(x), z), ["a", "k"])))) ==
   ["Part", "assumes", "knowledge", "fairly", "complicated", "can", "probably", "specifically", "affect", "programs", "are"]
findWordsWithSymbols(wlist_List, symbols_List) := Cases(wlist, Condition(x_String, Apply(Or, Map(z -> MemberQ(Characters(x), z), symbols))))
T findWordsWithSymbols(wordlist, ["e", "r"]) == ["Part", "assumes", "specific", "prior", "knowledge", "computer",
   "science", "Nevertheless", "some", "ventures", "some", "fairly", "complicated", "issues", "probably", "ignore",
   "these", "issues", "unless", "they", "specifically", "affect", "programs", "are", "writing"]
T MemberQ(Characters(ourword), Alternatives("a", "k"))
T MemberQ(Characters(ourword), Apply(Alternatives, ["a", "k"]))
findWordsWithSymbolsAlt(wlist_List, symbols_List) := Cases(wlist, Condition(x_String, MemberQ(Characters(x), Apply(Alternatives, symbols))))
T findWordsWithSymbolsAlt(wordlist, ["n", "m"]) == ["assumes", "no", "knowledge", "computer", "science", "some",
   "ventures", "into", "some", "complicated", "can", "ignore", "unless", "programs", "writing"]
alphabet = Characters("abcdefghijklmnopqrstuvwxyz")
T findWordsWithSymbols(wordlist, alphabet) == findWordsWithSymbolsAlt(wordlist, alphabet)
ClearAll(wordlist, findWordsWithSymbols, ourword, alphabet, findWordsWithSymbolsAlt)
# pg 251-253, matrix diagonals
testmatr = [[7, 8, 15, 6, 3], [9, 17, 18, 19, 8], [11, 14, 19, 6, 6], [18, 9, 10, 7, 15], [3, 18, 4, 7, 12]]
step1 = MapIndexed((u, p) -> [Apply(Subtract, p), u], testmatr, [2])
T step1[1] == [[0, 7], [-1, 8], [-2, 15], [-3, 6], [-4, 3]]
step2 = Flatten(step1, 1)
T Length(step2) == 25
step3 = Sort(step2, (u, v) -> First(u) > First(v))
# Symata's Sort keeps elements that compare equal in their original order. Mma reverses them here,
# and the book reverses each diagonal again at the end. So the final Map(Reverse, ...) is not needed.
T Take(step3, 6) == [[4, 3], [3, 18], [3, 18], [2, 11], [2, 9], [2, 4]]
step4 = Split(step3, (u, v) -> First(u) == First(v))
T Length(step4) == 9
step5 = Map(z -> z[2], step4, [2])
T step5 == [[3], [18, 18], [11, 9, 4], [9, 14, 10, 7], [7, 17, 19, 7, 12], [8, 18, 6, 15], [15, 19, 6], [6, 8], [3]]
T Part(step4, All, All, 2) == step5
matrixRightDiags(matr_`MatrixQ`) := Condition(Map(z -> z[2], Split(Sort(Flatten(MapIndexed((u, p) -> [Apply(Subtract, p), u], matr, [2]), 1),
       (u, v) -> First(u) > First(v)), (u, v) -> First(u) == First(v)), [2]), Apply(Equal, Dimensions(matr)))
T matrixRightDiags(testmatr) == step5
T Head(matrixRightDiags([[1, 2]])) == matrixRightDiags
ClearAll(step1, step2, step3, step4, step5, testmatr, matrixRightDiags)
# pg 253-254, supplying a sequence of arguments
addFive(x_, y_, z_, t_, s_) := x + y + z + t + s
testlist = [[1, 10, 6], [9, 9, 2], [9, 10, 10], [7, 3, 6]]
g(lst_List) := Condition(addFive(a, lst[1], lst[2], lst[3], b), Length(lst) == 3)
T Map(g, testlist) == [17 + a + b, 20 + a + b, 29 + a + b, 16 + a + b]
T Map(z -> addFive(a, z, b), Take(testlist, 1)) == [addFive(a, [1, 10, 6], b)]
T Map(z -> addFive(a, Apply(Sequence, z), b), testlist) == Map(g, testlist)
# pg 260, Thread with a sequence of lists
T Thread(addFive(a, Apply(Sequence, Transpose(testlist)), b)) == Map(g, testlist)
ClearAll(g)
# pg 255, Apply at level 1
testlist = [[10, 3, 3, 6, 8], [9, 3, 7, 7], [10, 2, 10]]
T Map(z -> Apply(Times, z), testlist) == [4320, 1323, 200]
T Apply(Times, testlist, 1) == [4320, 1323, 200]
T Apply(Times, testlist, [1]) == [4320, 1323, 200]
# pg 257, Thread
ClearAll(f)
T Thread(f(Range(10), Range(11, 20))) == Table(f(i, i + 10), [i, 10])
T Thread(f(Range(3), Range(11, 13), Range(21, 23))) == [f(1, 11, 21), f(2, 12, 22), f(3, 13, 23)]
T Thread(f(Range(3), 1)) == [f(1, 1), f(2, 1), f(3, 1)]
T Thread(f(Range(3), [1, 2])) == f([1, 2, 3], [1, 2])
# pg 257-258, imitating Thread
myThread(Condition(f_(x__List), Apply(Equal, Map(Length, [x])))) := Apply(f, Transpose([x]), 1)
myThread(x_List) := x
T myThread(f(Range(10), Range(11, 20), Range(21, 30))) == Thread(f(Range(10), Range(11, 20), Range(21, 30)))
T myThread([1, 2]) == [1, 2]
ClearAll(myThread)
# pg 258-259
f(x_, y_) := Sin(x + y)
T Thread(f(Range(3), a)) == [Sin(1 + a), Sin(2 + a), Sin(3 + a)]
T Map(z -> f(z, a), Range(3)) == [Sin(1 + a), Sin(2 + a), Sin(3 + a)]
ClearAll(f, addFive, testlist)
# pg 260-262, encoding with rules made by Thread
alphabet = Characters("abcdefghijklmnopqrstuvwxyz")
shifted = RotateRight(alphabet, 10)
T Take(shifted, 3) == ["q", "r", "s"]
coderules = Thread(Rule(alphabet, shifted))
T Take(coderules, 2) == ["a" => "q", "b" => "r"]
message = "never say never"
T (Characters(message) ./ coderules) == ["d", "u", "l", "u", "h", " ", "i", "q", "o", " ", "d", "u", "l", "u", "h"]
encode(mes_String, rules_List) := Apply(StringJoin, Characters(mes) ./ rules)
coded = encode(message, coderules)
T coded == "duluh iqo duluh"
T Reverse("a" => "q") == ("q" => "a")
revrules = Map(Reverse, coderules)
T encode(coded, revrules) == message
ClearAll(alphabet, shifted, coderules, encode, revrules, message, coded)
# pg 262-263, unsorted union with Thread
testlist = [2, 3, 7, 7, 9, 10, 10, 1, 1, 5, 8, 10, 5, 8, 6, 3, 5, 4, 4, 3]
T Take(Thread(Rule(testlist, Range(Length(testlist)))), 3) == [2 => 1, 3 => 2, 7 => 3]
T Take(Thread(Rule(testlist, Map(List, Range(Length(testlist))))), 3) == Take(MapIndexed(Rule, testlist), 3)
unsortedUnionNew(x_List) := Part(x, Sort(Union(x) ./ Dispatch(Thread(Rule(x, Range(Length(x)))))))
T unsortedUnionNew(testlist) == [2, 3, 7, 9, 10, 1, 5, 8, 6, 4]
ClearAll(testlist, unsortedUnionNew)
# pg 264, MapThread
T MapThread(f, [Range(3), Range(11, 13)]) == [f(1, 11), f(2, 12), f(3, 13)]
T MapThread(Times, [Range(10), Range(11, 20)]) == [11, 24, 39, 56, 75, 96, 119, 144, 171, 200]
T Range(10) * Range(11, 20) == MapThread(Times, [Range(10), Range(11, 20)])
# pg 265, Thread evaluates its argument first
T Thread(Times(Range(3), Range(11, 13))) == [11, 24, 39]
# pg 265-267, checking lists for equality
ClearAll(a, b, c, d, e, f, g)
T MapThread(Equal, [[1, 2, 3, 4, 5], [1, 2, 3, 4, 5], [1, 2, 3, 4, 5]]) == [True, True, True, True, True]
T MapThread(Equal, [[1, 2, 10, 4, 5], [1, 2, 3, 4, 5], [1, 2, 3, 4, 5]]) == [True, True, False, True, True]
T Apply(And, MapThread(Equal, [[1, 2, 10, 4, 5], [1, 2, 3, 4, 5], [1, 2, 3, 4, 5]])) == False
listsEqualQ(Condition(lists__List, Apply(Equal, Map(Length, [lists])))) := Apply(And, MapThread(Equal, [lists]))
listsEqualQ(lists__List) := False
T listsEqualQ([1, 2, 3], [1, 2, 3])
T listsEqualQ([1, 2, 3], [1, 2, 4]) == False
T listsEqualQ([1, 2, 3], [1, 2]) == False
T Head(listsEqualQ([1, 2, 3], a, [1, 2, 3])) == listsEqualQ
answer = listsEqualQ([1, 2, 3], a, [1, 2, 3])
a = [1, 2, 3]
T answer
ClearAll(a, answer)
T Equal(Range(10), Range(10), Range(10))
T Apply(And, Map(z -> Apply(Equal, z), Transpose([Range(10), Range(10), Range(10)])))
# pg 267-268
listsEqualQNew(Condition(lists__List, Apply(Equal, Map(Length, [lists])))) :=
    SameQ(Apply(Plus, Flatten(Abs(Map(z -> Apply(Subtract, [lists][z]), Partition(Range(Length([lists])), 2, 1))))), 0)
listsEqualQNew(lists__List) := False
T listsEqualQNew([1, 2, 3], [1, 2, 3], [1, 2, 3])
T listsEqualQNew([1, 2, 3], [1, 2, 4], [1, 2, 3]) == False
ClearAll(listsEqualQ, listsEqualQNew)
# pg 269-271, replacing the main diagonal
matrix = [[10, 3, 6, 9, 4], [4, 8, 2, 2, 6], [5, 9, 5, 5, 2], [4, 3, 6, 9, 3], [5, 7, 2, 3, 7]]
replist = [a, b, c, d, e]
T ReplacePart([1, 2, 3, 4, 5], a, 3) == [1, 2, a, 4, 5]
result = MapThread(ReplacePart, [matrix, replist, Range(5)])
T result == [[a, 3, 6, 9, 4], [4, b, 2, 2, 6], [5, 9, c, 5, 2], [4, 3, 6, d, 3], [5, 7, 2, 3, e]]
T MapIndexed((u, p) -> If(Apply(Equal, p), replist[p[1]], u), matrix, [2]) == result
replaceDiagonal(matrix_`MatrixQ`, replist_List) := Condition(MapThread(ReplacePart, [matrix, replist, Range(Length(replist))]),
     Equal(Length(replist), Apply(Sequence, Dimensions(matrix))))
T replaceDiagonal(matrix, Range(5)^3) == [[1, 3, 6, 9, 4], [4, 8, 2, 2, 6], [5, 9, 27, 5, 2], [4, 3, 6, 64, 3], [5, 7, 2, 3, 125]]
T replaceDiagonal([[1, 2], [3, 4]], [0, 0]) == [[0, 2], [3, 0]]
T Head(replaceDiagonal([[1, 2], [3, 4]], [0, 0, 1])) == replaceDiagonal
T Head(replaceDiagonal([[1, 2, 5], [3, 4, 6]], [0, 0])) == replaceDiagonal
ClearAll(replaceDiagonal, matrix, replist, result)
# pg 271-272, appending to sublists
testlist = [[10, 7], [9, 7, 2], [3, 9, 8, 2, 3], [4, 6, 6, 4]]
addlist = [4, 10, 6, 6]
result = MapThread(Append, [testlist, addlist])
T result == [[10, 7, 4], [9, 7, 2, 10], [3, 9, 8, 2, 3, 6], [4, 6, 6, 4, 6]]
appendSublists(x_List, newelems_List) := Condition(MapThread(Append, [x, newelems]), Length(x) == Length(newelems))
T appendSublists(testlist, addlist) == result
# pg 272, dropping from sublists
T Map(Length, result) == [3, 4, 6, 5]
dellist = [3, 2, 2, 2]
T MapThread(Drop, [result, dellist]) == [[], [2, 10], [8, 2, 3, 6], [6, 4, 6]]
dropFromSublists([sublists__List], dellengths_List) := Condition(MapThread((u, v) -> If(Length(u) < v, [], Drop(u, v)),
    [[sublists], dellengths]), Length([sublists]) == Length(dellengths))
T dropFromSublists(result, [3, 2, 9, 2]) == [[], [2, 10], [], [6, 4, 6]]
# pg 273-274, stricter error checking: the condition is after the rhs
dropFromSublistsStrict([sublists__List], dellengths_List) := Condition(MapThread(Drop, [[sublists], dellengths]),
    And(Length([sublists]) == Length(dellengths), Apply(Sequence, Map(NonNegative, Map(Length, [sublists]) - dellengths))))
dropFromSublistsStrict([sublists__List], dellengths_List) := Condition("Some of the element numbers to delete larger than the corresponding sublist length",
     Length([sublists]) == Length(dellengths))
dropFromSublistsStrict([sublists__List], dellengths_List) := "The nested list and delete lengths list should be of the same length"
T dropFromSublistsStrict([[1, 2, 3], [4, 5, 6], [7, 8, 9]], [1, 2, 3]) == [[2, 3], [6], []]
T StringTake(dropFromSublistsStrict([[1, 2, 3], [4, 5, 6], [7, 8, 9]], [1, 2, 4]), 4) == "Some"
T StringTake(dropFromSublistsStrict([[1, 2, 3], [4, 5, 6], [7, 8, 9]], [1, 2, 3, 4]), 4) == "The "
ClearAll(testlist, addlist, result, appendSublists, dellist, dropFromSublists, dropFromSublistsStrict)
# pg 274-275, rotating sublists
testlist = [[8, 4], [3, 8], [6, 8, 7, 4], [9, 9, 2], [9, 8, 9, 3, 1, 3]]
rotatelist = [6, 4, 4, 2, 5]
T MapThread(RotateRight, [testlist, rotatelist]) == [[8, 4], [3, 8], [6, 8, 7, 4], [9, 2, 9], [8, 9, 3, 1, 3, 9]]
rotateSublists([sublists__List], [rotatenums__Integer]) := Condition(MapThread(RotateRight, [[sublists], [rotatenums]]),
    Length([sublists]) == Length([rotatenums]))
T rotateSublists(testlist, rotatelist) == MapThread(RotateRight, [testlist, rotatelist])
ClearAll(testlist, rotatelist, rotateSublists)
# pg 275-276, imitating Transpose
T MapThread(List, [Range(3), Range(11, 13)]) == [[1, 11], [2, 12], [3, 13]]
myTranspose(x_List) := MapThread(List, x)
perftest = Table(i + j, [i, 20], [j, 30])
T myTranspose(perftest) == Transpose(perftest)
ClearAll(myTranspose, perftest)
# pg 277-278, Inner
T Inner(f, [a, b, c], [d, e, f], g) == g(f(a, d), f(b, e), f(c, f))
T Inner(Times, [a, b, c], [d, e, f], Plus) == a * d + b * e + c * f
T Apply(g, MapThread(f, [[a, b, c], [d, e, f]])) == g(f(a, d), f(b, e), f(c, f))
T Apply(g, Apply(f, Transpose([[a, b, c], [d, e, f]]), 1)) == g(f(a, d), f(b, e), f(c, f))
T Inner(Rule, Range(3), Range(11, 13), List) == [1 => 11, 2 => 12, 3 => 13]
createRules(lhs_List, rhs_List) := Condition(Inner(Rule, lhs, rhs, List), Length(lhs) == Length(rhs))
T createRules(Range(100), Range(101, 200)) == MapThread(Rule, [Range(100), Range(101, 200)])
ClearAll(createRules)
# pg 278-279, comparing two lists
T Inner(Equal, [1, 2, 3, 4, 5, 6], [1, 2, 1, 4, 2, 6], Function(Position([SlotSequence(1)], False))) == [[3], [5]]
compareLists(list1_List, list2_List) := Condition(Inner(SameQ, list1, list2, Function(Position([SlotSequence(1)], False))),
    Length(list1) == Length(list2))
T compareLists([1, 2, 3, 4, 5, 6], [1, 2, 1, 4, 2, 6]) == [[3], [5]]
compareListsAlt(list1_List, list2_List) := Condition(Position(Abs(list1 - list2), _`Positive`), Length(list1) == Length(list2))
T compareListsAlt([1, 2, 3, 4, 5, 6], [1, 2, 1, 4, 2, 6]) == [[3], [5]]
ClearAll(compareLists, compareListsAlt)
# pg 279-280, reconstructing a number from its factors
num = 3628800
factored = FactorInteger(num)
T factored == [[2, 8], [3, 4], [5, 2], [7, 1]]
T Inner(Power, Apply(Sequence, Transpose(factored)), Times) == num
multiplyFactored(fact_List) := Inner(Power, Apply(Sequence, Transpose(fact)), Times)
T multiplyFactored(FactorInteger(100)) == 100
multiplyFactoredAlt(fact_List) := Apply(Times, Apply(Power, fact, 1))
T multiplyFactoredAlt(factored) == num
testfact = FactorInteger(Factorial(50))
T Take(testfact, 3) == [[2, 47], [3, 22], [5, 12]]
T multiplyFactored(testfact) == Factorial(50)
T multiplyFactoredAlt(testfact) == Factorial(50)
ClearAll(num, factored, testfact, multiplyFactored, multiplyFactoredAlt)
# pg 280-282, Outer
T Outer(List, [a, b], [c, d]) == [[[a, c], [a, d]], [[b, c], [b, d]]]
T Outer(List, [a, b], [c, d], [e, f]) == [[[[a, c, e], [a, c, f]], [[a, d, e], [a, d, f]]], [[[b, c, e], [b, c, f]], [[b, d, e], [b, d, f]]]]
T Outer(f, [a, b], [c, d, e]) == [[f(a, c), f(a, d), f(a, e)], [f(b, c), f(b, d), f(b, e)]]
T Outer(f, [1, 2, 3], [4, 5]) == [[f(1, 4), f(1, 5)], [f(2, 4), f(2, 5)], [f(3, 4), f(3, 5)]]
T Flatten(Outer((u, v) -> u * 10 + v, Range(0, 9), Range(0, 9))) == Range(0, 99)
binary = Flatten(Outer(List, Apply(Sequence, Table([0, 1], [5]))), 4)
T Length(binary) == 32
T Take(binary, 3) == [[0, 0, 0, 0, 0], [0, 0, 0, 0, 1], [0, 0, 0, 1, 0]]
T binary[-1] == [1, 1, 1, 1, 1]
functions = [Sin, Cos, Tan, Cot]
args = [0, Pi/6, Pi/4, Pi/2]
values = Outer((u, v) -> v(u), args, functions)
# 1/Sqrt(3) is 3^(-1/2), Tan(Pi/6) is (1/3)*3^(1/2): Symata does not rationalize the first.
T values == [[0, 1, 0, ComplexInfinity], [1/2, Sqrt(3)/2, Sqrt(3)/3, Sqrt(3)], [Sqrt(2)/2, Sqrt(2)/2, 1, 1], [1, 0, ComplexInfinity, 0]]
info = Transpose(Prepend(Transpose(Prepend(values, functions)), Join(["\\"], args)))
T info[1] == ["\\", Sin, Cos, Tan, Cot]
T info[All, 1] == ["\\", 0, Pi/6, Pi/4, Pi/2]
ClearAll(binary, functions, args, values, info, a, b, c, d, e, f, g)
# pg 282-283, grids for interpolation (Interpolation and Plot3D are not tested)
ClearAll(f, g, a, b, c, d, e, x, y)
f(x_, y_) := Sin(2 * Sqrt(x^4 + y^4))
xgrid = Range(0., 2., 0.4)
ygrid = Range(0., 2., 0.5)
T ygrid == [0., 0.5, 1., 1.5, 2.]
vals = Outer((u, v) -> [u, v, f(u, v)], xgrid, ygrid)
T Dimensions(vals) == [6, 5, 3]
T Length(Flatten(vals, 1)) == 30
T Abs(Flatten(vals, 1)[2, 3] - 0.479426) < 10^(-6)
ClearAll(f, xgrid, ygrid, vals)
# pg 285-286, imitating Outer
T Thread(List([a, b, c], d)) == [[a, d], [b, d], [c, d]]
T Map(z -> Thread(g([a, b, c], z)), [d, e, f]) == [[g(a, d), g(b, d), g(c, d)], [g(a, e), g(b, e), g(c, e)], [g(a, f), g(b, f), g(c, f)]]
myOuter(g_, list1_List, list2_List) := Map(z -> Thread(g(z, list2)), list1)
T myOuter(g, [a, b, c], [d, e, f]) == Outer(g, [a, b, c], [d, e, f])
T myOuter(List, Range(15), Range(20)) == Outer(List, Range(15), Range(20))
myOuter1(g_, list1_List, list2_List) := MapThread(Function(Thread(g(SlotSequence(1)))), [list1, Table(list2, [Length(list1)])])
T myOuter1(g, [a, b], [d, e, f]) == [[g(a, d), g(a, e), g(a, f)], [g(b, d), g(b, e), g(b, f)]]
ClearAll(myOuter, myOuter1)
# pg 286-290, ordered subsets
pairs = Flatten(Outer(List, [a, b, c], [a, b, c]), 1)
T pairs == [[a, a], [a, b], [a, c], [b, a], [b, b], [b, c], [c, a], [c, b], [c, c]]
T DeleteCases(pairs, [z_, z_]) == [[a, b], [a, c], [b, a], [b, c], [c, a], [c, b]]
orderedPairs(set_List) := DeleteCases(Flatten(Outer(List, set, set), 1), [z_, z_])
T orderedPairs([a]) == []
T orderedPairs([a, b]) == [[a, b], [b, a]]
T orderedPairs([a, b, c, d]) == [[a, b], [a, c], [a, d], [b, a], [b, c], [b, d], [c, a], [c, b], [c, d], [d, a], [d, b], [d, c]]
orderedSubsets(set_List, order_Integer) := Condition(DeleteCases(Flatten(Outer(List, Apply(Sequence, Table(set, [order]))), order - 1),
     [x___, t_, y___, t_, z___]), order <= Length(set))
orderedSubsets(set_List, order_Integer) := Condition([], order > Length(set))
T orderedSubsets([a, b, c, d], 2) == orderedPairs([a, b, c, d])
T Take(orderedSubsets([a, b, c, d], 3), 3) == [[a, b, c], [a, b, d], [a, c, b]]
T Length(orderedSubsets([a, b, c, d], 4)) == 24
T orderedSubsets([a, b, c, d], 5) == []
T orderedSubsets([a, b, c, d], 7) == []
orderedPairsNew(set_List) := Flatten(MapThread(Drop, [Outer(List, set, set), Map(List, Range(Length(set)))]), 1)
T orderedPairsNew([a, b, c, d]) == orderedPairs([a, b, c, d])
T orderedPairsNew(Range(20)) == orderedPairs(Range(20))
testset = [a, b, c, d]
T Subsets(testset, [3]) == [[a, b, c], [a, b, d], [a, c, d], [b, c, d]]
T Permutations([a, b, c]) == [[a, b, c], [a, c, b], [b, a, c], [b, c, a], [c, a, b], [c, b, a]]
T Take(Flatten(Map(Permutations, Subsets(testset, [3])), 1), 7) == [[a, b, c], [a, c, b], [b, a, c], [b, c, a], [c, a, b], [c, b, a], [a, b, d]]
orderedSubsetsNew(set_List, order_Integer) := Flatten(Map(Permutations, Subsets(set, [order])), 1)
T Sort(orderedSubsetsNew(testset, 3)) == Sort(orderedSubsets(testset, 3))
T Length(orderedSubsetsNew(Range(20), 3)) == 20 * 19 * 18
ClearAll(orderedPairs, orderedPairsNew, orderedSubsets, orderedSubsetsNew, pairs, testset)
# pg 290-291, Outer on nested lists
T Outer(f, [[1, 2], [3, 4]], [[5, 6], [7, 8]])[1, 1] == [[f(1, 5), f(1, 6)], [f(1, 7), f(1, 8)]]
T Outer(f, [[1, 2], [3, 4]], [[5, 6], [7, 8]], 1) == [[f([1, 2], [5, 6]), f([1, 2], [7, 8])], [f([3, 4], [5, 6]), f([3, 4], [7, 8])]]
T Distribute(f([[1, 2], [3, 4]], [[5, 6], [7, 8]]), List) == [f([1, 2], [5, 6]), f([1, 2], [7, 8]), f([3, 4], [5, 6]), f([3, 4], [7, 8])]
# pg 292, Nest, NestList
ClearAll(f, x)
T Nest(f, x, 5) == f(f(f(f(f(x)))))
f(x_) := x^2
T Nest(f, 2, 3) == 256
T NestList(f, 2, 3) == [2, 4, 16, 256]
T NestList(f, x, 3) == [x, x^2, x^4, x^8]
T NestList(z -> z^2, 2, 3) == [2, 4, 16, 256]
ClearAll(f)
# pg 293, imitating Nest
myNest(f_, x_, n_Integer) := Module([var = x], (Do(var = f(var), [n]); var))
T myNest(f, x, 5) == f(f(f(f(f(x)))))
T myNest(z -> z^2, x, 4) == x^16
T myNest(z -> z^1.001, 2, 100) == Nest(z -> z^1.001, 2, 100)
T Abs(Nest(z -> z^1.001, 2, 100) - 2.15116) < 10^(-5)
ClearAll(myNest)
# pg 294-296, square roots
T Abs(NestList(z -> (z + 3/z)/2, 5., 5)[3] - 1.93571) < 10^(-5)
result = Nest(z -> (z + 3/z)/2, 5., 5)
T Abs(result^2 - 3) < 2 * 10^(-9)
mySquareRoot(number_`NumericQ`, iternum_Integer`Positive`) := Nest(z -> (z + number/z)/2, 1., iternum)
T NumericQ(Pi)
T Map(NumberQ, [Pi, 2]) == [False, True]
reslist = Map(z -> mySquareRoot(z, 5), Range(10))
T Max(Abs(reslist^2 - Range(10))) < 10^(-7)
iterFun(number_`NumericQ`) := z -> (z + number/z)/2
mySquareRootNew(number_`NumericQ`, iternum_Integer`Positive`) := Nest(iterFun(number), 1., iternum)
T Abs(mySquareRootNew(2, 5) - 1.41421) < 10^(-5)
T Abs(iterFun(2)(1.4) - 1.41429) < 10^(-5)
# SubValues
iterFunSV(number_`NumericQ`)(x_`NumericQ`) := (x + number/x)/2
T iterFunSV(2)(1.4) == iterFun(2)(1.4)
T Nest(iterFunSV(2), 1., 5) == mySquareRootNew(2, 5)
fn = iterFun(5)
T Map(fn, Range(10)) == [3, 9/4, 7/3, 21/8, 3, 41/12, 27/7, 69/16, 43/9, 21/4]
T [iterFunSV(5), iterFunSV(5)(3)] == [iterFunSV(5), 7/3]
ClearAll(result, reslist, mySquareRoot, mySquareRootNew, iterFun, iterFunSV, fn)
# pg 296-297, Hermite polynomials
ourHermiteH(n_Integer, x_) := Expand((-1)^n * Exp(x^2) * Nest(z -> D(z, x), Exp(-x^2), n))
T Map(z -> ourHermiteH(z, x), Range(0, 3)) == [1, 2x, -2 + 4x^2, -12x + 8x^3]
T Map(z -> HermiteH(z, x), Range(0, 3)) == Map(z -> ourHermiteH(z, x), Range(0, 3))
# The book's ourHermiteList multiplies the k-th derivative by (-1)^n for all k, not (-1)^k.
ourHermiteList(n_Integer, x_) := Expand((-1)^n * Exp(x^2) * NestList(z -> D(z, x), Exp(-x^2), n))
T ourHermiteList(5, x) == [-1, 2x, 2 - 4x^2, -12x + 8x^3, -12 + 48x^2 - 16x^4, 120x - 160x^3 + 32x^5]
ClearAll(ourHermiteH, ourHermiteList)
# pg 297-300, sorting with Nest
testlist = [3, 8, 4, 7, 7, 7, 4, 3, 8, 9]
iterSort([sorted_List, unsorted_List]) := Module([max = Max(unsorted), pos], (
    pos = Position(unsorted, max, 1, 1);
    [Append(sorted, max), Delete(unsorted, pos)]))
T Nest(iterSort, [[], testlist], 3) == [[9, 8, 8], [3, 4, 7, 7, 7, 4, 3]]
T Nest(iterSort, [[], testlist], Length(testlist)) == [[9, 8, 8, 7, 7, 7, 4, 4, 3, 3], []]
T Nest(iterSort, [[], testlist], Length(testlist) + 1) == [[9, 8, 8, 7, 7, 7, 4, 4, 3, 3, -Infinity], []]
T Max([]) == -Infinity
# Unlike in the book, Symata puts this rule before the general one: [] is more specific than unsorted_List.
iterSort([sorted_List, []]) := [sorted, []]
T Nest(iterSort, [[], testlist], Length(testlist) + 1) == [[9, 8, 8, 7, 7, 7, 4, 4, 3, 3], []]
ClearAll(iterSort)
iterSort([sorted_List, unsorted_List]) := Module([max = Max(unsorted), pos], (
    pos = Position(unsorted, max, 1, 1);
    [Append(sorted, max), Delete(unsorted, pos)]))
# A definition with a Condition is put before the same definition without one.
iterSort([sorted_List, unsorted_List]) := Condition([sorted, []], unsorted === [])
T Length(DownValues(iterSort)) == 2
T Head(DownValues(iterSort)[1, 2]) == Condition
T Nest(iterSort, [[], testlist], Length(testlist) + 1) == [[9, 8, 8, 7, 7, 7, 4, 4, 3, 3], []]
T Take(NestList(iterSort, [[], testlist], Length(testlist) + 1), 3) == [[[], [3, 8, 4, 7, 7, 7, 4, 3, 8, 9]], [[9], [3, 8, 4, 7, 7, 7, 4, 3, 8]], [[9, 8], [3, 4, 7, 7, 7, 4, 3, 8]]]
ourSort(sortme_List) := First(Nest(iterSort, [[], sortme], Length(sortme)))
T ourSort(Range(10)) == Range(10, 1, -1)
ClearAll(ourSort, iterSort, testlist, a, b, c, d, e, f, g, x, y)
# pg 301-303, NestWhile and NestWhileList
testlist = [3, 2, -9, 0, 5, 3, -6, -1, -7, 0, -3, 0, -8, -7, -1]
T NestWhile(x -> Drop(x, 1), testlist, x -> NonNegative(First(x))) == [-9, 0, 5, 3, -6, -1, -7, 0, -3, 0, -8, -7, -1]
T NestWhile(Function(Drop(Slot(1), 1)), testlist, Function(NonNegative(First(Slot(1))))) == [-9, 0, 5, 3, -6, -1, -7, 0, -3, 0, -8, -7, -1]
testFun(n_Integer) := Module([m = 1], NestWhile(x -> Drop(x, 1), Range(n), x -> Increment(m) < n))
T testFun(10) == [10]
testFun1(n_Integer) := Module([start = Range(n)], (Do(start = Drop(start, 1), [n]); start))
T testFun1(10) == []
T NestWhile(x -> [Prepend(x[1], Mod(x[2], 10)), IntegerPart(x[2]/10)], [[], 7423], x -> x[2] != 0) == [[7, 4, 2, 3], 0]
T NestWhileList(x -> [Prepend(x[1], Mod(x[2], 10)), IntegerPart(x[2]/10)], [[], 7423], x -> x[2] != 0) == [[[], 7423], [[3], 742], [[2, 3], 74], [[4, 2, 3], 7], [[7, 4, 2, 3], 0]]
ourFromDigits(num_Integer, base_Integer) := First(NestWhile(x -> [Prepend(x[1], Mod(x[2], base)), IntegerPart(x[2]/base)], [[], num], x -> x[2] != 0))
T ourFromDigits(10, 2) == [1, 0, 1, 0]
T ourFromDigits(120, 10) == [1, 2, 0]
T ourFromDigits(120, 2) == [1, 1, 1, 1, 0, 0, 0]
ClearAll(testlist, testFun, testFun1, ourFromDigits)
# pg 303, the test gets the 3 most recent results
res = NestWhileList(Function(RandomInteger([1, 10])), 0, Function(Plus(SlotSequence()) < 20), 3)
T Total(Take(res, -3)) >= 20 && Length(res) >= 4
T Module([n = 1, lst = Range(15, 25)], NestWhileList(Function(lst[Increment(n)]), 0, Function(Plus(Slot(1)) < 20), 3)) == [0, 15, 16, 17, 18, 19, 20, 21, 22]
ClearAll(res)
# pg 304-306, poker hands
cards = [2, 3, 4, 5, 6, 7, 8, 9, 10, J, Q, K, A]
With([ourcards = cards], randomCard(_) := ourcards[RandomInteger([1, 13])])
# The value of cards is in the definition, not the symbol
T FreeQ(DownValues(randomCard), ourcards) && ! FreeQ(DownValues(randomCard), K)
T Complement(Map(randomCard, Range(20)), cards) == []
pairPattern = Alternatives([a_, a_, b_, c_, d_], [b_, a_, a_, c_, d_], [b_, c_, a_, a_, d_], [b_, c_, d_, a_, a_])
threePattern = Alternatives([a_, a_, a_, b_, c_], [b_, a_, a_, a_, c_], [b_, c_, a_, a_, a_])
generateCardSequence(cardpattern_) := Rest(NestWhileList(randomCard, [], Function(Not(MatchQ(Sort([SlotSequence()]), cardpattern))), 5))
res = generateCardSequence(pairPattern)
# As in the book, the initial [] is one of the 5 values tested at first
T MatchQ(Sort(Take(Prepend(res, []), -5)), pairPattern)
listAverage(x_List) := N(Total(x)/Length(x))
probEstimate(pattern_, numseqs_Integer`Positive`) := 5/listAverage(Table(Length(generateCardSequence(pattern)), [numseqs]))
T 0.5 < probEstimate(pairPattern, 200) < 1.2
ClearAll(cards, randomCard, pairPattern, threePattern, generateCardSequence, listAverage, probEstimate, res, a, b, c, d)
# pg 307-309, distinct random numbers
testlist = [5, 6, 7, 10, 4, 9, 3, 2, 5, 4, 4, 4, 3, 1, 10]
unsortedUnion(x_List) := Extract(x, Sort(ReplaceAll(Union(x), Dispatch(MapIndexed(Rule, x)))))
T unsortedUnion(testlist) == [5, 6, 7, 10, 4, 9, 3, 2, 1]
randomNums(numrange_List, n_Integer) := NestWhile(x -> unsortedUnion(Append(x, RandomInteger(numrange))), [], x -> Length(x) < n)
T Length(Union(randomNums([1, 15], 10))) == 10
randomNumsBetter(numrange_List, n_Integer, updatenum_Integer:100) := Take(NestWhile(x -> unsortedUnion(Join(x, Table(RandomInteger(numrange), [updatenum]))), [], x -> Length(x) < n), n)
T Length(Union(randomNumsBetter([1, 1000], 300))) == 300
T Length(Union(randomNumsBetter([1, 1000], 300, 500))) == 300
randomNumsOrdered(numrange_List, n_Integer, updatenum_Integer:100) := With([range = numrange], Take(NestWhile(x -> Union(Join(x, Array(y -> RandomInteger(range), [updatenum]))), [], x -> Length(x) < n), n))
T Length(Union(randomNumsOrdered([1, 1000000], 30000, 7000))) == 30000
ClearAll(testlist, unsortedUnion, randomNums, randomNumsBetter, randomNumsOrdered)
# pg 309-310, Collatz sequence
c(n_`OddQ`) := 3 * n + 1
c(n_`EvenQ`) := n/2
collatzSequence(1) = [1]
collatzSequence(n_) := Prepend(collatzSequence(c(n)), n)
T collatzSequence(99) == [99, 298, 149, 448, 224, 112, 56, 28, 14, 7, 22, 11, 34, 17, 52, 26, 13, 40, 20, 10, 5, 16, 8, 4, 2, 1]
T Length(collatzSequence(2^999)) == 1000
colSequence(q_Integer) := NestWhileList(c, q, x -> x != 1)
T colSequence(99) == collatzSequence(99)
T Length(colSequence(2^9999)) == 10000
ClearAll(c, collatzSequence, colSequence)
# pg 311-314, building patterns for poker hands
T Apply(Alternatives, Map(x -> RotateRight([a_, a_, b_, c_, d_], x), Range(0, 3))) == Alternatives([a_, a_, b_, c_, d_], [d_, a_, a_, b_, c_], [c_, d_, a_, a_, b_], [b_, c_, d_, a_, a_])
T Apply(Alternatives, Map(x -> RotateRight([a_, a_, b_, b_, c_], x), Range(1, 5, 2))) == Alternatives([c_, a_, a_, b_, b_], [b_, b_, c_, a_, a_], [a_, a_, b_, b_, c_])
distinctPartitions(n_Integer) := Block([fn], (fn(x_List, 0) := x; fn(x_List, num_Integer) := Map(y -> fn(Flatten([x, y]), num - y), Range(num, If(x === [], 1, x[-1]), -1)); Sort(Cases(fn([], n), [__Integer], Infinity), (u, v) -> Length(u) < Length(v))))
# Mma puts [1, 4] before [2, 3]: see Sort(list, p) in dev/shifrin_survey.md
T Rest(distinctPartitions(5)) == [[2, 3], [1, 4], [1, 2, 2], [1, 1, 3], [1, 1, 1, 2], [1, 1, 1, 1, 1]]
patternVars(partition_List, vars_List) := Flatten(Map(i -> Table(vars[i], [partition[i]]), Range(Length(partition))))
T patternVars([1, 1, 3], [u, v, w]) == [u, v, w, w, w]
T Map(p -> patternVars(p, [u, v, w]), Permutations([1, 1, 3])) == [[u, v, w, w, w], [u, v, v, v, w], [u, u, u, v, w]]
makePattern(varcomb_List) := With([varc = varcomb], Thread(Pattern(varc, Blank())))
T makePattern([u, v, w, w]) == [u_, v_, w_, w_]
getTotalPattern(partition_List) := Module([vars], (vars = Table(Unique(), [Length(partition)]); (z -> Apply(If(Length(z) == 1, Identity, Alternatives), z))(Map(p -> makePattern(patternVars(p, vars)), Permutations(partition)))))
T Map(x -> Head(getTotalPattern(x)), distinctPartitions(5)) == [List, Alternatives, Alternatives, Alternatives, Alternatives, Alternatives, List]
T Map(x -> Length(getTotalPattern(x)), Rest(Most(distinctPartitions(5)))) == [2, 2, 3, 3, 4]
T MatchQ([3, 5, 5, 5, 9], getTotalPattern([1, 3, 1]))
T ! MatchQ([3, 5, 5, 6, 9], getTotalPattern([1, 3, 1]))
ClearAll(distinctPartitions, patternVars, makePattern, getTotalPattern, u, v, w)
# pg 314-318, Fibonacci numbers
fib(0) := 1
fib(1) := 1
fib(n_Integer) := fib(n - 1) + fib(n - 2)
T Map(fib, Range(0, 20)) == [1, 1, 2, 3, 5, 8, 13, 21, 34, 55, 89, 144, 233, 377, 610, 987, 1597, 2584, 4181, 6765, 10946]
fib1(0) = fib2(0, [])
fib1(1) = fib2(1, [])
fib1(n_Integer) := Condition(fib2(n, [fib1(n - 1), fib1(n - 2)]), n >= 2)
expr = fib1(7)
patterns = Map(x -> fib2(x, __), Range(0, 7))
T Map(x -> [ReplaceAll(x, RuleDelayed(fib2(a_, __), fib2(a))), Count([expr], x, Infinity)], patterns) == [[fib2(0), 8], [fib2(1), 13], [fib2(2), 8], [fib2(3), 5], [fib2(4), 3], [fib2(5), 2], [fib2(6), 1], [fib2(7), 1]]
T ToString(ReplaceAll(ReplaceAll(fib1(3), List => Sequence), [RuleDelayed(fib2(x_, y__), x(y)), RuleDelayed(fib2(x_), x)])) == "3(2(1,0),1)"
fibProc(n_Integer) := Module([prev, prprev, i, temp], (For(prev = prprev = i = 1, i < n, Increment(i), (temp = prprev; prprev = prev; prev = prev + temp)); prev))
T fibProc(7) == 21
fibProcList(n_Integer) := Module([prev, prprev, i, temp, reslist = Table(0, [n])], (For(prev = prprev = reslist[1] = i = 1, i < n, Increment(i), (temp = prprev; prprev = reslist[i + 1] = prev; prev = prev + temp)); reslist))
fibList(max_Integer) := Module([a = 0], Drop(NestWhileList(x -> a + x, 1, Function((a = Slot(1)) < max), 2), -2))
T fibList(1000000) == fibProcList(30)
T fibProcList(30)[-1] == 832040
ClearAll(fib, fib1, fib2, expr, patterns, fibProc, fibProcList, fibList, a, x, y)
# pg 320-322, Fold and FoldList
T Fold(f, x, [a, b, c]) == f(f(f(x, a), b), c)
T FoldList(Plus, 0, [a, b, c, d, e]) == [0, a, a + b, a + b + c, a + b + c + d, a + b + c + d + e]
T FoldList(Plus, 0, Range(100))[-1] == 5050
splitIntervals(x_List, [lengths__Integer`NonNegative`]) := Condition((z -> Transpose([Most(z), Rest(z) - 1]))(FoldList(Plus, 1, [lengths])), Total([lengths]) == Length(x))
T splitIntervals(Range(10), [2, 3, 5]) == [[1, 2], [3, 5], [6, 10]]
T Head(splitIntervals(Range(10), [2, 3, 4])) == splitIntervals
splitList(x_List, [lengths__Integer`NonNegative`]) := Condition(Map(y -> Take(x, y), splitIntervals(x, [lengths])), Total([lengths]) == Length(x))
T splitList(Range(20), [2, 1, 5, 6, 2, 4]) == [[1, 2], [3], [4, 5, 6, 7, 8], [9, 10, 11, 12, 13, 14], [15, 16], [17, 18, 19, 20]]
T Map(Length, splitList(Range(Total(Range(100))), Range(100))) == Range(100)
ourFactorial(n_Integer`NonNegative`) := Fold(Times, 1, Range(n))
T Map(ourFactorial, Range(10)) == Rest(FoldList(Times, 1, Range(10)))
T ourFactorial(10) == 3628800
ClearAll(splitIntervals, splitList, ourFactorial)
# pg 323, imitating FromDigits
T Fold(Function(Slot(1)*10 + Slot(2)), 0, [2, 4, 5, 2, 3]) == 24523
ourFromDigits(digits_List) := Fold(Function(Slot(1)*10 + Slot(2)), 0, digits)
ourFromDigits(digits_List, base_Integer`Positive`) := Fold(Function(Slot(1)*base + Slot(2)), 0, digits)
T ourFromDigits([2, 4, 5, 2, 3]) == FromDigits([2, 4, 5, 2, 3]) == 24523
T ourFromDigits([1, 0, 0, 1], 2) == FromDigits([1, 0, 0, 1], 2) == 9
ourFromDigitsAlt(digits_List, base_Integer:10) := Fold((u, v) -> u*base + v, 0, digits)
T ourFromDigitsAlt([2, 4, 5, 2, 3]) == 24523
T ourFromDigitsAlt([1, 0, 0, 1], 2) == 9
ClearAll(ourFromDigits, ourFromDigitsAlt)
# pg 324-325, powers of a differential operator
oper(expr_) := Function(Slot(1) * expr + D(expr, Slot(1)))
T oper(Sin(x))(x) == Cos(x) + x*Sin(x)
T oper(Sin(x))(y) == y*Sin(x)
operPower(oper_, f_, n_Integer`NonNegative`) := Module([x], Function(ReplaceAll(Fold(Function(oper(Slot(1))(Slot(2))), f(x), Table(x, [n])), x => Slot(1))))
T operPower(oper, Sin, 0)(x) == Sin(x)
T operPower(oper, Sin, 1)(x) == Cos(x) + x*Sin(x)
T operPower(oper, Sin, 2)(x) == x*Cos(x) + x*(Cos(x) + x*Sin(x)) == x * (x * Sin(x) + D(Sin(x), x)) + D(x * Sin(x) + D(Sin(x), x), x)
T operPower(oper, Function(Slot(1)^2), 3)(x) == 8x + x^3 + x*(2 + 3*x^2) + x*(2 + 3*x^2 + x*(2x + x^3))
ClearAll(oper, operPower)
# pg 325-327, autocorrelated random walks
randomStep(p_Real, previous::(1 | -1)) := Condition((z -> If(previous == 1, z, -z))(Switch(p - RandomReal(), _`Negative`, -1, _`NonNegative`, 1)), 0 <= p <= 1)
steps = NestList(z -> randomStep(0.7, z), 1, 40)
T Length(steps) == 41 && Complement(steps, [-1, 1]) == []
trajectory = FoldList(Plus, 0, steps)
T Length(trajectory) == 42 && Max(Abs(Differences(trajectory))) == 1
T Union(Rest(NestList(z -> randomStep(0.0, z), 1, 10))) == [-1, 1]
T Union(NestList(z -> randomStep(1.0, z), 1, 10)) == [1]
ClearAll(randomStep, steps, trajectory)
# pg 327-330, linked lists
testlist = [5, 11, 10, 14, 5, 12, 15, 10, 6, 12]
T FoldList(Append, [], testlist)[[1, 2, 3, -1]] == [[], [5], [5, 11], testlist]
T Length(Fold(Append, [], Range(2000))) == 2000
ll1 = Fold((u, v) -> [v, u], [], Reverse([a, b, c, d]))
T ll1 == [a, [b, [c, [d, []]]]]
ll2 = Fold((u, v) -> h(v, u), h(), Reverse([a, b, c, d]))
T ll2 == h(a, h(b, h(c, h(d, h()))))
T Flatten(ll1) == [a, b, c, d]
T Flatten(ll2, Infinity, h) == h(a, b, c, d)
toLinkedList(x_List) := Fold((u, v) -> [v, u], [], Reverse(x))
T Flatten(toLinkedList(Range(2000))) == Range(2000)
ll1 = toLinkedList(Range(5))
ll2 = toLinkedList(Range(6, 10))
ll3 = toLinkedList(Range(11, 15))
T Level(ll2, [-2]) == [[]]
T Map(Function(ll2), ll1, [-2]) == toLinkedList(Range(10))
lljoin(x_List, y_List) := Map(Function(y), x, [-2])
lljoin(x__List) := Fold(lljoin, [], [x])
T lljoin(ll1, ll2, ll3) == toLinkedList(Range(15))
ClearAll(testlist, ll1, ll2, ll3, toLinkedList, lljoin, h)
# pg 330, Fold with a list as the second argument
testlist = [60, 14, 18, 99, 24, 25, 69, 80, 4, 41]
changeList = [[c, 2], [b, 5], [c, 4], [c, 7], [c, 2], [b, 5], [d, 2], [c, 8], [c, 6], [a, 1]]
T FoldList((u, v) -> ReplacePart(u, Apply(Sequence, v)), testlist, changeList)[-1] == [a, d, 18, c, b, c, c, c, 4, 41]
T Fold((u, v) -> ReplacePart(u, Apply(Sequence, v)), testlist, Take(changeList, 3)) == [60, c, 18, c, b, 25, 69, 80, 4, 41]
ClearAll(testlist, changeList, a, b, c, d, e, f, x, y)
# pg 331-332, running mean and standard deviation with FoldList
averIter(prevaver_, n_, newel_) := n/(n + 1)*prevaver + 1/(n + 1)*newel
T Module([n = 0], FoldList((u, v) -> averIter(u, Increment(n), v), 0, Range(5))) == [0, 1, 3/2, 2, 5/2, 3]
sigmaIter([prevaver_, prevsigma_], nold_Integer, newel_) := Module([newaver, newsigma], (newaver = averIter(prevaver, nold, newel); newsigma = Sqrt(1/(nold + 1)*((nold*prevsigma^2) + nold/(nold + 1)*(prevaver - newel)^2)); [newaver, newsigma]))
meanSt(x_List) := Total(x)/Length(x)
sigmaSt(x_List) := Sqrt(Total((x - meanSt(x))^2)/Length(x))
meanAndSigmaAccumulative(x_List) := Module([n = 0], Rest(FoldList((u, v) -> sigmaIter(u, Increment(n), v), [0, 0], x)))
T meanAndSigmaAccumulative(Range(5)) == [[1, 0], [3/2, 1/2], [2, Sqrt(2/3)], [5/2, Sqrt(5)/2], [3, Sqrt(2)]]
T Map(x -> [meanSt(x), sigmaSt(x)], Map(Range, Range(5))) == meanAndSigmaAccumulative(Range(5))
T Map(x -> [meanSt(x), sigmaSt(x)], Map(Range, Range(50))) == meanAndSigmaAccumulative(Range(50))
ClearAll(averIter, sigmaIter, meanSt, sigmaSt, meanAndSigmaAccumulative, n)
# pg 333-339, Gram-Schmidt orthogonalization
vec1 = [a1, b1, c1]
vec2 = [a2, b2, c2]
T Dot(vec1, vec2) == a1*a2 + b1*b2 + c1*c2
T α*vec1 + β*vec2 == [a1*α + a2*β, b1*α + b2*β, c1*α + c2*β]
oneStepOrtogonalize(vec_List, []) := vec
oneStepOrtogonalize(vec_List, vecmat_`MatrixQ`) := Fold((u, v) -> u - Dot(vec, v)/Dot(v, v)*v, vec, vecmat)
T oneStepOrtogonalize([1, 1, 2], [[1, 0, 0], [0, 0, 1]]) == [0, 1, 0]
startVectors = [[1, 2, 3], [5, 2, 7], [3, 5, 1]]
result = Fold((u, v) -> Append(u, oneStepOrtogonalize(v, u)), [], startVectors)
T result == [[1, 2, 3], [20/7, -16/7, 4/7], [7/3, 7/3, -7/3]]
T Outer(Dot, result, result, 1) == [[14, 0, 0], [0, 96/7, 0], [0, 0, 49/3]]
GSOrthogonalize(startvecs_`MatrixQ`) := Fold((u, v) -> Append(u, oneStepOrtogonalize(v, u)), [], startvecs)
T GSOrthogonalize([[1, 2], [5, 3], [4, 7]]) == [[1, 2], [14/5, -7/5], [0, 0]]
normalize(vec_List) := vec/Sqrt(Dot(vec, vec))
GSOrthoNormalize(startvecs_`MatrixQ`) := Map(normalize, GSOrthogonalize(startvecs))
newresult = GSOrthoNormalize(startVectors)
T Simplify(Outer(Dot, newresult, newresult, 1)) == IdentityMatrix(3)
randomOrthogonal(n_Integer`Positive`) := GSOrthoNormalize(NestWhile(x -> Array(y -> RandomReal(), [n, n]), [[0]], x -> Det(x) === 0))
ro = randomOrthogonal(5)
# Classical Gram-Schmidt loses precision on ill-conditioned random matrices: a loose tolerance
T Max(Abs(Flatten(Dot(ro, Transpose(ro)) - IdentityMatrix(5)))) < 10^(-6)
ClearAll(vec1, vec2, oneStepOrtogonalize, startVectors, result, GSOrthogonalize, normalize, GSOrthoNormalize, newresult, randomOrthogonal, ro)
# pg 339-340, local maxima with FoldList
lst = [12, 13, 33, 20, 22, 12, 10, 15, 1, 17, 31, 21, 38, 7, 36, 31, 35, 14, 1, 15, 20, 13, 25, 2, 1]
localMaxListProc(x_List) := Module([i, temp, len = Length(x), reslist, solctr], (For(( reslist = Table(Null, [len]); temp = 0; i = solctr = 1), i <= len, Increment(i), If(temp < x[i], reslist[Increment(solctr)] = temp = x[i])); Drop(reslist, -(len - solctr + 1))))
T localMaxListProc(lst) == [12, 13, 33, 38]
localMaxList(x_List) := Union(Rest(FoldList(Max, -Infinity, x)))
T localMaxList(lst) == [12, 13, 33, 38]
T FoldList(Max, -Infinity, lst)[[1, 2, 3, 4, 13, 14]] == [-Infinity, 12, 13, 33, 33, 38]
testlst = Table(RandomInteger([1, 20000]), [500])
T localMaxListProc(testlst) == localMaxList(testlst)
ClearAll(lst, testlst, localMaxListProc, localMaxList)
# pg 342-344, FixedPoint
c(n_`OddQ`) := 3*n + 1
c(n_`EvenQ`) := n/2
colSequence(q_Integer) := NestWhileList(c, q, x -> x != 1)
colSequenceFP(q_Integer) := Drop(FixedPointList(x -> If(x != 1, c(x), 1), q), -1)
T colSequenceFP(233) == colSequence(233)
T Length(colSequenceFP(233)) == 84
testlist = [7, 5, 4, 7, 6, -2, 2, -5, 0, 8, 6, -2, -4, 10, 10]
T FixedPoint(x -> If(Negative(First(x)), x, Drop(x, 1)), testlist) == [-2, 2, -5, 0, 8, 6, -2, -4, 10, 10]
T Length(FixedPointList(x -> (x + 3/x)/2, 5.0)) == 8
T Abs(FixedPoint(x -> (x + 3/x)/2, 5.0) - Sqrt(3.0)) < 10^(-15)
# pg 345, exact arithmetic never reaches a fixed point; a limit on the iterations stops it
T FixedPointList(x -> (x + 3/x)/2, 5, 3) == [5, 14/5, 271/140, 132241/75880]
T Length(FixedPointList(x -> (x + 3/x)/2, 5, 7)) == 8
ClearAll(c, colSequence, colSequenceFP, testlist)
# pg 345-348, merging overlapping intervals
mergeIntervals(ints_List) := ReplaceRepeated(ints, RuleDelayed([e___, [a_, b_], [c_, d_], f___], Condition([e, [a, Max(b, d)], f], c <= b)))
T mergeIntervals([[1, 3], [2, 4], [5, 7], [6, 8], [7, 9]]) == [[1, 4], [5, 9]]
T Split([[1, 3], [2, 4], [5, 7], [6, 8], [7, 9]], (u, v) -> u[2] >= v[1]) == [[[1, 3], [2, 4]], [[5, 7], [6, 8], [7, 9]]]
T Map(x -> Sort(Flatten(x))[[1, -1]], Split([[5, 9], [6, 7], [8, 10]], (u, v) -> u[2] >= v[1])) == [[5, 9], [8, 10]]
mergeIntsOneStep(ints_List) := Map(x -> Part(Sort(Flatten(x)), [1, -1]), Split(ints, (u, v) -> u[2] >= v[1]))
mergeInts(ints_List) := FixedPoint(mergeIntsOneStep, ints)
T mergeInts([[1, 3], [2, 4], [5, 7], [6, 8], [7, 9]]) == [[1, 4], [5, 9]]
T mergeInts([[5, 9], [6, 7], [8, 10]]) == [[5, 10]]
randomIntervals(min_Integer, max_Integer, maxrange_Integer`Positive`, intnum_Integer`Positive`) := Module([x], Sort(Table([x = RandomInteger([min, max]), x + RandomInteger([1, maxrange])], [intnum]), (u, v) -> u[1] < v[1]))
testints = randomIntervals(1, 1000, 15, 100)
T mergeIntervals(testints) == mergeInts(testints)
ClearAll(mergeIntervals, mergeIntsOneStep, mergeInts, randomIntervals, testints)
# pg 348-349, local maxima with FixedPoint
tlist = [11, 6, 28, 21, 10, 9, 7, 22, 6, 37, 20, 5, 27, 30, 7, 3, 19, 35, 30, 8]
T Split(tlist, GreaterEqual) == [[11, 6], [28, 21, 10, 9, 7], [22, 6], [37, 20, 5], [27], [30, 7, 3], [19], [35, 30, 8]]
T FixedPoint(Function(Map(First, Split(Slot(1), GreaterEqual))), tlist) == [11, 28, 37]
ClearAll(tlist)
# pg 350-353, Through and Operate
T Through(p(f, g, h)(x)) == p(f(x), g(x), h(x))
T Through((Sin*Cos)(x)) == Cos(x)*Sin(x)
T Through([f1, f2, f3](x)) == [f1(x), f2(x), f3(x)]
T Sin/Cos === Times(Power(Cos, -1), Sin)
T Map(y -> If(Head(y) === Symbol, y(x), y), Sin/Cos, [-1]) == Sin(x)/Cos(x)
ineq(x_, y_) := Function(x < Slot(1) <= y)
T Map(ineq(1, 5), [1, 3, 5]) == [False, True, True]
rl = [a, b, c, d, e, f]
pl = [0.1, 0.2, 0.1, 0.15, 0.25, 0.2]
funs = Apply(ineq, Partition(FoldList(Plus, 0, pl), 2, 1), [1])
T Through(funs(0.979687)) == [False, False, False, False, False, True]
T First(Extract(rl, Position(Through(funs(0.979687)), True))) == f
pickObject(objs_List, probs_List) := Condition(First(Extract(objs, Position(Through(Apply(ineq, Partition(FoldList(Plus, 0, probs), 2, 1), [1])(RandomReal())), True))), And(Length(objs) == Length(probs), Apply(Plus, probs) == 1))
T MemberQ(rl, pickObject(rl, pl))
stat = Table(pickObject(rl, pl), [100])
T Total(Map(x -> Count(stat, x), rl)) == 100
T Operate(f, g(x, y)) == f(g)(x, y)
ff(Sin) = Cos
T Operate(ff, Sin(x)) == Cos(x)
ClearAll(ineq, rl, pl, funs, pickObject, stat, ff, p, f, g, h, x, y, f1, f2, f3, a, b, c, d, e)
