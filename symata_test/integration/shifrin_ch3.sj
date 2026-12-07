# Examples from L. Shifrin, "Mathematica Programming: An Advanced Introduction" (2008),
# chapter III, lists (pp. 58-91). Random data in the book is replaced by the values printed there.
# Mma's `f /@ x` is `Map(f, x)`, `lst[[i]]` is `lst[i]`, `i++` is `Increment(i)`.

# pg 58-59, Range, Table
ClearAll(a, b, c, d, e, f, x, i, j, k, testlist, complextestlist)
T List(Sin(x), Cos(x), Tan(x)) == [Sin(x), Cos(x), Tan(x)]
T Range(5) == [1, 2, 3, 4, 5]
T Range(2, 10) == [2, 3, 4, 5, 6, 7, 8, 9, 10]
T Range(2, 11, 3) == [2, 5, 8, 11]
T Range(0, 1, 0.1) == [0., 0.1, 0.2, 0.30000000000000004, 0.4, 0.5, 0.6000000000000001, 0.7000000000000001, 0.8, 0.9, 1.]
T Table(1, [i, 1, 10]) == [1, 1, 1, 1, 1, 1, 1, 1, 1, 1]
T Table(i^2, [i, 1, 10]) == [1, 4, 9, 16, 25, 36, 49, 64, 81, 100]
T Table(i*j, [i, 1, 3], [j, 1, 3]) == [[1, 2, 3], [2, 4, 6], [3, 6, 9]]
T Table(i + j, [i, 1, 4], [j, 1, i]) == [[2], [3, 4], [4, 5, 6], [5, 6, 7, 8]]
T Table(i + j + k, [i, 1, 2], [j, 1, 3], [k, 1, 3]) == [[[3, 4, 5], [4, 5, 6], [5, 6, 7]], [[4, 5, 6], [5, 6, 7], [6, 7, 8]]]
T Table(Sin(i), [i, 1, 10]) == [Sin(1), Sin(2), Sin(3), Sin(4), Sin(5), Sin(6), Sin(7), Sin(8), Sin(9), Sin(10)]

# pg 60
T Table(x^i, [i, 1, 10]) == [x, x^2, x^3, x^4, x^5, x^6, x^7, x^8, x^9, x^10]
T Table(x^(i + j), [i, 1, 3], [j, 1, 3]) == [[x^2, x^3, x^4], [x^3, x^4, x^5], [x^4, x^5, x^6]]
f := i^2
T Table(f, [i, 5]) == [1, 4, 9, 16, 25]
T i == i
T Table(If(i > 3, Return(), i), [i, 10]) == [1, 2, 3, Return(), Return(), Return(), Return(), Return(), Return(), Return()]
ClearAll(f)

# pg 61, Range is universal
T Range(10)^0 == [1, 1, 1, 1, 1, 1, 1, 1, 1, 1]
T Range(10)^2 == [1, 4, 9, 16, 25, 36, 49, 64, 81, 100]
T Map(x -> Range(3)*x, Range(3)) == [[1, 2, 3], [2, 4, 6], [3, 6, 9]]
T Map(x -> Range(x + 1, 2*x), Range(4)) == [[2], [3, 4], [4, 5, 6], [5, 6, 7, 8]]
T Nest(x -> Partition(x, 3, 1), Range(3, 8), 2) == [[[3, 4, 5], [4, 5, 6], [5, 6, 7]], [[4, 5, 6], [5, 6, 7], [6, 7, 8]]]
T Map(Sin, Range(10)) == Table(Sin(i), [i, 1, 10])
T x^Range(10) == [x, x^2, x^3, x^4, x^5, x^6, x^7, x^8, x^9, x^10]

# pg 62, Append
For((testlist = []; i = 1), i <= 10, Increment(i), testlist = Append(testlist, Sin(i)))
T testlist == Sin(Range(10))
ClearAll(i)

# pg 64-66, Part
testlist = Range(10)
complextestlist = Map(Range, Range(5))
T complextestlist == [[1], [1, 2], [1, 2, 3], [1, 2, 3, 4], [1, 2, 3, 4, 5]]
T ToString(FullForm(complextestlist)) == "List(List(1),List(1,2),List(1,2,3),List(1,2,3,4),List(1,2,3,4,5))"
testlist = Range(1, 20, 3)
T testlist == [1, 4, 7, 10, 13, 16, 19]
T testlist[3] == 7
T Part(testlist, 3) == 7
T testlist[[2, 4, 5]] == [4, 10, 13]
T Part(testlist, [2, 4, 5]) == [4, 10, 13]
T testlist[-1] == 19
complextestlist = Map(x -> Range(5*x, 5*x + 4), Range(5))
T complextestlist == [[5, 6, 7, 8, 9], [10, 11, 12, 13, 14], [15, 16, 17, 18, 19], [20, 21, 22, 23, 24], [25, 26, 27, 28, 29]]
T complextestlist[2] == [10, 11, 12, 13, 14]
T complextestlist[[1, 4, 5]] == [[5, 6, 7, 8, 9], [20, 21, 22, 23, 24], [25, 26, 27, 28, 29]]
T complextestlist[1, 1] == 5
T complextestlist[[1, 1]] == [[5, 6, 7, 8, 9], [5, 6, 7, 8, 9]]
T complextestlist[-1] == [25, 26, 27, 28, 29]
T complextestlist[-1, -1] == 29

# pg 66, Extract
T Extract(testlist, 1) == 1
T Extract(complextestlist, 1) == [5, 6, 7, 8, 9]
T Extract(complextestlist, [1, 2]) == 6
T Extract(complextestlist, [[1, 2], [3], [4, 5]]) == [6, [15, 16, 17, 18, 19], 24]

# pg 67, Take and Drop
T Take(testlist, 3) == [1, 4, 7]
T Take(testlist, [2, 4]) == [4, 7, 10]
T Take(testlist, -3) == [13, 16, 19]
T Take(testlist, [-4, -3]) == [10, 13]
T Drop(testlist, 3) == [10, 13, 16, 19]
T Drop(testlist, [2, 4]) == [1, 13, 16, 19]
T Drop(testlist, -3) == [1, 4, 7, 10]
T Drop(testlist, [-4, -3]) == [1, 4, 7, 16, 19]

# pg 68-69, Length, part assignment. The book's random positions are replaced by fixed ones.
T [Length(testlist), Length(complextestlist)] == [7, 5]
T Table(Length(complextestlist[i]), [i, 1, Length(complextestlist)]) == [5, 5, 5, 5, 5]
testlist[5] = a
T testlist == [1, 4, 7, 10, a, 16, 19]
cpos = [5, 3, 5, 3, 4]
For(i = 1, i <= Length(complextestlist), Increment(i), complextestlist[i, cpos[i]] = a)
T complextestlist == [[5, 6, 7, 8, a], [10, 11, a, 13, 14], [15, 16, 17, 18, a], [20, 21, a, 23, 24], [25, 26, 27, a, 29]]
Part(complextestlist, All, 2) = [b, c, d, e, f]
T complextestlist == [[5, b, 7, 8, a], [10, c, a, 13, 14], [15, d, 17, 18, a], [20, e, a, 23, 24], [25, f, 27, a, 29]]
ClearAll(a, cpos, i)

# pg 69-70, ReplacePart
testlist = Range(1, 20, 3)
T ReplacePart(testlist, a, 5) == [1, 4, 7, 10, a, 16, 19]
T testlist == [1, 4, 7, 10, 13, 16, 19]
T ReplacePart(Range(10), a, 5) == [1, 2, 3, 4, a, 6, 7, 8, 9, 10]
T ReplacePart(Range(10), a, [[2], [5], [8]]) == [1, a, 3, 4, a, 6, 7, a, 9, 10]

# pg 70-72, Position
complextestlist = Map(x -> Range(5*x, 5*x + 4), Range(5))
T Position(testlist, 4) == [[2]]
T Position(complextestlist, 12) == [[2, 3]]
T Extract(complextestlist, Position(complextestlist, 10)) == [10]
T Map(Most, Position(complextestlist, 10)) == [[2]]
complextestlist1 = Map(Range, Range(6))
plist = Position(complextestlist1, 4)
T plist == [[4, 4], [5, 4], [6, 4]]
T Extract(complextestlist1, plist) == [4, 4, 4]
T Map(Most, plist) == [[4], [5], [6]]
T Extract(complextestlist1, Map(Most, plist)) == [[1, 2, 3, 4], [1, 2, 3, 4, 5], [1, 2, 3, 4, 5, 6]]
ClearAll(sublistsWithElement)
sublistsWithElement(main_List, elem_) := Extract(main, Map(Most, Position(main, elem)))
T sublistsWithElement(complextestlist1, 5) == [[1, 2, 3, 4, 5], [1, 2, 3, 4, 5, 6]]

# pg 72-74, sublists with an odd number of odd elements
step1list = Position(complextestlist1, _`OddQ`)
T step1list == [[1, 1], [2, 1], [3, 1], [3, 3], [4, 1], [4, 3], [5, 1], [5, 3], [5, 5], [6, 1], [6, 3], [6, 5]]
step2list = Split(step1list, (x, y) -> First(x) == First(y))
T step2list == [[[1, 1]], [[2, 1]], [[3, 1], [3, 3]], [[4, 1], [4, 3]], [[5, 1], [5, 3], [5, 5]], [[6, 1], [6, 3], [6, 5]]]
step3list = Map(First, step2list, [2])
T step3list == [[1], [2], [3, 3], [4, 4], [5, 5, 5], [6, 6, 6]]
step4list = Cases(step3list, Condition(x_List, OddQ(Length(x))))
T step4list == [[1], [2], [5, 5, 5], [6, 6, 6]]
step5list = Union(Flatten(step4list))
T step5list == [1, 2, 5, 6]
oddresult = [[1], [1, 2], [1, 2, 3, 4, 5], [1, 2, 3, 4, 5, 6]]
T complextestlist1[step5list] == oddresult
ClearAll(oddSublists, oddSublistsNew, oddSublistsProc)
oddSublists(x_List) := Part(x, Union(Flatten(Cases(Map(First, Split(Position(x, _`OddQ`), (u, v) -> First(u) == First(v)), [2]), Condition(y_List, OddQ(Length(y)))))))
T oddSublists(complextestlist1) == oddresult
oddSublistsNew(x_List) := Map(z -> If(EvenQ(Count(z, _`OddQ`)), ReplaceAll(z, z => Sequence()), z), x)
T oddSublistsNew(complextestlist1) == oddresult
oddSublistsProc(x_List) := Module([pos = [], ctr, i, j], (For(i = 1, i <= Length(x), Increment(i), (For((j = 1; ctr = 0), j <= Length(x[i]), Increment(j), If(OddQ(x[i, j]), Increment(ctr))); If(OddQ(ctr), AppendTo(pos, i)))); Return(x[pos])))
T oddSublistsProc(complextestlist1) == oddresult
ClearAll(complextestlist1, step1list, step2list, step3list, step4list, step5list, oddresult, oddSublists, oddSublistsNew, oddSublistsProc, plist, sublistsWithElement)

# pg 75-76, Append, Prepend, AppendTo, Delete, Insert
ClearAll(a)
testlist = Range(5)
T Append(testlist, a) == [1, 2, 3, 4, 5, a]
T Prepend(testlist, a) == [a, 1, 2, 3, 4, 5]
T testlist == [1, 2, 3, 4, 5]
testlist = Append(testlist, a)
T testlist == [1, 2, 3, 4, 5, a]
testlist = Range(5)
AppendTo(testlist, a)
T testlist == [1, 2, 3, 4, 5, a]
testlist = Range(3, 15, 2)
T Delete(testlist, 4) == [3, 5, 7, 11, 13, 15]
T Insert(testlist, a, 5) == [3, 5, 7, 9, a, 11, 13, 15]
T testlist == [3, 5, 7, 9, 11, 13, 15]

# pg 77, Partition
testlist = Table(Sqrt(i), [i, 1, 10])
T Partition(testlist, 3) == [[1, Sqrt(2), Sqrt(3)], [2, Sqrt(5), Sqrt(6)], [Sqrt(7), 2*Sqrt(2), 3]]
T Partition(testlist, 7) == [[1, Sqrt(2), Sqrt(3), 2, Sqrt(5), Sqrt(6), Sqrt(7)]]
T Length(Partition(testlist, 7, 1)) == 4
T Partition(testlist, 7, 1)[4] == [2, Sqrt(5), Sqrt(6), Sqrt(7), 2*Sqrt(2), 3, Sqrt(10)]

# pg 78-80, moving average. Apply(Plus, list) adds the sublists elementwise, which gives the
# moving sums, so listAverage of the neighbor lists is the moving average, as the book says.
ClearAll(listAverage, neighborLists, movingAverage, movingAverageProc)
listAverage(x_List) := Apply(Plus, x)/Length(x)
neighborLists(x_List, m_Integer) := Partition(x, Length(x) - 2*m, 1)
T neighborLists(testlist, 1) == [testlist[1:8], testlist[2:9], testlist[3:10]]
T listAverage(neighborLists(testlist, 1)) == Table((testlist[i - 1] + testlist[i] + testlist[i + 1])/3, [i, 2, 9])
movingAverage(x_List, m_Integer) := listAverage(neighborLists(x, m))
avg2 = Table(Apply(Plus, testlist[i - 2:i + 2])/5, [i, 3, 8])
T movingAverage(testlist, 2) == avg2
ClearAll(movingAverage)
movingAverage(x_List, m_Integer) := (y -> Apply(Plus, y)/Length(y))(Partition(x, Length(x) - 2*m, 1))
T movingAverage(testlist, 2) == avg2
movingAverageProc(x_List, m_Integer) := Module([i, j, ln = Length(x), aver, sum], (aver = Table(0, [ln - 2*m]); For(i = m + 1, i <= ln - m, Increment(i), (sum = 0; For(j = i - m, j <= i + m, Increment(j), sum = sum + x[j]); aver[i - m] = sum/(2*m + 1))); aver))
T movingAverageProc(testlist, 2) == avg2
# The book times both on Range(10000). Before Module stopped copying the list (2026-12), the
# procedural version took 71 s.
T movingAverage(Range(1000), 10) == movingAverageProc(Range(1000), 10)
ClearAll(listAverage, neighborLists, movingAverage, movingAverageProc, avg2)

# pg 81, Transpose
testlist = Table(i + j, [i, 1, 2], [j, 1, 3])
T testlist == [[2, 3, 4], [3, 4, 5]]
T Transpose(testlist) == [[2, 3], [3, 4], [4, 5]]
testlist = Table([i, j], [i, 1, 2], [j, 1, 3])
T Transpose(testlist) == [[[1, 1], [2, 1]], [[1, 2], [2, 2]], [[1, 3], [2, 3]]]
names = ["Smith", "Johnson", "Peterson"]
scores = [70, 90, 50]
T Transpose([names, scores]) == [["Smith", 70], ["Johnson", 90], ["Peterson", 50]]
ClearAll(names, scores)

# pg 82, Flatten
testlist = Table([i, j], [i, 1, 2], [j, 1, 3])
T Flatten(testlist) == [1, 1, 1, 2, 1, 3, 2, 1, 2, 2, 2, 3]
T Flatten(testlist, 1) == [[1, 1], [1, 2], [1, 3], [2, 1], [2, 2], [2, 3]]
testlist = Table([i, j, k], [i, 1, 2], [j, 1, 2], [k, 1, 3])
T Flatten(testlist, 1) == [[[1, 1, 1], [1, 1, 2], [1, 1, 3]], [[1, 2, 1], [1, 2, 2], [1, 2, 3]], [[2, 1, 1], [2, 1, 2], [2, 1, 3]], [[2, 2, 1], [2, 2, 2], [2, 2, 3]]]
T Length(Flatten(testlist, 2)) == 12
T Flatten(testlist, 3) == [1, 1, 1, 1, 1, 2, 1, 1, 3, 1, 2, 1, 1, 2, 2, 1, 2, 3, 2, 1, 1, 2, 1, 2, 2, 1, 3, 2, 2, 1, 2, 2, 2, 2, 2, 3]

# pg 83, tensor norm
ClearAll(tensorNorm)
tensorNorm(x_List) := Sqrt(Apply(Plus, Flatten(x^2)))
testmatr = Table(i + j, [i, 1, 3], [j, 1, 3])
T testmatr^2 == [[4, 9, 16], [9, 16, 25], [16, 25, 36]]
T Flatten(testmatr^2) == [4, 9, 16, 9, 16, 25, 16, 25, 36]
T Apply(Plus, Flatten(testmatr^2)) == 156
T tensorNorm(testmatr) == 2*Sqrt(39)
ClearAll(tensorNorm, testmatr)

# pg 84, nested lists instead of Append
For((testlist = []; i = 1), i <= 10, Increment(i), testlist = [testlist, i])
T testlist == [[[[[[[[[[[], 1], 2], 3], 4], 5], 6], 7], 8], 9], 10]
T Flatten(testlist) == Range(10)
ClearAll(i)

# pg 85-86, Join, Intersection, Complement
T Join([a, b, c], [d, e, f]) == [a, b, c, d, e, f]
T Join([[a, b], [c, d]], [e, f]) == [[a, b], [c, d], e, f]
T Intersection([a, b, c], [b, c, d, e]) == [b, c]
T Intersection([a, b, c, d, e, f], [a, b, c], [c, d, e]) == [c]
T Intersection([a, b, c], [d, e, f]) == []
T Complement([a, b, c, d, e, f], [b, c, e]) == [a, d, f]
T Complement([a, b, c, d, e, f], [b, c, e], [d, e, f]) == [a]
T Complement([a, b, c, d, e, f], [b, c, e], [d, e, f], [a, b, c]) == []

# pg 86-88, Sort, Ordering
ClearAll(g, t)
T Sort([a, d, e, b, g, t, f, d, a, b, f, c]) == [a, a, b, b, c, d, d, e, f, f, g, t]
T Sort([5, 7, 2, 4, 3, 1]) == [1, 2, 3, 4, 5, 7]
nested = [[4, 13, 3], [15, 8, 9, 1, 6, 2], [13, 6, 15, 10, 12, 7], [11, 1, 9, 10, 7], [13, 10, 9, 4, 7, 3, 15, 14, 8]]
T Sort(nested) == [[4, 13, 3], [11, 1, 9, 10, 7], [13, 6, 15, 10, 12, 7], [15, 8, 9, 1, 6, 2], [13, 10, 9, 4, 7, 3, 15, 14, 8]]
T Sort([5, 7, 2, 4, 3, 1], Greater) == [7, 5, 4, 3, 2, 1]
ClearAll(sortFunction)
sortFunction(x_List, y_List) := Length(x) < Length(y)
T Map(Length, Sort(nested, sortFunction)) == [3, 5, 6, 6, 9]
T Map(Length, Sort(nested, (x, y) -> Length(x) < Length(y))) == [3, 5, 6, 6, 9]
listtosort = [a, d, e, b, g, t, f, d, a, b, f, c]
T Ordering(listtosort) == [1, 9, 4, 10, 12, 2, 8, 3, 7, 11, 5, 6]
T listtosort[Ordering(listtosort)] == [a, a, b, b, c, d, d, e, f, f, g, t]
ClearAll(sortFunction, nested, listtosort)

# pg 88, Union
T Union([a, d, e, b, g, t, f, d, a, b, f, c]) == [a, b, c, d, e, f, g, t]
testlist = [9, 7, 4, 3, 1, 1, 8, 2, 2, 10, 7, 4, 9, 1, 4]
T Union(testlist) == [1, 2, 3, 4, 7, 8, 9, 10]
T Union(testlist, SameTest => ((x, y) -> Mod(x - y, 3) == 0)) == [1, 2, 3]

# pg 89, Split. Sort with a predicate keeps equal elements in order; Mma's order differs.
testlist = [8, 12, 10, 3, 13, 15, 13, 6, 6, 2, 4, 9, 5, 11, 6, 10, 7, 4, 15, 5]
sorted = Sort(testlist)
T sorted == [2, 3, 4, 4, 5, 5, 6, 6, 6, 7, 8, 9, 10, 10, 11, 12, 13, 13, 15, 15]
T Split(testlist) == [[8], [12], [10], [3], [13], [15], [13], [6, 6], [2], [4], [9], [5], [11], [6], [10], [7], [4], [15], [5]]
T Split(sorted) == [[2], [3], [4, 4], [5, 5], [6, 6, 6], [7], [8], [9], [10, 10], [11], [12], [13, 13], [15, 15]]
mod3sorted = Sort(testlist, (x, y) -> Mod(x, 3) < Mod(y, 3))
T Map(x -> Union(Mod(x, 3)), Split(mod3sorted, (x, y) -> Mod(x, 3) == Mod(y, 3))) == [[0], [1], [2]]

# pg 90, run-length encoding, frequencies
ClearAll(runEncodeSplit, runEncode, runEncodeFP, frequencies)
runEncodeSplit(spl_List) := Table([spl[i, 1], Length(spl[i])], [i, Length(spl)])
runEncode(x_List) := runEncodeSplit(Split(x))
freqs = [[2, 1], [3, 1], [4, 2], [5, 2], [6, 3], [7, 1], [8, 1], [9, 1], [10, 2], [11, 1], [12, 1], [13, 2], [15, 2]]
T runEncode(sorted) == freqs
runEncodeFP(x_List) := Map(y -> [First(y), Length(y)], Split(x))
T runEncodeFP(sorted) == freqs
frequencies(x_List) := runEncode(Sort(x))
T frequencies(testlist) == freqs
ClearAll(runEncodeSplit, runEncode, runEncodeFP, frequencies, freqs, sorted, mod3sorted, testlist, complextestlist)
ClearAll(a, b, c, d, e, f, g, t, x, i, j, k)
