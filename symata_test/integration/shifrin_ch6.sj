# Examples from L. Shifrin, "Mathematica Programming: An Advanced Introduction" (2008),
# chapter VI, writing efficient programs. The book's large random test matrices and lists are
# replaced by small fixed ones; timings are recorded in dev/shifrin_survey.md, not tested.
# `x_?p /; c` is `Condition(x_`p`, c)`, `els : ({e__List} | All)` is `els::([e__List] | All)`,
# `f @@@ x` is `Apply(f, x, [1])`, and `i++` inside a part is `Increment(i)`.

# pg 355-360, 6.2 checking whether a matrix is diagonal
ClearAll(testmatr, testiden, diagonalQProc, diagonalQ, diagonalQNew, diagonalQ1, diagonalQ2, diagonalQNew1, diagonalQNew20, diagonalQNew21, diagonalQNew3, diagonalQNew4)
testmatr = Table(i + j, [i, 20], [j, 20])
testiden = IdentityMatrix(20)
diagonalQProc(Condition(m_`MatrixQ`, Apply(Equal, Dimensions(m)))) := Module([len = Length(m), i, j], (For(i = 1, i <= len, i += 1, For(j = 1, j <= len, j += 1, If(i == j, Continue(), If(UnsameQ(m[i, j], 0), Return(False))))); Return(True)))
T diagonalQProc(testmatr) == False
T diagonalQProc(testiden) == True
diagonalQ(Condition(m_`MatrixQ`, Apply(Equal, Dimensions(m)))) := Apply(And, Flatten(MapIndexed((x, i) -> x == 0 || Apply(Equal, i), m, [2])))
T diagonalQ(testmatr) == False
T diagonalQ(testiden) == True
diagonalQNew(Condition(m_`MatrixQ`, Apply(Equal, Dimensions(m)))) := Function(If(Slot(1) === False, Slot(1), True))(Catch(MapIndexed((x, i) -> If(Not(x == 0 || Apply(Equal, i)), Throw(False)), m, [2])))
T diagonalQNew(testmatr) == False
T diagonalQNew(testiden) == True
diagonalQ1(Condition(m_`MatrixQ`, Apply(Equal, Dimensions(m)))) := Total(Abs(Flatten(MapIndexed((r, i) -> Delete(r, First(i)), m)))) === 0
T diagonalQ1(testmatr) == False
T diagonalQ1(testiden) == True
diagonalQ2(Condition(m_`MatrixQ`, Apply(Equal, Dimensions(m)))) := Total(Abs(Flatten(Rest(Transpose(MapIndexed((r, i) -> RotateLeft(r, i[1] - 1), m)))))) === 0
T diagonalQ2(testmatr) == False
T diagonalQ2(testiden) == True
diagonalQNew1(Condition(m_`MatrixQ`, Apply(Equal, Dimensions(m)))) := Module([len = Length(m)], Flatten(MapThread(Delete, [m, Range(len)])) === Array(x -> 0, [len*(len - 1)]))
T diagonalQNew1(testmatr) == False
T diagonalQNew1(testiden) == True
diagonalQNew20(Condition(m_`MatrixQ`, Apply(Equal, Dimensions(m)))) := Module([len = Length(m), zeroarr], (zeroarr = Array(x -> 0, [len - 1]); Scan(r -> If(UnsameQ(Apply(Delete, r), zeroarr), Return(False)), Transpose([m, Range(len)])); Return(True)))
T diagonalQNew20(testmatr) == True
T diagonalQNew20(testiden) == True
diagonalQNew21(Condition(m_`MatrixQ`, Apply(Equal, Dimensions(m)))) := Module([len = Length(m), zeroarr], (zeroarr = Array(x -> 0, [len - 1]); Catch(Fold((a, r) -> If(UnsameQ(Apply(Delete, r), zeroarr), Throw(False), True), False, Transpose([m, Range(len)])))))
T diagonalQNew21(testmatr) == False
T diagonalQNew21(testiden) == True
diagonalQNew3(Condition(m_`MatrixQ`, Apply(Equal, Dimensions(m)))) := Module([len = Length(m)], Delete(Flatten(m), Map(List, Range(0, len - 1)*(len + 1) + 1)) === Array(x -> 0, [len*(len - 1)]))
T diagonalQNew3(testmatr) == False
T diagonalQNew3(testiden) == True
diagonalQNew4(Condition(m_`MatrixQ`, Apply(Equal, Dimensions(m)))) := Module([len = Length(m), poslist], (poslist = Map(List, Range(0, len - 1)*(len + 1) + 1); Total(Abs(Delete(Flatten(m), poslist))) === 0))
T diagonalQNew4(testmatr) == False
T diagonalQNew4(testiden) == True

# pg 362-366, 6.3 extracting matrix diagonals (Extract-based)
ClearAll(testmatr, diagRightStart, startRightDiagPositions, allRightDiagStartPositions, allLeftDiagStartPositions, rightDiagPositions, getSomeRightMatrixDiagonals, getSomeLeftMatrixDiagonals, getSomeMatrixDiagonals)
testmatr = [[6, 7, 14, 1, 8, 6], [11, 13, 15, 6, 12, 11], [12, 4, 5, 11, 7, 4], [10, 8, 10, 8, 14, 11]]
ClearAll(diagRightStart)
diagRightStart([r_Integer`Positive`, c_Integer`Positive`], Condition([rows_Integer`Positive`, columns_Integer`Positive`], r <= rows && c <= columns)) := Switch(r - c, _`Positive`, [1 + (r - c), 1], _`Negative`, [1, 1 + c - r], 0, [1, 1])
diagRightStart(x__) := []
T diagRightStart([4, 3], [5, 5]) == [2, 1]
startRightDiagPositions([rows_Integer`Positive`, columns_Integer`Positive`], [elements__List]) := DeleteCases(Map(e -> diagRightStart(e, [rows, columns]), [elements]), [])
T startRightDiagPositions([5, 5], [[2, 3], [7, 8], [3, 3], [3, 4]]) == [[1, 2], [1, 1], [1, 2]]
allRightDiagStartPositions([rows_Integer`Positive`, columns_Integer`Positive`]) := Join(Thread([Range(rows, 2, -1), 1]), [[1, 1]], Thread([1, Range(2, columns)]))
allLeftDiagStartPositions([rows_Integer`Positive`, columns_Integer`Positive`]) := Join(Thread([Range(rows), 1]), Thread([rows, Range(2, columns)]))
T allRightDiagStartPositions([5, 7]) == [[5, 1], [4, 1], [3, 1], [2, 1], [1, 1], [1, 2], [1, 3], [1, 4], [1, 5], [1, 6], [1, 7]]
T allLeftDiagStartPositions([5, 7]) == [[1, 1], [2, 1], [3, 1], [4, 1], [5, 1], [5, 2], [5, 3], [5, 4], [5, 5], [5, 6], [5, 7]]
rightDiagPositions([1, col_Integer`Positive`], [rows_Integer`Positive`, columns_Integer`Positive`]) := With([len = Min(rows, columns - col + 1)], Transpose([Range(len), Range(col, col + len - 1)]))
rightDiagPositions([row_Integer`Positive`, 1], [rows_Integer`Positive`, columns_Integer`Positive`]) := With([len = Min(columns, rows - row + 1)], Transpose([Range(row, row + len - 1), Range(len)]))
T rightDiagPositions([2, 1], [4, 6]) == [[2, 1], [3, 2], [4, 3]]
T rightDiagPositions([1, 3], [4, 6]) == [[1, 3], [2, 4], [3, 5], [4, 6]]
getSomeRightMatrixDiagonals(matr_`MatrixQ`, els::([elements__List] | All)) := With([dims = Dimensions(matr)], Module([poslist], (poslist = If(els === All, allRightDiagStartPositions(dims), startRightDiagPositions(dims, [elements])); Map(p -> Extract(matr, rightDiagPositions(p, dims)), poslist))))
T getSomeRightMatrixDiagonals(testmatr, [[1, 1], [1, 3], [1, 4], [3, 1], [5, 1], [3, 3]]) == [[6, 13, 5, 8], [14, 6, 7, 11], [1, 12, 4], [12, 8], [6, 13, 5, 8]]
T getSomeRightMatrixDiagonals(testmatr, All) == [[10], [12, 8], [11, 4, 10], [6, 13, 5, 8], [7, 15, 11, 14], [14, 6, 7, 11], [1, 12, 4], [8, 11], [6]]
getSomeLeftMatrixDiagonals(matr_`MatrixQ`, els::([elements__List] | All)) := Module([rows, columns, elems], ([rows, columns] = Dimensions(matr); elems = If(els === All, allLeftDiagStartPositions([rows, columns]), [elements]); getSomeRightMatrixDiagonals(Reverse(matr), Transpose(MapAt(x -> rows + 1 - x, Transpose(elems), 1)))))
T getSomeLeftMatrixDiagonals(testmatr, [[1, 1], [1, 3], [1, 4], [3, 1], [5, 1]]) == [[6], [12, 13, 14], [10, 4, 15, 1], [12, 13, 14]]
T getSomeLeftMatrixDiagonals(testmatr, All) == [[6], [11, 7], [12, 13, 14], [10, 4, 15, 1], [8, 5, 6, 8], [10, 11, 12, 6], [8, 7, 11], [14, 4], [11]]
getSomeMatrixDiagonals(matr_`MatrixQ`, els::([elements__List] | All)) := Transpose([getSomeLeftMatrixDiagonals(matr, els), getSomeRightMatrixDiagonals(matr, els)])
T getSomeMatrixDiagonals(testmatr, [[1, 1], [1, 3], [1, 4], [3, 1], [5, 1]]) == [[[6], [6, 13, 5, 8]], [[12, 13, 14], [14, 6, 7, 11]], [[10, 4, 15, 1], [1, 12, 4]], [[12, 13, 14], [12, 8]]]

# pg 369-370, procedural extraction (uses the functions of ch6b)
ClearAll(extractSingleRightDiagProc, extractSomeRightDiagsProc, matrixRightDiagonals, matrixLeftDiagonals, getAllMatrixDiagonals, step1, step2, step3, testrows, testcolumns)
extractSingleRightDiagProc(matr_`MatrixQ`, [row_Integer`Positive`, col_Integer`Positive`]) := Module([rows, columns, i, j, k, startpos, result], ([rows, columns] = Dimensions(matr); result = Array(x -> 0, [Max(rows, columns)]); If(UnsameQ(Head(startpos = diagRightStart([row, col], [rows, columns])), List), Return([]), [i, j] = startpos); For(k = 0, (i + k <= rows) && (j + k <= columns), k += 1, result[k + 1] = matr[i + k, j + k]); result = Take(result, k)))
T extractSingleRightDiagProc(testmatr, [1, 1]) == [6, 13, 5, 8]
T extractSingleRightDiagProc(testmatr, [4, 1]) == [10]
extractSomeRightDiagsProc(matr_`MatrixQ`, els::([elements__List] | All)) := With([dims = Dimensions(matr)], Module([poslist, i, len, result], (poslist = If(els === All, allRightDiagStartPositions(dims), startRightDiagPositions(dims, [elements])); len = Length(poslist); result = Table(0, [len]); For(i = 1, i <= len, i += 1, result[i] = extractSingleRightDiagProc(matr, poslist[i])); result)))
T extractSomeRightDiagsProc(testmatr, [[1, 1], [1, 3], [1, 4], [3, 1], [5, 1], [3, 3]]) == [[6, 13, 5, 8], [14, 6, 7, 11], [1, 12, 4], [12, 8], [6, 13, 5, 8]]
T extractSomeRightDiagsProc(testmatr, All) == [[10], [12, 8], [11, 4, 10], [6, 13, 5, 8], [7, 15, 11, 14], [14, 6, 7, 11], [1, 12, 4], [8, 11], [6]]
# pg 371-373, structural operations
[testrows, testcolumns] = Dimensions(testmatr)
T [testrows, testcolumns] == [4, 6]
step1 = Transpose(MapThread(RotateLeft, [testmatr, Range(0, testrows - 1)]))
T step1 == [[6, 13, 5, 8], [7, 15, 11, 14], [14, 6, 7, 11], [1, 12, 4, 10], [8, 11, 12, 8], [6, 11, 4, 10]]
step2 = MapThread((a, b) -> [Drop(a, -b), Take(a, -b)], [step1, PadLeft(Range(0, testrows - 1), testcolumns)])
T step2 == [[[6, 13, 5, 8], []], [[7, 15, 11, 14], []], [[14, 6, 7, 11], []], [[1, 12, 4], [10]], [[8, 11], [12, 8]], [[6], [11, 4, 10]]]
step3 = Flatten(Reverse(Transpose(step2)), 1)
T step3 == [[], [], [], [10], [12, 8], [11, 4, 10], [6, 13, 5, 8], [7, 15, 11, 14], [14, 6, 7, 11], [1, 12, 4], [8, 11], [6]]
T Drop(step3, testcolumns - testrows + 1) == [[10], [12, 8], [11, 4, 10], [6, 13, 5, 8], [7, 15, 11, 14], [14, 6, 7, 11], [1, 12, 4], [8, 11], [6]]
matrixRightDiagonals(Condition(matr_`MatrixQ`, NonPositive(Apply(Subtract, Dimensions(matr))))) := Module([rows, columns], ([rows, columns] = Dimensions(matr); Drop(Flatten(Reverse(Transpose(MapThread((a, b) -> [Drop(a, -b), Take(a, -b)], [Transpose(MapThread(RotateLeft, [matr, Range(0, rows - 1)])), PadLeft(Range(0, rows - 1), columns)]))), 1), columns - rows + 1)))
T matrixRightDiagonals(testmatr) == [[10], [12, 8], [11, 4, 10], [6, 13, 5, 8], [7, 15, 11, 14], [14, 6, 7, 11], [1, 12, 4], [8, 11], [6]]
matrixRightDiagonals(Condition(matr_`MatrixQ`, Positive(Apply(Subtract, Dimensions(matr))))) := Reverse(matrixRightDiagonals(Transpose(matr)))
T matrixRightDiagonals(Transpose(testmatr)) == [[6], [8, 11], [1, 12, 4], [14, 6, 7, 11], [7, 15, 11, 14], [6, 13, 5, 8], [11, 4, 10], [12, 8], [10]]
matrixLeftDiagonals(matr_`MatrixQ`) := matrixRightDiagonals(Reverse(matr))
T matrixLeftDiagonals(testmatr) == [[6], [11, 7], [12, 13, 14], [10, 4, 15, 1], [8, 5, 6, 8], [10, 11, 12, 6], [8, 7, 11], [14, 4], [11]]
getAllMatrixDiagonals(matr_`MatrixQ`) := Through([matrixRightDiagonals, matrixLeftDiagonals](matr))
T getAllMatrixDiagonals(testmatr) == [matrixRightDiagonals(testmatr), matrixLeftDiagonals(testmatr)]

# pg 376-380, 6.4 Wishart matrices. Random normal data replaced by fixed numbers.
ClearAll(buildMatrixProc, join4Blocks, buildWishartMatrix, recmatrices, wsource)
# The book's Join @@@ Transpose[#] is Apply(Join, Transpose(x), [1]).
buildMatrixProc(m_Integer, n_Integer, source_List) := Module([nums, i, j, k = 1, result = Array(x -> 0, [m + n, m + n])], (nums = Take(source, n*m) + I*Drop(source, m*n); For(i = 1, i <= n, i += 1, For(j = n + 1, j <= n + m, j += 1, result[j, i] = Conjugate(result[i, j] = nums[Increment(k)]))); result))
T buildMatrixProc(1, 2, [1, 2, 3, 4]) == [[0, 0, 1 + 3*I], [0, 0, 2 + 4*I], [1 - 3*I, 2 - 4*I, 0]]
join4Blocks(matrA_List, matrB_List, matrC_List, matrD_List) := Flatten(Map(x -> Apply(Join, Transpose(x), [1]), [[matrA, matrB], [matrC, matrD]]), 1)
T join4Blocks([[1, 2], [3, 4]], [[5, 6], [7, 8]], [[9, 10], [11, 12]], [[13, 14], [15, 16]]) == [[1, 2, 5, 6], [3, 4, 7, 8], [9, 10, 13, 14], [11, 12, 15, 16]]
buildWishartMatrix(n_Integer, m_Integer, source_List) := Module([wmatrix, nums], (nums = Take(source, n*m) + I*Drop(source, m*n); wmatrix = Partition(nums, m); join4Blocks(Array(x -> 0, [n, n]), wmatrix, Conjugate(Transpose(wmatrix)), Array(x -> 0, [m, m]))))
T buildWishartMatrix(2, 1, [1, 2, 3, 4]) == [[0, 0, 1 + 3*I], [0, 0, 2 + 4*I], [1 - 3*I, 2 - 4*I, 0]]
wsource = Range(200)
T buildWishartMatrix(10, 10, wsource) == buildMatrixProc(10, 10, wsource)
recmatrices(vertsize_, horsize_, matnum_, data_) := Module([initpartition, upper, lower], (initpartition = Partition(data, horsize); upper = Partition(Map(x -> Flatten(x, 1), Transpose(Join([Partition(Array(x -> 0, [vertsize^2*matnum]), vertsize)], [initpartition]))), vertsize); lower = Partition(Map(x -> Flatten(x, 1), Transpose(Join([Flatten(Map(Transpose, Partition(initpartition, vertsize)), 1)], [Partition(Array(x -> 0, [horsize^2*matnum]), horsize)]))), horsize); Map(x -> Flatten(x, 1), Transpose(Join([upper], [Conjugate(lower)])))))
T recmatrices(2, 3, 5, Range(30))[1] == [[0, 0, 1, 2, 3], [0, 0, 4, 5, 6], [1, 4, 0, 0, 0], [2, 5, 0, 0, 0], [3, 6, 0, 0, 0]]
T recmatrices(2, 3, 5, Range(30))[5] == [[0, 0, 25, 26, 27], [0, 0, 28, 29, 30], [25, 28, 0, 0, 0], [26, 29, 0, 0, 0], [27, 30, 0, 0, 0]]
T Length(recmatrices(2, 3, 5, Range(30))) == 5

# pg 381-393, 6.5 mapping a function on the members of a second list.
# Random test lists replaced by the values printed in the book.
# Known bug: `copy = x; copy[i] = ...` also changes x (lists are shared, not copied; see
# test/known_bugs_test.jl). So testlst is reset after each function that does this.
ClearAll(f, testlst, memblist, res, mapOnMembersProcBad, mapOnMembersProc, bsearch, mapOnMembersProcBS, mapOnMembersProcBetter, mapOnMembersFun1, mapOnMembersFun2, mapOnMembersFunBS, mapOnMembersFun3, mapOnMembersFun4, mapOnMembersFun5, fastMapAtSimpleList, mapOnMembersFun6, memberPositions, mapOnMembersFast, unsortedIntersectionFast, ord, sorted, distinct, freqs, posints, rules, members, ints, positions, mempositions)
testlst = [1, 5, 3, 6, 7, 2, 4, 2, 8, 14, 12, 13, 4, 14, 2, 4, 4, 13, 9, 10]
memblist = [3, 13, 4, 9, 3]
res = [1, 5, f(3), 6, 7, 2, f(4), 2, 8, 14, 12, f(13), f(4), 14, 2, f(4), f(4), f(13), f(9), 10]
mapOnMembersProcBad(f_, x_List, y_List) := Module([i, j, result = []], (For(i = 1, i <= Length(x), i += 1, (For(j = 1, j <= Length(y), j += 1, If(SameQ(x[i], y[j]), (AppendTo(result, f(x[i])); Break()))); If(j == Length(y) + 1, AppendTo(result, x[i])))); Return(result)))
T mapOnMembersProcBad(f, testlst, memblist) == res
mapOnMembersProc(f_, x_List, y_List) := Module([i, j, copy = x], (For(i = 1, i <= Length(x), i += 1, For(j = 1, j <= Length(y), j += 1, If(SameQ(x[i], y[j]), (copy[i] = f(x[i]); Break())))); Return(copy)))
T mapOnMembersProc(f, testlst, memblist) == res
testlst = [1, 5, 3, 6, 7, 2, 4, 2, 8, 14, 12, 13, 4, 14, 2, 4, 4, 13, 9, 10]
# pg 383, binary search (after Maeder)
bsearch(set_List, elem_) := Module([n0 = 1, n1 = Length(set), m, temp], (While(n0 <= n1, (m = Floor((n0 + n1)/2); If(SameQ(temp = set[m], elem), Return(m)); If(OrderedQ([temp, elem]), n0 = m + 1, n1 = m - 1))); Return(0)))
T bsearch(Range(10), 7) == 7
T bsearch(Range(10), 11) == 0
mapOnMembersProcBS(f_, x_List, y_List) := Module([i, copy = x, sortedy = Sort(y)], (For(i = 1, i <= Length(x), i += 1, If(bsearch(sortedy, x[i]) != 0, copy[i] = f(x[i]))); Return(copy)))
T mapOnMembersProcBS(f, testlst, memblist) == res
testlst = [1, 5, 3, 6, 7, 2, 4, 2, 8, 14, 12, 13, 4, 14, 2, 4, 4, 13, 9, 10]
mapOnMembersProcBetter(f_, x_List, y_List) := Module([i, copy = x], (For(i = 1, i <= Length(x), i += 1, If(MemberQ(y, x[i]), copy[i] = f(x[i]))); Return(copy)))
T mapOnMembersProcBetter(f, testlst, memblist) == res
testlst = [1, 5, 3, 6, 7, 2, 4, 2, 8, 14, 12, 13, 4, 14, 2, 4, 4, 13, 9, 10]
# pg 384-386, functional
mapOnMembersFun1(f_, x_List, y_List) := Map(z -> If(MemberQ(y, z), f(z), z), x)
T mapOnMembersFun1(f, testlst, memblist) == res
mapOnMembersFun2(f_, x_List, y_List) := With([alts = Apply(Alternatives, y)], Map(z -> If(MatchQ(z, alts), f(z), z), x))
T mapOnMembersFun2(f, testlst, memblist) == res
mapOnMembersFunBS(f_, x_List, y_List) := With([sortedy = Sort(y)], Map(z -> If(bsearch(sortedy, z) != 0, f(z), z), x))
T mapOnMembersFunBS(f, testlst, memblist) == res
mapOnMembersFun3(f_, x_List, y_List) := MapAt(f, x, Position(x, Condition(z_, MemberQ(Intersection(x, y), z))))
T mapOnMembersFun3(f, testlst, memblist) == res
mapOnMembersFun4(f_, x_List, y_List) := With([int = Intersection(x, y)], MapAt(f, x, Position(x, Condition(z_, MemberQ(int, z)))))
T mapOnMembersFun4(f, testlst, memblist) == res
mapOnMembersFun5(f_, x_List, y_List) := MapAt(f, x, Position(x, Apply(Alternatives, Intersection(x, y))))
T mapOnMembersFun5(f, testlst, memblist) == res
# pg 387-388, MapAt on a flat list with Part
fastMapAtSimpleList(f_, x_List, positions_List) := Module([copy = x], (copy[positions] = Map(f, x[positions]); Return(copy)))
T fastMapAtSimpleList(f, Range(15), Flatten(Position(Range(15), _`OddQ`))) == [f(1), 2, f(3), 4, f(5), 6, f(7), 8, f(9), 10, f(11), 12, f(13), 14, f(15)]
mapOnMembersFun6(f_, x_List, y_List) := fastMapAtSimpleList(f, x, Flatten(Position(x, Apply(Alternatives, Intersection(x, y)))))
T mapOnMembersFun6(f, testlst, memblist) == res
testlst = [1, 5, 3, 6, 7, 2, 4, 2, 8, 14, 12, 13, 4, 14, 2, 4, 4, 13, 9, 10]
# pg 389-391, memberPositions step by step
ord = Ordering(testlst)
T ord == [1, 6, 8, 15, 3, 7, 13, 16, 17, 2, 4, 5, 9, 19, 20, 11, 12, 18, 10, 14]
sorted = testlst[ord]
T sorted == [1, 2, 2, 2, 3, 4, 4, 4, 4, 5, 6, 7, 8, 9, 10, 12, 13, 13, 14, 14]
[distinct, freqs] = Transpose(Map(s -> [s[1], Length(s)], Split(sorted)))
T distinct == [1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 12, 13, 14]
T freqs == [1, 3, 1, 4, 1, 1, 1, 1, 1, 1, 1, 2, 2]
posints = Function(Transpose([Most(Slot(1)), Rest(Slot(1)) - 1]))(FoldList(Plus, 1, freqs))
T posints == [[1, 1], [2, 4], [5, 5], [6, 9], [10, 10], [11, 11], [12, 12], [13, 13], [14, 14], [15, 15], [16, 16], [17, 18], [19, 20]]
rules = Dispatch(Thread(Rule(distinct, posints)))
members = Intersection(memblist, testlst)
T members == [3, 4, 9, 13]
ints = ReplaceAll(members, rules)
T ints == [[5, 5], [6, 9], [14, 14], [17, 18]]
positions = Flatten(Apply(Range, ints, [1]))
T positions == [5, 6, 7, 8, 9, 14, 17, 18]
mempositions = ord[positions]
T mempositions == [3, 7, 13, 16, 17, 19, 12, 18]
T Sort(mempositions) == [3, 7, 12, 13, 16, 17, 18, 19]
memberPositions(x_List, y_List) := Module([order, xsorted, distinct, freqs, rules, positionsInSorted, posintervals], (xsorted = x[order = Ordering(x)]; [distinct, freqs] = Transpose(Map(s -> [s[1], Length(s)], Split(xsorted))); posintervals = Function(Transpose([Most(Slot(1)), Rest(Slot(1)) - 1]))(FoldList(Plus, 1, freqs)); rules = Dispatch(Thread(Rule(distinct, posintervals))); positionsInSorted = Flatten(Apply(Range, ReplaceAll(Intersection(x, y), rules), [1])); Return(Sort(order[positionsInSorted]))))
T memberPositions(testlst, memblist) == [3, 7, 12, 13, 16, 17, 18, 19]
T testlst[memberPositions(testlst, memblist)] == [3, 4, 13, 4, 4, 4, 13, 9]
mapOnMembersFast(f_, x_List, y_List) := fastMapAtSimpleList(f, x, memberPositions(x, y))
T mapOnMembersFast(f, testlst, memblist) == res
testlst = [1, 5, 3, 6, 7, 2, 4, 2, 8, 14, 12, 13, 4, 14, 2, 4, 4, 13, 9, 10]
T mapOnMembersFast(f, Range(10), Range(5, 20)) == [1, 2, 3, 4, f(5), f(6), f(7), f(8), f(9), f(10)]
unsortedIntersectionFast(x_List, y_List) := x[memberPositions(x, y)]
T unsortedIntersectionFast(Range(20, 1, -1), Range(10)) == [10, 9, 8, 7, 6, 5, 4, 3, 2, 1]

