## Not used now
T $(1+~2) == Function(1 + Slot(2))

# Julia matrix syntax (issue #98)
T [1 2 3] == [1, 2, 3]
T [1 2; 3 4] == [[1, 2], [3, 4]]

# Symbols named like Julia Expr heads are not translated
ClearAll(row, ref, vcat)
T Head(row) == Symbol
T Replace([2, 1], [row_Integer, 1] :> row) == 2
T Head(ref) == Symbol
