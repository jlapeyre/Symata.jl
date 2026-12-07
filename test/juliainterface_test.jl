using Symata
using Test

@sym ClearAll(a, r, re, r1, m)

r = mplus(:a, :a)

@test length(r) == 2

## the addition is unevaluated
@test (r[1], r[2]) == (:a,:a)

@test mhead(r) == :Plus

## evaluate the expression.
re = symeval(r)

@test mhead(re) == :Times
@test (re[1], re[2]) == (2,:a)

@test mplus(:a, :a) == Plus(:a,:a)

@sym a = 1
@test getsymata(:a) == 1

setsymata(:a, 3)
@test getsymata(:a) == 3

m = unpacktoList(range(0, stop=1, length=10))
@test mhead(m) == :List
@test Length(m) == 10

symparseeval("""
             zz = 3
             yy = q + r
             """)

@test getsymata(:zz) == 3
@test getsymata(:yy) == @sym q + r

## A Python exception in SymPy leaves that call unevaluated, with a warning,
## and does not abort evaluation of the rest of the input.
let res = @test_logs (:warn, r"^Inverse: SymPy error: NonInvertibleMatrixError") symparseeval("[Inverse([[1,2],[2,4]]), 1 + 1]")
    @test mhead(res) == :List
    @test mhead(res[1]) == :Inverse
    @test res[2] == 2
end
@test Symata.is_python_error(symparseeval("SymPyError()"))

## Jupyter cells: several lines, comment lines skipped, last value returned.
## (Running a real Jupyter kernel is not part of the test suite.)
@test Symata.Jupyter.eval_symata_string("# a comment\njupx = 3\njupx + 1") == 4
@test Symata.Jupyter.eval_symata_string("# only a comment") === nothing
@sym ClearAll(jupx)

# Several statements on one line (issue #186)
@test symparseeval("1; 2") == 2
@test symparseeval("xmulti = 2; xmulti + 1") == 3
symparseeval("ClearAll(xmulti)")

# Example runs the examples of a symbol (issue #99)
@test redirect_stdout(devnull) do
    symparseeval("Example(Sequence)")
end == Symata.Null
