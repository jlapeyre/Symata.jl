"""
    sympy_matrix_to_sj(spmat::[ a sympy matrix object ])

convert spmat to a Symata `List` of `Lists`.
"""
function sympy_matrix_to_sj(spmat)
    mat = newargs()
    for row in pyany(spmat.tolist())
        push!(mat, MList(mapmargs(pytosj, row)))
    end
    MList(mat)
end


### Inverse

@mkapprule Inverse :nargs => 1

## FIXME: something changed somewhere.
##  so that sympy_matrix_to_sj(pyres) does not return a Symata expression. Maybe in PyCall ?

@sjdoc Inverse """
    Inverse(m)

compute the matrix inverse of `m`.
"""
@doap function Inverse(expr)
    arg1 = _sjtopy(mx[1])
    mat = sympy.Matrix(arg1)
    pyres = mat.inv()
    sympy_matrix_to_sj(pyres)
end

### Dot

@mkapprule Dot

@sjdoc Dot """
    Dot(a,b)
    a ⋅ b
    ⋅(a,b)


Compute the matrix product or inner product for `a` and `b` matrices or vectors.
The complex conjugate is applied to neither `a` nor `b`.

The infix operator `⋅` can usually be entered by typing `\\cdot` followed by `TAB`
"""
@doap function Dot(u::ListT,v::ListT)
    symlength(u) == 0 || symlength(v) == 0 && return mx
    vv = vectorq(v)
    if vectorq(u) && vv
        # Using MPlus is much faster than mplus. This means mplus should be implemented differently
        return  MPlus( [mmul(x[1], x[2]) for x in zip(margs(u), (margs(v)))]...)
#        return  mplus( [mmul(x[1], x[2]) for x in zip(margs(u), (margs(v)))]...)
    end
    mqu = matrixq(u)
    if mqu && vv && symlength(u[1]) == symlength(v)
       return matmulvec(u,v)
    end
    mqv = matrixq(v)
    if vectorq(u) && mqv && symlength(u) == symlength(v)
        return MListA(Any[MPlus([mmul(u[k], v[k][j]) for k in 1:symlength(u)]...) for j in 1:symlength(v[1])])
    end
    if mqu && mqv
        (nu,mu) = matrixdims(u)
        (nv,mv) = matrixdims(v)
        mu != nv && return mx
        return matmulmat(u,v)
    end
    mx
end

"""
    matmulvec(m,v)

Matrix multiply matrix `m` and vector `v`.
"""
function matmulvec(m,v)
    n1 = symlength(m)
    n2 = symlength(m[1])
    a = newargs(n1)
    for i=1:n1
        c = 0
        r = m[i]
        for j=1:n2
            c += mmul(r[j], v[j])
        end
        a[i] = c
    end
    MList(a)
end

function matmulmat(a,b)
    (ma,n) = matrixdims(a)
    (n,mb) = matrixdims(b)
    c = zeromatrix(ma,mb)
    for i in 1:ma
        for j in 1:mb
            acc = 0 #  much faster
            for k in 1:n
                acc += a[i,k]*b[k,j]
            end
            c[i,j] = acc
        end
    end
    c
end

### IdentityMatrix

@mkapprule IdentityMatrix

@sjdoc IdentityMatrix """
    IdentityMatrix(n)

return the `n x n` identity matrix.
"""
@doap function IdentityMatrix(n::Integer)
    r = newargs(n)
    for i=1:n
        c = newargs(n)
        fill!(c,0)
        r[i] = MList(c)
    end
    mr = MList(r)
    for i=1:n
        mr[i,i] = 1
    end
    mr
end

### DiagonalMatrix

### ZeroMatrix

@mkapprule ZeroMatrix

@sjdoc ZeroMatrix """
    ZeroMatrix(n1,n2)

return an `n1 x n2` matrix of zeros.
"""

@doap  ZeroMatrix(n1,n2) = zeromatrix(n1,n2)

function zeromatrix(n2,n1)
    m = newargs(n2)
    for i=1:n2
        r = newargs(n1)
        fill!(r,0)
        m[i] = MList(r)
    end
    MList(m)
end

### Transpose

@mkapprule Transpose

@sjdoc Transpose """
    Transpose(m)

return the transpose of the matrix `m`: exchange the first two levels of a list of
lists of the same length. The elements may be anything, including lists.
"""

@doap function Transpose(x::Mxpr{:List})
    listoflistsofsamelengthq(x) || return mx
    a = margs(x)
    n = length(a)
    m = symlength(a[1])
    a0 = newargs(m)
    for i in 1:m
        a1 = newargs(n)
        for j in 1:n
#            a1[j] = margs(margs(x)[j])[i]
             a1[j] = x[j,i]  # is there a more efficient way ?
        end
        a0[i] = MList(a1)
    end
    MList(a0)
end

### Outer

@sjdoc Outer """
    Outer(f, list1, list2, ...)

the generalized outer product: `f(x1, x2, ...)` for every combination of elements `x1` of
`list1`, `x2` of `list2`, ... Nested lists are descended to the bottom; the result is nested
in the same way.

    Outer(f, list1, list2, ..., n)

treat the parts of each list at level `n` as the elements.
"""
@mkapprule Outer

@doap function Outer(f, args...)
    if length(args) > 1 && isa(args[end], Integer)
        n = args[end]
        lists = args[1:end-1]
    else
        n = typemax(Int)
        lists = args
    end
    all(l -> is_Mxpr(l, :List), lists) || return mx
    _outer(f, lists, 1, Any[], n)
end

function _outer(f, lists, k, acc, n)
    k > length(lists) && return mxpr(f, acc...)
    descend(x, d) = (is_Mxpr(x, :List) && d < n) ? MListA(mapmargs(y -> descend(y, d + 1), margs(x))) :
        _outer(f, lists, k + 1, [acc; x], n)
    descend(lists[k], 0)
end

### Inner

@sjdoc Inner """
    Inner(f, list1, list2, g)

the generalized inner product: the last index of `list1` is contracted with the first index of
`list2`, with `f` in place of multiplication and `g` in place of addition.
`Inner(f, [a, b], [c, d], g)` is `g(f(a, c), f(b, d))`.

    Inner(f, list1, list2)

uses `Plus` for `g`.
"""
@mkapprule Inner :nargs => 3:4

@doap function Inner(f, a, b, g = :Plus)
    (is_Mxpr(a, :List) && is_Mxpr(b, :List)) || return mx
    res = _inner(f, a, b, g)
    res === nothing ? mx : res
end

# Descend into `a` to its last level; then contract with the first level of `b`. If the
# elements of `b` are lists, transpose them so that the contraction is over the first index.
function _inner(f, a, b, g)
    if all(x -> is_Mxpr(x, :List), margs(a)) && length(a) > 0
        rows = Any[]
        for r in margs(a)
            x = _inner(f, r, b, g)
            x === nothing && return nothing
            push!(rows, x)
        end
        return MListA(rows)
    end
    if length(a) != length(b)
        @symwarn("Inner: lengths of $(wrapout(a)) and $(wrapout(b)) are not the same")
        return nothing
    end
    if length(b) > 0 && all(x -> is_Mxpr(x, :List), margs(b))
        n = length(b[1])
        all(x -> length(x) == n, margs(b)) || return nothing
        cols = Any[]
        for j in 1:n
            x = _inner(f, a, MListA(Any[bk[j] for bk in margs(b)]), g)
            x === nothing && return nothing
            push!(cols, x)
        end
        return MListA(cols)
    end
    mxpr(g, Any[mxpr(f, a[k], b[k]) for k in 1:length(a)]...)
end

### Tr

# assumes we have a matrix
matrixdims(m::Mxpr) = (length(m), length(m[1]))

@mkapprule Tr

@sjdoc Tr """
    Tr(m)

Compute the trace of matrix `m`.
"""
@doap function Tr(m::ListT)
    matrixq(m) || return mx
    n = min(matrixdims(m)...)
    a = newargs(n)
    for i=1:n
        a[i] = m[i,i]
    end
    MPlus(a)
end


### Det

@mkapprule Det :nargs => 1

@sjdoc Det """
    Det(m)

the determinant of the square matrix `m`.
"""
@doap function Det(m::Mxpr{:List})
    (listoflistsofsamelengthq(m) && length(m) == length(m[1])) || return mx
    pytosj(sympy.Matrix(_sjtopy(m)).det())
end

### Eigenvalues

@mkapprule Eigenvalues :nargs => 1

@sjdoc Eigenvalues """
    Eigenvalues(m)

Compute the eigenvalues of matrix `m`.
"""
@doap function Eigenvalues(expr)
    arg1 = _sjtopy(mx[1])
    mat = sympy.Matrix(arg1)
    pyres = mat.eigenvals()
    eigdict = pyres |> pytosj
    a = newargs()
    for (k,v) in eigdict
        push!(a, MList(k,v))
    end
    MList(a)
end

### Eigenvectors

@mkapprule Eigenvectors :nargs => 1

@sjdoc Eigenvectors """
    Eigenvectors(m)

Compute the eigenvectors of matrix `m`.
"""
@doap function Eigenvectors(expr)
    arg1 = _sjtopy(mx[1])
    mat = sympy.Matrix(arg1)
    pyres = mat.eigenvects()
    args = newargs()
    for x in pyany(pyres)   # tuples (eigenvalue, multiplicity, [eigenvectors])
        push!(args, sympy_matrix_to_sj(x[3][1]))
    end
    MList(args)
end
