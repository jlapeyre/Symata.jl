## Order downvalues by specificity, or canonically.
## Probably impossible, in general. We start with
## getting some common cases correct.
## But, we get many simple cases wrong.
## Associating Julia data structures with downvalues would be
## more efficient.

# @sym ClearAll(g)
# @sym g(x_^2) := x
# @sym g(x_Integer^2) := x
# @sym g(z^2) := x
# dvs = @sym DownValues(g)

function has_pattern(mx::Mxpr)
    for i in 1:length(mx)
        res = has_pattern(mx[i])
        res[1] == true && return res
    end
    if symname(mhead(mx)) == :Pattern
        return (true, mx[2])
    end
    return (false,false)
end

function has_pattern(x)
    return (false,false)
end

"""
    pattern_specificity(lhs)

return a rank for ordering rules: `0` if `lhs` contains no `Pattern`, `1` if the first
`Pattern` found has a constraint, such as the head in `x_Integer`, and `2` otherwise.
Lower ranks are tried first. This gets only simple cases right.
"""
function pattern_specificity(lhs)
    (haspat, pat) = has_pattern(lhs)
    haspat || return 0
    return length(pat) > 0 ? 1 : 2
end

# a and b are rules `RuleDelayed(HoldPattern(lhs), rhs)`. Only the lhs is examined.
# `sort!` is stable, so rules of the same rank stay in the order they were defined.
isless_patterns(a::Mxpr, b::Mxpr) = pattern_specificity(a[1]) < pattern_specificity(b[1])
