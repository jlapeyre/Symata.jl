#### Level specifications

# A level specification is a range of levels [start, stop]. Level 0 is the whole expression,
# level 1 its arguments, and so on. A negative bound counts from the bottom: level -n is the
# set of subexpressions whose depth is n (atoms have depth 1). `stop` is `typemax(Int)` for
# Infinity. A part is in the range if its level `l` and its depth `d` are within both bounds.

abstract type LevelSpec end

struct LevelSpecRange <: LevelSpec
    start::Int
    stop::Int
end

const LEVEL_INFINITY = typemax(Int)

LevelSpecAtDepth(n::Integer) = LevelSpecRange(n, n)        # [n]
LevelSpecToDepth(n::Integer) = LevelSpecRange(1, n)        # n
LevelSpecAll(includezero::Bool = false) = LevelSpecRange(includezero ? 0 : 1, LEVEL_INFINITY)

# The depth of the part is needed only if a bound is negative.
needs_depth(spec::LevelSpecRange) = spec.start < 0 || spec.stop < 0
nodedepth(spec::LevelSpecRange, ex) = needs_depth(spec) ? depth(ex) : 0

# Is a part at level `l` with depth `d` in `spec`?
inlevel(spec::LevelSpecRange, l, d) =
    (spec.start >= 0 ? l >= spec.start : d <= -spec.start) &&
    (spec.stop >= 0 ? l <= spec.stop : d >= -spec.stop)

# Is the whole expression `ex` (level 0) in `spec`?
inlevelzero(spec::LevelSpecRange, ex) = inlevel(spec, 0, nodedepth(spec, ex))

#### Create LevelSpec instances from Mxpr expressions

levelbound(n::Integer) = Int(n)
levelbound(x) = x == Infinity ? LEVEL_INFINITY : nothing

# Form n: levels 1 through n
@headdispatch make_level_specification(expr, n::Integer) = LevelSpecRange(1, n)

# Form [n] or [m, n]: level n only, or levels m through n
@headdispatch function make_level_specification(expr, spec::Mxpr{:List})
    args = margs(spec)
    bounds = map(levelbound, args)
    if length(args) in (1, 2) && ! any(isnothing, bounds) && bounds[1] != LEVEL_INFINITY
        return LevelSpecRange(bounds[1], bounds[end])
    end
    symerror("Level specification $spec is not of the form n, [n], or [m, n].")
end

# Infinity: levels 1 through Infinity. All: levels 0 through Infinity.
@headdispatch function make_level_specification(expr, x)
    x == Infinity && return LevelSpecRange(1, LEVEL_INFINITY)
    x === :All && return LevelSpecRange(0, LEVEL_INFINITY)
    symerror("Level specification $x is not of the form n, [n], or [m, n].")
end

#### Structure for performing action at levels

mutable struct LevelAction
    data::Any            # application-specific data
    doaction::Function   # function takes arguments (data,expr)
    levelind::Int
    subind::Int
    parent::Any
    levelbreak::Bool
end

LevelAction(data,doaction) = LevelAction(data,doaction,0,0,Null,false)

# Call `action.doaction(action.data, part)` for each part of `expr` at the levels in `spec`,
# the parts of an expression before the expression itself (depth-first, as Mma's `Level`).
# When it is called, `action.parent[action.subind]` is the part and `action.levelind` its
# level. Level 0, `expr` itself, is included only if `zero` is true. Setting
# `action.levelbreak` stops the traversal.
function traverse_levels!(action::LevelAction, spec::LevelSpecRange, expr; zero::Bool = false)
    d = _traverse_levels!(action, spec, expr, 0, Null, 0)
    if zero && ! action.levelbreak && inlevel(spec, 0, d)
        action.parent = Null; action.subind = 0; action.levelind = 0
        action.doaction(action.data, expr)
    end
    nothing
end

# Return the depth of `ex` if `spec` needs it.
function _traverse_levels!(action, spec, ex, l, parent, i)
    isa(ex, Mxpr) || return _level_act!(action, spec, ex, l, 1, parent, i)
    nd = needs_depth(spec)
    nd || l < spec.stop || return _level_act!(action, spec, ex, l, 0, parent, i)
    m = 1
    for j in 1:length(ex)
        dj = _traverse_levels!(action, spec, ex[j], l + 1, ex, j)
        action.levelbreak && return 0
        dj > m && (m = dj)
    end
    _level_act!(action, spec, ex, l, m + 1, parent, i)
end

function _level_act!(action, spec, ex, l, d, parent, i)
    if l > 0 && inlevel(spec, l, d)
        action.parent = parent
        action.subind = i
        action.levelind = l
        action.doaction(action.data, ex)
    end
    d
end
