@sjdoc StringInterpolation """
 "string1  \$a string2" interpolates the value of `a` into the string.
"""

set_sysattributes(:StringInterpolation,:Protected)
@builtin function apprules(mx::Mxpr{:StringInterpolation})
    symstring(margs(mx)...)
end

### StringLength

@sjdoc StringLength """
    StringLength(s)

returns the length of the string `s`.
"""
@builtin apprules(mx::Mxpr{:StringLength}) = length(mx[1])

### ToString

@sjdoc ToString """
    ToString(expr)

return a string of the printed form or `expr`.
"""
@builtin apprules(mx::Mxpr{:ToString}) = symstring(mx[1])

### StringJoin

@sjdoc StringJoin """
    StringJoin(s1,s2,...)
    StringJoin([s1,s2,...])

return the concatenated strings.
"""
@mkapprule StringJoin
@doap StringJoin(s::ListT) = join(margs(s))
@doap StringJoin(args::String...) = join(args)

### Characters

@sjdoc Characters """
    Characters(s)

return a `List` of the characters in `String` `s`.
"""
@mkapprule Characters
@doap Characters(s::String) = mxpr(:List, [string(x) for x in s]...)

### StringReverse

@sjdoc StringReverse """
    StringReverse(s)

return string `s` with characters in reverse order.
"""

@mkapprule StringReverse

@doap StringReverse(s::String) = reverse(s)

### StringTake, StringDrop

@sjdoc StringTake """
    StringTake(s, n)

the first `n` characters of `s`; the last `-n` if `n` is negative.
`StringTake(s, [n])` gives the `n`th character, and `StringTake(s, [m, n])` the characters `m` through `n`.
"""

@sjdoc StringDrop """
    StringDrop(s, n)

`s` without the characters that `StringTake(s, n)` gives. The forms of `n` are the same.
"""

@mkapprule StringTake :nargs => 2
@mkapprule StringDrop :nargs => 2

# The range of character indices that spec `n` gives in a string of `len` characters, or nothing.
function string_range(n, len)
    pos(i) = i < 0 ? len + i + 1 : i
    if isa(n, Integer)
        r = n >= 0 ? (1:n) : (len + n + 1:len)
    elseif is_Mxpr(n, :List) && length(n) == 1 && isa(n[1], Integer)
        r = pos(n[1]):pos(n[1])
    elseif is_Mxpr(n, :List) && length(n) == 2 && all(x -> isa(x, Integer), margs(n))
        r = pos(n[1]):pos(n[2])
    else
        return nothing
    end
    (isempty(r) || (first(r) >= 1 && last(r) <= len)) ? r : nothing
end

@doap function StringTake(s::String, n)
    c = collect(s)
    r = string_range(n, length(c))
    r === nothing && (@symwarn("StringTake: cannot take $(wrapout(n)) from a string of length $(length(c))"); return mx)
    String(c[r])
end

@doap function StringDrop(s::String, n)
    c = collect(s)
    r = string_range(n, length(c))
    r === nothing && (@symwarn("StringDrop: cannot drop $(wrapout(n)) from a string of length $(length(c))"); return mx)
    String(deleteat!(c, r))
end

### ToUpperCase

@mkapprule ToUpperCase :nargs => 1
@doap ToUpperCase(s::String) = uppercase(s)

### ToLowerCase

@mkapprule ToLowerCase :nargs => 1
@doap ToLowerCase(s::String) = lowercase(s)

### UpperCaseQ

@mkapprule UpperCaseQ :nargs => 1
@doap UpperCaseQ(s::String) = all(isuppercase, s)


### LowerCaseQ

@mkapprule LowerCaseQ :nargs => 1
@doap LowerCaseQ(s::String) = all(islowercase, s)

### ToCharacterCode

@mkapprule ToCharacterCode :nargs => 1
@doap ToCharacterCode(s::Char) = Int(s)
@doap ToCharacterCode(s::String) = MListA(MxprArgT[Int(c) for c in s])

### FromCharacterCode

@mkapprule FromCharacterCode
@doap FromCharacterCode(i::Int) = Char(i)

## This is where we need pattern matching for instance.
@doap function FromCharacterCode(s::ListT)
    listofpredq(s,integerq) ? _fromcharactercode_list(s) :
       listoflistsofpredq(s,integerq) ? MListA(MxprArgT[ _fromcharactercode_list(x) for x in s]) : mx
end

_fromcharactercode_list(s) = String([Char(i) for i in s])

### LetterNumber

@mkapprule LetterNumber :nargs => 1

@doap LetterNumber(x::String) = length(x) > 1 ? mx : letternumber(x[1])

function letternumber(c::Char)
    Int(uppercase(c)) - 64
end

### DigitQ

@mkapprule DigitQ :nargs =>1
@doap DigitQ(s::Union{Char,AbstractString}) = isdigit(s)

### StringMatchQ

@sjdoc StringMatchQ """
    StringMatchQ(s, patt)

return `True` if the whole string `s` matches `patt`. In the string `patt`, `*` matches any
sequence of characters and `@` any sequence of characters other than upper-case letters,
as in Mma. `patt` may also be a Julia `Regex`.
"""
@mkapprule StringMatchQ :nargs => 2

@doap StringMatchQ(s::AbstractString, r::Regex) = occursin(Regex("^(?:" * r.pattern * ")\$"), s)
@doap StringMatchQ(s::AbstractString, p::AbstractString) = occursin(mma_string_pattern(p), s)

# Mma string pattern with wildcards * and @ to a Regex matching the whole string.
function mma_string_pattern(p::AbstractString)
    io = IOBuffer()
    print(io, "^")
    for c in p
        if c == '*'
            print(io, ".*")
        elseif c == '@'
            print(io, "[^A-Z]*")
        else
            c in "\\^\$.|?*+()[]{}" && print(io, '\\')
            print(io, c)
        end
    end
    print(io, "\$")
    Regex(String(take!(io)), "s")
end

### StringSplit

@mkapprule StringSplit
@doap StringSplit(s::String) = MList(split(s)...)
@doap StringSplit(s::String, d::Union{String,Regex}) = MList(split(s,d)...)

@sjdoc MathematicaFullFormString """
    MathematicaFullFormString(expr)

return a string with `expr` in Mathematica `FullForm` syntax, with square brackets, for example
`"Plus[Power[x,2],f[y]]"`.
"""

@mkapprule MathematicaFullFormString  :nargs => 1

@doap MathematicaFullFormString(x) = SymataIO.symata_to_mma_fullform_string(x)
