## This code is autoloaded when trigger symbols are encountered when reading input.
## See src/autoload.jl for autoloading code and list of symbols that trigger it.
## These protected symbols must be entered in src/protected_symbols. So, three places.
## Symbols listed in src/protected_symbols are not returned by UserSyms().
## Some of these could easily be written in Julia. But, it is a good idea for Symata to eat its own dogfood.

### Through

Unprotect(Through)
Through(h_(a__)(args__),h_) := h(Apply(Sequence,Map( ηηη -> Apply(ηηη,[args]), [a])))
Through(h_(a__)(args__)) := h(Apply(Sequence,Map( ηηη -> Apply(ηηη,[args]), [a])))
Protect(Through)

### Operate

Unprotect(Operate)
Operate(p_, f_(x__)) := p(f)(x)
Protect(Operate)

### ExpToTrig

Unprotect(ExpToTrig)
ExpToTrig(ex_) := ReplaceRepeated(ex, E^(x_) => Cosh(x) + Sinh(x))
Protect(ExpToTrig)

### ExpandCos, ExpandSin, ExpandSinCos

Unprotect(ExpandSinRule, ExpandCosRule, ExpandCos, ExpandSin, ExpandSinCos)

ExpandSinRule := Sin(a_ + b__) .> Cos(Plus(b))*Sin(a) + Cos(a)*Sin(Plus(b))
ExpandCosRule := Cos(a_ + b__) .> Cos(a)*Cos(Plus(b)) - Sin(a)*Sin(Plus(b))
ExpandCos(ex_) := ReplaceRepeated(ex, ExpandCosRule)
ExpandSin(ex_) := ReplaceRepeated(ex, ExpandSinRule)
ExpandSinCos(ex_) := ex .// [ExpandSinRule, ExpandCosRule]

Protect(ExpandSinRule, ExpandCosRule, ExpandCos, ExpandSin, ExpandSinCos)

### Subdivide

@sjdoc Subdivide """
    Subdivide(n)

is equivalent to `Range(0,n)/n`.

    Subdivide(xmax, n)

is equivalent to `xmax*Range(0,n)/n`

    Subdivide(xmin, xmax, n)

is equivalent to `xmin + (xmax-xmin)*Range(0,n)/n`.
"""

Unprotect(Subdivide)
Subdivide(n_) := Range(0,n)/n
Subdivide(xmax_, n_) := xmax*Range(0,n)/n
Subdivide(xmin_, xmax_, n_) := xmin + (xmax-xmin)*Range(0,n)/n
Protect(Subdivide)


### TakeDrop

## Note: this is wrong for many `seq's`
Unprotect(TakeDrop)
TakeDrop(x_, seq_) := [Take(x,seq), Drop(x,seq)]
TakeDrop(x_, seq1_, seq2_) := [Take(x,seq1,seq2), Drop(x,seq1,seq2)]
Protect(TakeDrop)

### ArrayDepth

Unprotect(ArrayDepth)
ArrayDepth(x_) := Length(Dimensions(x))
Protect(ArrayDepth)

### TensorRank

Unprotect(TensorRank)
TensorRank(x_) := Length(Dimensions(x))
Protect(TensorRank)

### Divide

Unprotect(Divide)
Divide(x_, y_) := x/y
Protect(Divide)

## ListCorrelate and ListConvolve are ok here for symbolic elements. For numeric, they are very slow.
## These are mostly for demonstration.

### ListCorrelate

Unprotect(ListCorrelate)
ListCorrelate(ker_List, list_List) := Module([pl,zzz],
                                    (
                                     pl = Partition(list, Length(ker), 1),
                                     Map( Function(zzz, Dot(ker,zzz)), pl)))
Protect(ListCorrelate)


### ListConvolve

Unprotect(ListConvolve)
ListConvolve(ker_List, list_List) := Module([pl,zzz,rker],
                                    (
                                     pl = Partition(list, Length(ker), 1),
                                     rker = Reverse(ker),
                                     Map( Function(zzz, Dot(rker,zzz)), pl)))
Protect(ListConvolve)

### Accumulate

Unprotect(Accumulate)
Accumulate(list_) := Rest(FoldList(Plus,0,list))
Protect(Accumulate)

### NextPrime

Unprotect(NextPrime)
NextPrime(x_Integer) := NestWhile( zz -> zz + 1 , x + 1, yy -> Not(PrimeQ(yy)))
Protect(NextPrime)

### FixedPoint

Unprotect(FixedPoint)

FixedPoint(f_,ex_) := Module([res = f(ex), res1],
                             (While(
                                    res !== res1,
                                    (res1 = res,
                                     res = f(res1))) , res))

FixedPoint(f_,ex_, max_) := Module([res = f(ex), res1, n = 0],
                             (While(
                                    res !== res1,
                                    (
                                     n += 1,
                                     If(n>max,Break()),
                                     res1 = res,
                                     res = f(res1))) , res))


FixedPoint(f_,ex_, Rule(SameTest, test_)) := FixedPoint(f,ex,Infinity,Rule(SameTest, test_))

FixedPoint(f_,ex_, max_, Rule(SameTest, test_)) := Module([res = f(ex), res1, n = 0],
                             (While(
                                    ! test(res,res1),
                                    (
                                     n += 1,
                                     If(n>max,Break()),
                                     res1 = res,
                                     res = f(res1))) , res))

Protect(FixedPoint)

### FlattenAt

Unprotect(FlattenAt)
@sjdoc FlattenAt """
    FlattenAt(list,n)

flattens a sublist at position `n` in `list`.

    FlattenAt(list,[i,j,..]).

flatten part at position `[i,j,...]`.

    FlattenAt(list,[[i,j,..],[k,l,...]])

flatten parts at multiple positions.

    FlattenAt(positions)

returns an operator that flattens at `positions`.
"""
FlattenAt(list_, [pos__Integer]) := ReplacePart(list, [pos] => Splat(Flatten(list[pos])))
FlattenAt(list_, pos_Integer) := ReplacePart(list, pos => Splat(Flatten(list[pos])))
FlattenAt(list_, [posns__List]) := ReplacePart(list, Map(Function(p, p => Splat(Flatten(list[Splat(p)]))), [posns]))
@curry_second FlattenAt
Protect(FlattenAt)

### Normal

Unprotect(Normal)

Normal(ex_) := ReplaceAll(ex, Order(x__) => Sequence())

Protect(Normal)
