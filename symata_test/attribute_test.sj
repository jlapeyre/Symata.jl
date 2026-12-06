       ClearAll(a)
T   Protect(a) == ["a"]
T   Attributes(a) == [Protected]
T   Unprotect(a) == ["a"]
T   Attributes(a) == []
       ClearAll(a)

# Attributes(f) = list replaces the attributes
ClearAll(f, g)
SetAttributes(f, Orderless)
Attributes(f) = [HoldAll, Listable]
T Attributes(f) == [HoldAll, Listable]
# lists of symbols and attributes
SetAttributes([f, g], [Flat, Orderless])
T Attributes(g) == [Flat, Orderless]
ClearAttributes([f, g], [Flat, Orderless, HoldAll, Listable])
T Attributes(f) == []
T Attributes(g) == []
# A stored value is evaluated again when attributes change
ClearAll(f, x, t)
t = NestList(f, x, 2)
SetAttributes(f, Flat)
T t == [x, f(x), f(x)]
ClearAll(f, g, x, t)
# Listable with lists of unequal length: unevaluated
SetAttributes(f, Listable)
T f([1, 2], [3, 4, 5]) == Unevaluated(f([1, 2], [3, 4, 5]))
T Head(f([1, 2], [3, 4, 5])) == f
ClearAll(f)
