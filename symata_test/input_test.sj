T -1^n == Times(-1,Power(1,n))
T (-1)^n == Power(-1,n)

## FIXME: v0.6 no translation for extomx
# ar = [
#      1
#      a + b
#      "cat"

#      f(x)
#     ]

# T ar == [1,a + b,"cat",f(x)]

## Compound expression

## Must have commas here
ar1 = (
     1,
     a + b,
     "cat",

     f(x)
       )

ar2 = begin
     1,
     a + b,
     "cat",
     f(x)
end

## FIXME: v0.6 broke this.
# ar2 = begin
#      1
#      a + b
#      "cat"
#      f(x)
# end


Apply(ClearAll,UserSyms())

# x |> f is f(x)
T (7 |> (x -> x^2)) == 49
T ([a, b] |> Length) == 2
T (2 |> (x -> x^2) |> (x -> x^2)) == 16
