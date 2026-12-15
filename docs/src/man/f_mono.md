# [`mono`](@id mono)
*Creates a TPS corresponding to a specific monomial*
## Syntax
```
m = mono([tpstype, ] monomialindex [, descriptor])

# Static Descriptor resolution:
m = mono(TPS64{descriptor}, monomialindex)
m = mono(ComplexTPS64{descriptor}, monomialindex)

# Dynamic Descriptor resolution:
m = mono(monomialindex [, descriptor])
m = mono(ComplexTPS64, monomialindex [, descriptor])
```

## Description
`monomialindex` can be any of kind monomial indexing: by index, by order, and by sparse monomial. See the [monomial indexing](@ref monoindex) for more details on each.

## Examples
```@repl desc6
using GTPSA;  # hide
d15 = Descriptor(3, 15; np=2, po=15, ko=15, to=15); # 3 vars, 2 params, all to order 15
mono(1)
mono(TPS64{d15}, 1)
mono(ComplexTPS64{d15}, param=1)
mono(TPS64, [3,1,2], d15)
mono(TPS64{d15}, (3,1,2,2,1))
mono([1=>3, 2=>1, 3=>3])
mono((1=>3, 2=>1, 3=>2), d15, params=(1=>2, 2=>1))
```

## Documentation
```@docs
mono
```