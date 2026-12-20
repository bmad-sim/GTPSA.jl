# [`mono`](@id mono)
*Creates a TPS corresponding to a specific monomial*
## Syntax
```
# Dynamic Descriptor Resolution:
m = mono([descriptor, ] monomialindex)

# Static Descriptor Resolution:
m = mono(Val(descriptor), monomialindex)
```

## Description
`monomialindex` can be any of kind monomial indexing: by index, by order, and by sparse monomial. See the [monomial indexing](@ref monoindex) for more details on each. A parameter can also be specified with `mono(descriptor; param=i)`. `mono` returns a `TPS64`, and without `descriptor` it uses `GTPSA.desc_current`.

## Examples
```@repl desc6
using GTPSA;  # hide
d15 = Descriptor(3, 15; np=2, po=15, ko=15, to=15); # 3 vars, 2 params, all to order 15
mono(1)
mono(Val(d15), 1)
mono(Val(d15), param=1)
mono(d15, [3,1,2])
mono(Val(d15), (3,1,2,2,1))
mono([1=>3, 2=>1, 3=>3])
mono(d15, (1=>3, 2=>1, 3=>2), params=(1=>2, 2=>1))
```

## Documentation
```@docs
mono
```
