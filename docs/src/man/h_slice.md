# [Slicing and `par`](@id slice)
*Indexing a specific polynomial within the TPS*

## Slicing a TPS
A polynomial within the TPS with certain variable orders can be extracted by slicing the TPS: an index with a colon is a slice, and returns a TPS. When indexing by order, a colon (`:`) can be used in place for a variable order to include all orders of that variable. If the last specified index is a colon, then the rest of the variable and parameter indices are assumed to be colons (else, they are assumed to be zero, following the convention of monomial coefficient indexing).

```@repl slice
using GTPSA;  #hide
d = Descriptor(5, 10; np=2, po=10, to=10);
Δx = vars(d);
Δk = prms(d);
f = 2*Δx[1]^2*Δx[3] + 3*Δx[1]^2*Δx[2]*Δx[3]*Δx[4]^2*Δx[5]*Δk[1] + 6*Δx[3] + 5
g = f[(2,:,1)]
h = f[(2,:,1,:)]
```

A TPS can also be sliced with indexing by pairs. A colon in place of an order includes all orders of that variable or parameter. If a colon is included anywhere among the pairs, then all orders of all variables and parameters not explicity specified will be included. With `prms=:`, only those of the parameters are:

```@repl slice
g = f[1=>2, 2=>:, 3=>1]
h = f[1=>2, 3=>1, :]  # Colon position is irrelevant in slicing with pairs
fk = f[1=>2, 2=>:, 3=>1, 4=>:, 5=>:, prms=:]
```

All terms with one variable to first order can be extracted with its index and a colon:

```@repl slice
fΔx3 = f[3,:]
fΔk1 = f[:, prms=1=>1]
```

## `par`

`par` is very similar to slicing a TPS, with two differences:

1. The specified variables and parameters are removed from the resulting slice
2. A colon is always presumed for unincluded variables/parameters

An integer index is that variable, to first order.

### Syntax
```
f = par(tps, monomialindex...)
GTPSA.par!(f, tps, monomialindex...)
GTPSA.slice!(f, tps, monomialindex...)  # in-place tps[monomialindex...]
```

### Description
`monomialindex` is any of the indices above. See the [monomial indexing](@ref monoindex) for more details.

### Examples

```@repl par
using GTPSA;  #hide
d = Descriptor(5, 10; np=2, po=10, to=10);
Δx = vars(d);
Δk = prms(d);
f = 2*Δx[1]^2*Δx[3] + 3*Δx[1]^2*Δx[2]*Δx[3]*Δx[4]^2*Δx[5]*Δk[1] + 6*Δx[3] + 5
par(f, 3)
par(f, prms=1=>1)
par(f, (2,:,1))
par(f, (2,0,1))
par(f, 1=>2, 3=>1)
par(f, (2,:,1), prms=1=>1)
```

### Documentation
```@docs
par
GTPSA.par!
GTPSA.slice!
```




