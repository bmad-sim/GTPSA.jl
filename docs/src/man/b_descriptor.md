# [`Descriptor`](@id descriptor)
*Defines the number of variables, number of parameters, and order(s) for each in the GTPSA*
## Syntax
```
d = Descriptor(nv, vo)
d = Descriptor(nv, vo; np=0, po=1, ko=1, to=vo+po, no=nothing)

GTPSA.desc_current = d # Used in dynamic Descriptor resolution
```

## Description
`d = Descriptor(nv, vo)` defines a GTPSA `Descriptor` with `nv` variables and a truncation order `vo`.

`d = Descriptor(nv, vo; np, po)` adds `np` parameters. The variables part of a monomial is truncated at order `vo`, and the parameters part at order `po`. The whole monomial is truncated at order `to`, which is `vo+po` by default. (MAD-NG calls `vo` `mo`, and uses `mo` for the total order elsewhere; GTPSA.jl uses `vo` and `to` only.)

`ko` is the truncation order of the parameters part of monomials that contain two or more parameters (cross terms). The default `ko = 1` keeps no cross terms: with `np = 2` and `po = 2`, `k1^2` and `k2^2` are kept but `k1*k2` is not.

`no` gives an individual truncation order to each of the `nv` variables and `np` parameters. `vo` is raised to the largest order of the variables in `no`, and `po` to the largest order of the parameters.

`GTPSA.varsord(d)`, `GTPSA.prmsord(d)` and `GTPSA.totalord(d)` return `vo`, `po` and `to` of a `Descriptor` or of a `TPS`.

With any of these truncations, the monomials a `Descriptor` keeps include every divisor of each of them, so sums, products and functions of TPSs are exact for all the monomials it keeps. A derivative or a quotient by a variable lacks the terms that come from monomials it drops (they are 0). A composition (or inverse) of maps is exact if the substitution maps no dropped monomial to a kept one; otherwise dropped terms contribute to kept ones. E.g. with `no=[2, 4]`, `x → x + 0.5y^2` turns the dropped `x^3` into `x^2 y^2`, which is kept (0.17 instead of 0.47 in one example); with only a total order, a scalar part of the substituted map does the same; and with `vo < to`, `x → x + f(k)` (e.g. a fixed point that depends on the parameters `k`) makes the terms above total order `vo` wrong.

-----

`GTPSA.desc_current` is a global variable that is set each time a user creates a new `Descriptor`, and can also be set manually by a user. `GTPSA.desc_current` defines the `Descriptor` to use when [dynamic `Descriptor` resolution](@ref descmodes) is used and a `Descriptor` cannot be inferred, e.g. when calling `TPS(a)` where `a` is not a `TPS`. 


## Examples
```@repl
using GTPSA #hide
da = Descriptor(2, 10)
db = Descriptor(3, 5; no=[1, 2, 3])
dc = Descriptor(3, 4; np=1, po=2)
dd = Descriptor(2, 8; np=2, po=7, ko=7, to=8, no=[6, 5, 4, 3])
GTPSA.desc_current = da
```

## Documentation
```@docs
Descriptor
```