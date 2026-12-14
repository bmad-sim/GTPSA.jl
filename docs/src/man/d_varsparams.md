# [`vars`, `prms`](@id varsparams)
*Creates a vector of TPSs corresponding to each variable/parameter in the GTPSA*
## Syntax
```
# Dynamic Descriptor Resolution:
Δx  = vars(descriptor)
Δk  = prms(descriptor)
Δx  = vars(ComplexTPS64, descriptor)
Δk  = prms(ComplexTPS64, descriptor)

# Static Descriptor Resolution:
Δx  = vars(TPS64{descriptor})
Δk  = prms(TPS64{descriptor})
Δx  = vars(ComplexTPS64{descriptor})
Δk  = prms(ComplexTPS64{descriptor})
```

## Dynamic `Descriptor` Resolution
`Δx = vars(descriptor)` creates a vector of `TPS64`s corresponding to each of the variables in the GTPSA given by `descriptor`.

------

`Δk = prms(descriptor)` creates a vector of `TPS64`s corresponding to each of the parameters in the GTPSA given by `descriptor`.

------ 
`Δx = vars(ComplexTPS64, descriptor)` and `Δk = prms(ComplexTPS64, descriptor)` create `ComplexTPS64`s instead.

### Examples
```@repl desc4
using GTPSA;  #hide
d5 = Descriptor(3, 5; np=2, po=5, to=5); # 3 vars, 2 params, all to order 5
Δx = vars(d5)
Δxc = vars(ComplexTPS64, d5)
Δkc = prms(ComplexTPS64, d5)
```

## Static `Descriptor` Resolution
`Δx = vars(TPS64{descriptor})` creates a vector of `TPS64{descriptor}`s corresponding to each of the variables in the GTPSA `descriptor`.

------

`Δk = prms(TPS64{descriptor})` creates a vector of `TPS64{descriptor}`s corresponding to each of the parameters in the GTPSA `descriptor`.

------

`ComplexTPS64{descriptor}` in place of `TPS64{descriptor}` creates `ComplexTPS64`s instead.

### Examples
```@repl desc5
using GTPSA;  #hide
d5 = Descriptor(3, 5; np=2, po=5, to=5); # 3 vars, 2 params, all to order 5
Δx = vars(TPS64{d5})
Δxc = vars(ComplexTPS64{d5})
Δk = prms(ComplexTPS64{d5})
```

## Documentation
```@docs
vars
prms
```
