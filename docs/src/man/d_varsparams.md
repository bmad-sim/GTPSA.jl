# [`vars`, `prms`](@id varsparams)
*Creates a vector of TPSs corresponding to each variable/parameter in the GTPSA*
## Syntax
```
# Dynamic Descriptor Resolution:
Δx  = vars(descriptor)
Δk  = prms(descriptor)

# Static Descriptor Resolution:
Δx  = vars(Val(descriptor))
Δk  = prms(Val(descriptor))
```

## Dynamic `Descriptor` Resolution
`Δx = vars(descriptor)` creates a vector of `TPS64`s corresponding to each of the variables in the GTPSA given by `descriptor`.

------

`Δk = prms(descriptor)` creates a vector of `TPS64`s corresponding to each of the parameters in the GTPSA given by `descriptor`.

------ 
Without `descriptor`, `vars()` and `prms()` use `GTPSA.desc_current`. For `ComplexTPS64`s, use `complex.(vars(descriptor))`; real and complex `TPS`s can also be mixed in expressions, e.g. `Δx[1] + im*Δx[2]`.

### Examples
```@repl desc4
using GTPSA;  #hide
d5 = Descriptor(3, 5; np=2, po=5, to=5); # 3 vars, 2 params, all to order 5
Δx = vars(d5)
Δk = prms(d5)
z = Δx[1] + im*Δx[2]
```

## Static `Descriptor` Resolution
`Δx = vars(Val(descriptor))` creates a vector of `TPS64{descriptor}`s corresponding to each of the variables in the GTPSA `descriptor`.

------

`Δk = prms(Val(descriptor))` creates a vector of `TPS64{descriptor}`s corresponding to each of the parameters in the GTPSA `descriptor`.

### Examples
```@repl desc5
using GTPSA;  #hide
d5 = Descriptor(3, 5; np=2, po=5, to=5); # 3 vars, 2 params, all to order 5
Δx = vars(Val(d5))
Δk = prms(Val(d5))
```

## Documentation
```@docs
vars
prms
```
