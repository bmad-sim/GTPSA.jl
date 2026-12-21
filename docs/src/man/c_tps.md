# [`TPS64`, `ComplexTPS64`](@id tps)
*Truncated Power Series structs*
```
TPS64{D} <: Real
ComplexTPS64{D} <: Number
```

`TPS64` has `Float64` monomial coefficients, and `ComplexTPS64` has `ComplexF64` monomial coefficients. *Currently, GTPSA only supports `TPS`s with `Float64` or `ComplexF64` monomial coefficients.*

`D` is either a `Descriptor` (for static `Descriptor` resolution) or `GTPSA.Dynamic` (for dynamic `Descriptor` resolution). 

`TPS{D}` is the union of `TPS64{D}` and `ComplexTPS64{D}`, and `TPS` (without `D`) matches any of them, e.g. in method signatures. `GTPSA.tpstype(T, D)` returns `TPS64{D}` for `T = Float64` and `ComplexTPS64{D}` for `T = ComplexF64`.

## Syntax
```
# Dynamic Descriptor resolution:
t = TPS64([number] [, descriptor]) 
t = TPS64(tps [, descriptor]) 

# Static Descriptor resolution:
t = TPS64{descriptor}([number|tps])
```
The same applies to `ComplexTPS64`.

## Dynamic `Descriptor` Resolution
`t = TPS64([number] [, descriptor])` constructs a new `TPS64`, equal to `number` if provided, using the `Descriptor` passed or `GTPSA.desc_current` if none is passed. `t = TPS64(tps [, descriptor])` copies `tps`:

| Ctor Call                     | Descriptor                                                      |
| :-------------------          | :--------------------------------------------                   |
| `TPS64()`                     | `GTPSA.desc_current`                                            |
| `TPS64(descriptor)`           | `descriptor`                                                    |
| `TPS64(number)`               | `GTPSA.desc_current`                                            |
| `TPS64(number, descriptor)`   | `descriptor`                                                    |
| `TPS64(tps)`                  | That of `tps` (and its resolution mode)                         |
| `TPS64(tps, descriptor)`      | `descriptor` (copies + changes `Descriptor`!)                   |

If changing the `Descriptor` of a `TPS`, the number of variables + number of parameters must be equivalent, and invalid monomials in the new `Descriptor` will be removed.

### Examples
```@repl desc2
using GTPSA;  #hide
d1 = Descriptor(1, 1); # 1 variable to order 1
t1_1 = TPS64()
t2_1 = ComplexTPS64(5im)
t3_1 = ComplexTPS64(t2_1)
d10 = Descriptor(1, 10); # New Descriptor to order 10
t1_2 = TPS64() # Uses d10
t2_2 = ComplexTPS64(6)
t3_2 = ComplexTPS64(t1_1, d10) # Promotes and changes Descriptor
```

## Static `Descriptor` Resolution
`t = TPS64{descriptor}([number|tps])` constructs a new `TPS64` using `descriptor`, equal to `number` or a copy of `tps` if provided. If `tps` has a different `Descriptor`, then this will change the `Descriptor`: the i-th variable/parameter of `tps` becomes the i-th of the new `TPS` (the parameters are numbered after the variables, so with more variables a parameter becomes a variable), and the monomials that `descriptor` does not have are dropped.

### Examples
```@repl desc3
using GTPSA;  #hide
d1 = Descriptor(1, 1); # 1 variable to order 1
t1_1 = TPS64{d1}()
t2_1 = ComplexTPS64{d1}(5im)
t3_1 = ComplexTPS64{d1}(t2_1)
d10 = Descriptor(1, 10); # New Descriptor to order 10
t1_2 = TPS64{d10}() # Uses d10
t2_2 = ComplexTPS64{d10}(6)
t3_2 = ComplexTPS64{d10}(t1_1) # Promotes and changes Descriptor
```

## Documentation
```@docs
TPS64
TPS
GTPSA.tpstype
```
