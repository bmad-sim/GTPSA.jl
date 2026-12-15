# [All Overloaded Functions](@id all)
The following functions from Base have been overloaded for operations with `TPS`:
```
+, -, *, /, ^, ∘, inv, atan, hypot, abs, sqrt, exp, log, sin, cos, 
tan, csc, sec, cot, sinc, sinh, cosh, tanh, csch, sech, coth, asin, 
acos, atan, acsc, asec, acot, asinh, acosh, atanh, acsch, asech, 
acoth, zero, zeros, one, ones, real, imag, conj, angle, complex, 
promote_rule, getindex, setindex!, ==, <, >, <=, >=, !=, isequal, 
isless, hash, isinf, isnan, isfinite, isinteger, show, copy, copy!, 
lastindex, firstindex, rand, unsafe_convert, eps, floatmin, floatmax, 
signbit, sincos
```

The comparison operators work as for the `Dual` numbers of `ForwardDiff.jl`: `==` and `isequal` compare all monomial coefficients, and `<`, `<=` and `isless` compare the coefficients in order of the monomial index, the scalar part first. A number compares as a `TPS` with only a scalar part. `isapprox` (`≈`) is not overloaded; as for `Dual` numbers, it compares the scalar parts, and the other coefficients only matter if both scalar parts are zero. `isinf`, `isnan`, `isfinite` and `isinteger` apply to the scalar part.

With `ForwardDiff.jl` or `ReverseDiff.jl` loaded, a `TPS64` combines with a `Dual` or a `TrackedReal` as a `Dual` or a `TrackedReal` whose value is a `TPS64` (a `TPS` cannot hold them), so that e.g. `ForwardDiff.derivative` can differentiate a function returning a `TPS64`.

`zeros` and `ones` are overloaded from Base so that allocated `TPS`s are placed in each element. Because of the mutability of `TPS`, if we didn't explicity overload these functions every element would correspond to the exact same heap-allocated TPS.

`GTPSA.jl` overloads (and exports) the following functions from the corresponding packages:
 **`LinearAlgebra`**: `norm`
**`SpecialFunctions`**: `erf`, `erfc`, `erfcx`, `erfi`

`GTPSA.jl` also provides the following math functions NOT included in Base or any of the above packages (and not already documented in [`TPS`-Specific Functions](@ref tpsmethods)):
```
unit, sincu, sinhc, sinhcu, asinc, asincu, asinhc, asinhcu, wf, polar, rect,
sinhcosh, sincosq, sinhcoshq, sincosmq, sinhcoshmq, divc
```
If there is a mathematical function in Base which you'd like and is not included in the above list, feel free to submit an [issue](https://github.com/bmad-sim/GTPSA.jl/issues).

## Mutable Mathematics Interface
For every math function, `GTPSA.jl` provides mutating functions to set an allocated `TPS` in-place. For non-arithmetic operators, this is denoted with a bang (!) symbol. E.g. for `sin(a)`, there also exists `GTPSA.sin!(b, a)` where `b` is set equal to `sin(a)`. Aliasing (`b === a`) for all operators is allowed in GTPSA.

For the arithmetic operators `+`, `-`, `*`, `/`, `^`, there are the corresponding in-place functions `GTPSA.add!(c, a, b)`, `GTPSA.sub!(c, a, b)`, `GTPSA.mul!(c, a, b)`, `GTPSA.div!(c, a, b)`, and `GTPSA.pow!(c, a, b)`. While `c` must be an allocated `TPS`, `a` and `b` could be a `TPS` or any `Number` type, so long as they can be appropriately converted to the destination `TPS` parametric number type. Aliasing for all arithmetic operators (`a === b === c`) is allowed in GTPSA.

