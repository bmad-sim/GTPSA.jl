# Vector of the variables (or parameters if prm) of the Descriptor as TPSs of type T
function unit_tps(::Type{T}, d::Union{Descriptor,Nothing}, prm::Bool) where {D,T<:TPS{D}}
  desc = resolve_desc(D, d)
  desc.desc != C_NULL || error("Descriptor not defined!")
  nv = numvars(desc)
  n = prm ? numparams(desc) : nv
  x = Vector{T}(undef, n)
  for i=1:n
    t = T(desc.desc, MAD_TPSA_DEFAULT)
    @inbounds t[(prm ? nv : 0)+i] = 1
    @inbounds x[i] = t
  end
  return x
end
unit_tps(::Type{TPS64}, d, prm) = unit_tps(TPS64{Dynamic}, d, prm)
unit_tps(::Type{ComplexTPS64}, d, prm) = unit_tps(ComplexTPS64{Dynamic}, d, prm)
unit_tps(::Type{TPS64}, ::Val{D}, prm) where {D} = unit_tps(TPS64{D}, nothing, prm)
unit_tps(::Type{ComplexTPS64}, ::Val{D}, prm) where {D} = unit_tps(ComplexTPS64{D}, nothing, prm)

"""
    vars([tpstype, ] d::Descriptor)
    vars([tpstype, ] Val(d::Descriptor))
    vars(tpstype)

Returns a `Vector` of `TPS`s corresponding to the variables of the `Descriptor` `d`, each 
with its first order monomial coefficient set to 1. `tpstype` is `TPS64` (the default) or 
`ComplexTPS64`. `d` gives dynamic `Descriptor` resolution, `Val(d)` static; without `d`, 
`GTPSA.desc_current` is used (dynamic):

| Call                              | Result                                                     |
| :-------------------              | :--------------------------------------------              |
| `vars(d)`                         | `TPS64{GTPSA.Dynamic}`s with `Descriptor` `d`              |
| `vars(ComplexTPS64, d)`           | `ComplexTPS64{GTPSA.Dynamic}`s with `Descriptor` `d`       |
| `vars(Val(d))`                    | `TPS64{d}`s (static `Descriptor` resolution)               |
| `vars(ComplexTPS64, Val(d))`      | `ComplexTPS64{d}`s (static `Descriptor` resolution)        |
"""
vars(d::Union{Descriptor,Val}) = unit_tps(TPS64, d, false)
vars(T::Union{Type{TPS64},Type{ComplexTPS64}}, d::Union{Descriptor,Val,Nothing}=nothing) =
  unit_tps(T, d, false)

"""
    prms([tpstype, ] d::Descriptor)
    prms([tpstype, ] Val(d::Descriptor))
    prms(tpstype)

Returns a `Vector` of `TPS`s corresponding to the parameters of the `Descriptor` `d`, each 
with its first order monomial coefficient set to 1. The arguments are as for `vars`.
"""
prms(d::Union{Descriptor,Val}) = unit_tps(TPS64, d, true)
prms(T::Union{Type{TPS64},Type{ComplexTPS64}}, d::Union{Descriptor,Val,Nothing}=nothing) =
  unit_tps(T, d, true)

"""
    mono([tpstype, ] monomialindex [, d::Descriptor]; param=nothing, params=nothing)

Returns a `TPS` of type `tpstype` (which defaults to `TPS64`) with the specified monomial set to 1. 
Any of the three monomial indexing schemes (by order, sparse monomial, or monomial index -- see 
the Monomial Indexing section of the GTPSA manual for more details) may be used to specify the 
monomial to set to one. E.g. a call to this function is equivalent to doing 
`t = tpstype(d); t[monomialindex] = 1`.

`d` may only be specified for dynamic `Descriptor` resolution; else `GTPSA.desc_current` is used.

# Examples: Variable/Parameter Index:
```julia-repl
julia> d = Descriptor(3, 10; np=2, po=10, ko=10, to=10);

julia> mono(1)
TPS64{GTPSA.Dynamic}:
 Coefficient                Order   Exponent
  1.0000000000000000e+00      1      1   0   0   |   0   0


julia> mono(ComplexTPS64, 1)
ComplexTPS64{GTPSA.Dynamic}:
 Real                     Imag                       Order   Exponent
  1.0000000000000000e+00   0.0000000000000000e+00      1      1   0   0   |   0   0


julia> mono(ComplexTPS64{d}, param=2)
ComplexTPS64{Descriptor(NV=3, MO=10, NP=2, PO=10, TO=10)}:
 Real                     Imag                       Order   Exponent
  1.0000000000000000e+00   0.0000000000000000e+00      1      0   0   0   |   0   1
```

# Examples: Monomial Index-by-Order
```julia-repl
julia> mono([1,2,3])
TPS64{GTPSA.Dynamic}:
 Coefficient                Order   Exponent
  1.0000000000000000e+00      6      1   2   3   |   0   0


julia> mono([0,0,3,2,1], d)
TPS64{GTPSA.Dynamic}:
 Coefficient                Order   Exponent
  1.0000000000000000e+00      6      0   0   3   |   2   1


julia> mono(TPS64{d}, [1,0,0,0,1])
TPS64{Descriptor(NV=3, MO=10, NP=2, PO=10, TO=10)}:
 Coefficient                Order   Exponent
  1.0000000000000000e+00      2      1   0   0   |   0   1
```

# Examples: Monomial Index-by-Sparse Monomial
```julia-repl
julia> mono([1=>1])
TPS64{GTPSA.Dynamic}:
 Coefficient                Order   Exponent
  1.0000000000000000e+00      1      1   0   0   |   0   0


julia> mono([2=>1])
TPS64{GTPSA.Dynamic}:
 Coefficient                Order   Exponent
  1.0000000000000000e+00      1      0   1   0   |   0   0


julia> mono([1=>1], d, params=[2=>1])
TPS64{GTPSA.Dynamic}:
 Coefficient                Order   Exponent
  1.0000000000000000e+00      2      1   0   0   |   0   1
```
"""
function mono(
  ::Type{T}, 
  v::Union{TPSIndexType,Nothing}=nothing, 
  d::Union{Descriptor,Nothing}=nothing; 
  param::Union{Integer,Nothing}=nothing, 
  params::Union{SMIndexType,Nothing}=nothing
) where {T<:TPS}
  t = T(d)
  t[v, param=param, params=params] = 1
  return t
end

mono(::Type{T}, d::Descriptor; param=nothing, params=nothing) where {T<:TPS} =
  mono(T, nothing, d; param=param, params=params)
mono(v::Union{TPSIndexType,Nothing}=nothing, d::Union{Descriptor,Nothing}=nothing; param=nothing,
     params=nothing) = mono(TPS64, v, d; param=param, params=params)
mono(d::Descriptor; param=nothing, params=nothing) =
  mono(TPS64, nothing, d; param=param, params=params)
