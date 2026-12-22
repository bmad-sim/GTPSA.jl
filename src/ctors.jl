# Vector of the variables (or parameters if prm) of the Descriptor as TPSs of type T
function unit_tps(::Type{T}, desc::Descriptor, prm::Bool) where {T<:TPS64}
  desc.desc != C_NULL || error("Descriptor not defined!")
  nv = numvars(desc)
  n = prm ? numprms(desc) : nv
  x = Vector{T}(undef, n)
  for i=1:n
    t = T(desc.desc, MAD_TPSA_DEFAULT)
    @inbounds t[(prm ? nv : 0)+i] = 1
    @inbounds x[i] = t
  end
  return x
end
unit_tps(d::Descriptor, prm) = unit_tps(TPS64{Dynamic}, d, prm)
unit_tps(::Val{D}, prm) where {D} = unit_tps(TPS64{D}, check_desc(D), prm)

# (Val{D} cannot be restricted to Descriptors in a signature)
check_desc(d::Descriptor) = d
check_desc(d) = error("Expected a `Descriptor` `d` as `d` or `Val(d)`, received `Val($d)`")

"""
    vars(d::Descriptor=GTPSA.desc_current)
    vars(Val(d::Descriptor))

Returns a `Vector` of `TPS64`s corresponding to the variables of the `Descriptor` `d`, each 
with its first order monomial coefficient set to 1. `d` gives dynamic `Descriptor` resolution 
(`TPS64{GTPSA.Dynamic}`s), `Val(d)` static (`TPS64{d}`s). Use `complex.(vars(d))` for 
`ComplexTPS64`s.
"""
vars(d::Union{Descriptor,Val}=current_descriptor()) = unit_tps(d, false)

"""
    prms(d::Descriptor=GTPSA.desc_current)
    prms(Val(d::Descriptor))

Returns a `Vector` of `TPS64`s corresponding to the parameters of the `Descriptor` `d`, each 
with its first order monomial coefficient set to 1. The arguments are as for `vars`.
"""
prms(d::Union{Descriptor,Val}=current_descriptor()) = unit_tps(d, true)

"""
    mono([d::Descriptor, ] monomialindex...; prms=())
    mono(Val(d::Descriptor), monomialindex...; prms=())

Returns a `TPS64` with the specified monomial set to 1. The index is as for `t[...]` (see the 
Monomial Indexing section of the GTPSA manual): this function is equivalent to 
`t = TPS64(d); t[monomialindex...] = 1`.

As for `vars`, `d` gives dynamic `Descriptor` resolution, `Val(d)` static; without `d`, 
`GTPSA.desc_current` is used (dynamic). Without a monomial, the `TPS` is zero.

# Examples: By monomial index, and a parameter
```julia-repl
julia> d = Descriptor(3, 10; np=2, po=10, ko=10, to=10);

julia> mono(1)
TPS64{GTPSA.Dynamic}:
Descriptor(3, 10; np=2, po=10, ko=10, to=10)
 COEFFICIENT             ORDER   EXPONENTS
 1.0000000000000000E+00    1     1 0  0

julia> mono(Val(d), prms=2=>1)
TPS64{Descriptor(3, 10; np=2, po=10, ko=10, to=10)}:
 COEFFICIENT             ORDER   EXPONENTS
 1.0000000000000000E+00    1     0 0  0  5^1
```

# Examples: By orders
```julia-repl
julia> mono((1,2,3))
TPS64{GTPSA.Dynamic}:
Descriptor(3, 10; np=2, po=10, ko=10, to=10)
 COEFFICIENT             ORDER   EXPONENTS
 1.0000000000000000E+00    6     1 2  3

julia> mono(d, (0,0,3,2,1))
TPS64{GTPSA.Dynamic}:
Descriptor(3, 10; np=2, po=10, ko=10, to=10)
 COEFFICIENT             ORDER   EXPONENTS
 1.0000000000000000E+00    6     0 0  3  4^2  5^1

julia> mono(Val(d), (1,0,0,0,1))
TPS64{Descriptor(3, 10; np=2, po=10, ko=10, to=10)}:
 COEFFICIENT             ORDER   EXPONENTS
 1.0000000000000000E+00    2     1 0  0  5^1
```

# Examples: By pairs variable => order
```julia-repl
julia> mono(1=>1)
TPS64{GTPSA.Dynamic}:
Descriptor(3, 10; np=2, po=10, ko=10, to=10)
 COEFFICIENT             ORDER   EXPONENTS
 1.0000000000000000E+00    1     1 0  0

julia> mono(2=>1)
TPS64{GTPSA.Dynamic}:
Descriptor(3, 10; np=2, po=10, ko=10, to=10)
 COEFFICIENT             ORDER   EXPONENTS
 1.0000000000000000E+00    1     0 1  0

julia> mono(d, 1=>1, prms=2=>1)
TPS64{GTPSA.Dynamic}:
Descriptor(3, 10; np=2, po=10, ko=10, to=10)
 COEFFICIENT             ORDER   EXPONENTS
 1.0000000000000000E+00    2     1 0  0  5^1
```
"""
mono(d::Descriptor, idx::Vararg{Any,N}; prms=()) where {N} = unit_mono(TPS64{Dynamic}(d), idx, prms)
mono(::Val{D}, idx::Vararg{Any,N}; prms=()) where {D,N} = unit_mono(TPS64{check_desc(D)}(), idx, prms)
mono(idx::Vararg{Any,N}; prms=()) where {N} = mono(current_descriptor(), idx...; prms=prms)

function unit_mono(t::TPS64, idx, prms)
  idx === () && prms === () || (t[idx..., prms=prms] = 1)
  return t
end
