# Vector of the variables (or parameters if prm) of the Descriptor as TPSs of type T
function unit_tps(::Type{T}, desc::Descriptor, prm::Bool) where {T<:TPS64}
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
vars(d::Union{Descriptor,Val}=GTPSA.desc_current) = unit_tps(d, false)

"""
    prms(d::Descriptor=GTPSA.desc_current)
    prms(Val(d::Descriptor))

Returns a `Vector` of `TPS64`s corresponding to the parameters of the `Descriptor` `d`, each 
with its first order monomial coefficient set to 1. The arguments are as for `vars`.
"""
prms(d::Union{Descriptor,Val}=GTPSA.desc_current) = unit_tps(d, true)

"""
    mono([d::Descriptor, ] monomialindex; param=nothing, params=nothing)
    mono(Val(d::Descriptor), monomialindex; param=nothing, params=nothing)

Returns a `TPS64` with the specified monomial set to 1. Any of the three monomial indexing 
schemes (by order, sparse monomial, or monomial index -- see the Monomial Indexing section of 
the GTPSA manual for more details) may be used to specify the monomial to set to one. E.g. a 
call to this function is equivalent to doing `t = TPS64(d); t[monomialindex] = 1`.

As for `vars`, `d` gives dynamic `Descriptor` resolution, `Val(d)` static; without `d`, 
`GTPSA.desc_current` is used (dynamic). Without a monomial, the `TPS` is zero.

# Examples: Variable/Parameter Index:
```julia-repl
julia> d = Descriptor(3, 10; np=2, po=10, ko=10, to=10);

julia> mono(1)
TPS64{GTPSA.Dynamic}:
Descriptor(NV=3, MO=10, NP=2, PO=10, TO=10)
 COEFFICIENT             ORDER   EXPONENTS
 1.0000000000000000E+00    1     1 0  0

julia> mono(Val(d), param=2)
TPS64{Descriptor(NV=3, MO=10, NP=2, PO=10, TO=10)}:
 COEFFICIENT             ORDER   EXPONENTS
 1.0000000000000000E+00    1     0 0  0  5^1
```

# Examples: Monomial Index-by-Order
```julia-repl
julia> mono([1,2,3])
TPS64{GTPSA.Dynamic}:
Descriptor(NV=3, MO=10, NP=2, PO=10, TO=10)
 COEFFICIENT             ORDER   EXPONENTS
 1.0000000000000000E+00    6     1 2  3

julia> mono(d, [0,0,3,2,1])
TPS64{GTPSA.Dynamic}:
Descriptor(NV=3, MO=10, NP=2, PO=10, TO=10)
 COEFFICIENT             ORDER   EXPONENTS
 1.0000000000000000E+00    6     0 0  3  4^2  5^1

julia> mono(Val(d), [1,0,0,0,1])
TPS64{Descriptor(NV=3, MO=10, NP=2, PO=10, TO=10)}:
 COEFFICIENT             ORDER   EXPONENTS
 1.0000000000000000E+00    2     1 0  0  5^1
```

# Examples: Monomial Index-by-Sparse Monomial
```julia-repl
julia> mono([1=>1])
TPS64{GTPSA.Dynamic}:
Descriptor(NV=3, MO=10, NP=2, PO=10, TO=10)
 COEFFICIENT             ORDER   EXPONENTS
 1.0000000000000000E+00    1     1 0  0

julia> mono([2=>1])
TPS64{GTPSA.Dynamic}:
Descriptor(NV=3, MO=10, NP=2, PO=10, TO=10)
 COEFFICIENT             ORDER   EXPONENTS
 1.0000000000000000E+00    1     0 1  0

julia> mono(d, [1=>1], params=[2=>1])
TPS64{GTPSA.Dynamic}:
Descriptor(NV=3, MO=10, NP=2, PO=10, TO=10)
 COEFFICIENT             ORDER   EXPONENTS
 1.0000000000000000E+00    2     1 0  0  5^1
```
"""
mono(d::Descriptor, v::Union{TPSIndexType,Nothing}=nothing; param=nothing, params=nothing) =
  unit_mono(TPS64{Dynamic}(d), v, param, params)
mono(::Val{D}, v::Union{TPSIndexType,Nothing}=nothing; param=nothing, params=nothing) where {D} =
  unit_mono(TPS64{check_desc(D)}(), v, param, params)
mono(v::Union{TPSIndexType,Nothing}=nothing; param=nothing, params=nothing) =
  mono(GTPSA.desc_current, v; param=param, params=params)

function unit_mono(t::TPS64, v, param, params)
  t[v, param=param, params=params] = 1
  return t
end
