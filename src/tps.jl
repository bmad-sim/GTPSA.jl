struct Dynamic end

# Header of the C structs tpsa_t and ctpsa_t, which are followed by the coefficients (a flexible
# array member). The fields can be read from a TPS as properties, e.g. `t.mo`:
struct TPSHeader
  d::Ptr{Desc}             # Ptr to low-level descriptor struct
  lo::UInt8                # Lowest used order
  hi::UInt8                # Highest used order
  mo::UInt8                # Max order
  ao::UInt8                # Allocated order
  uid::Cint                # Special user field for external use (and padding)
  nam::NTuple{16,UInt8}    # TPS name, max string length = GTPSA.NAMSZ = 15 chars
end

@static if VERSION >= v"1.11"
  const TPSBuffer{T} = Memory{T}
else
  const TPSBuffer{T} = Vector{T}
end

#=
    `struct TPS64{D} <: TPSAInterface.AbstractRealTPS` (a `Real`)
    `struct ComplexTPS64{D} <: TPSAInterface.AbstractComplexTPS` (a `Number`)

Structs representing a truncated power series with `Float64` and `ComplexF64` coefficients
respectively. `D` is `GTPSA.Dynamic` for dynamic `Descriptor` resolution, or the `Descriptor`
for static resolution. The field `m` is the memory of the C struct (`TPSHeader`, then the 
coefficients up to the max order), allocated by Julia and initialized by the C library.
=#
for (TPST, T, S, init) in ((:TPS64, :Float64, :(TI.AbstractRealTPS), :mad_tpsa_init!), 
                           (:ComplexTPS64, :ComplexF64, :(TI.AbstractComplexTPS), :mad_ctpsa_init!))
@eval begin

struct $TPST{D} <: $S
  m::TPSBuffer{$T}
  
  # Zero TPS with Descriptor d and max order mo (for internal use). Not inlined: every operation
  # that makes a TPS calls it, and inlined (allocation, checks, C init) it makes the native code of
  # BeamTracking's TPS kernels 50% larger and slower to compile (not on 1.10: nothing to gain)
  function $TPST{D}(d::Ptr{Desc}, mo::UInt8) where {D}
    @static VERSION >= v"1.11" && @noinline
    d != C_NULL || error("No Descriptor defined!")
    mo = min(mo, unsafe_load(d).mo)
    nc = unsafe_load(unsafe_load(d).ord2idx, mo+2)
    t = new{D}(TPSBuffer{$T}(undef, div(sizeof(TPSHeader), sizeof($T)) + nc))
    $init(t, d, mo)
    return t
  end
end

@inline function Base.getproperty(t::$TPST, s::Symbol)
  s === :m && return getfield(t, :m)
  return GC.@preserve t getfield(unsafe_load(Ptr{TPSHeader}(pointer(getfield(t, :m)))), s)
end

end
end

"""
    TPS{D}

Either a `TPS64{D}` or a `ComplexTPS64{D}`.
"""
const TPS{D} = Union{TPS64{D},ComplexTPS64{D}}

# (Complex resolves an ambiguity with Base for Real)
for TPST in (:TPS64, :ComplexTPS64), N in (:Number, :Complex)
@eval begin
function $TPST{D}(a::$N, d::Union{Descriptor,Nothing}=nothing) where {D}
  t = $TPST{D}(d)
  t[0] = a
  return t
end
$TPST(a::$N, d::Union{Descriptor,Nothing}=nothing) = $TPST{Dynamic}(a, d)
end
end

for TPST in (:TPS64, :ComplexTPS64)
@eval begin

$TPST{D}(d::Union{Descriptor,Nothing}=nothing) where {D} =
  $TPST{D}(resolve_desc(D, d).desc, MAD_TPSA_DEFAULT)

# Copy, changing the Descriptor if different
function $TPST{D}(t1::TPS, d::Union{Descriptor,Nothing}=nothing) where {D}
  desc = D == Dynamic && isnothing(d) ? getdesc(t1) : resolve_desc(D, d)
  t = $TPST{D}(desc.desc, t1.mo)
  if desc == getdesc(t1)
    copy!(t, t1)
  else
    setTPS!(t, t1, change=true)
  end
  return t
end

$TPST(d::Union{Descriptor,Nothing}=nothing) = $TPST{Dynamic}(d)
$TPST(t1::TPS{D}) where {D} = $TPST{D}(t1)
$TPST(t1::TPS, d::Descriptor) = $TPST{Dynamic}(t1, d)

end
end

# Descriptor of a new TPS: D for static resolution, else d or GTPSA.desc_current
resolve_desc(::Type{Dynamic}, d::Descriptor) = d
resolve_desc(::Type{Dynamic}, ::Nothing) = GTPSA.desc_current
resolve_desc(D::Descriptor, ::Nothing) = D
resolve_desc(D::Descriptor, ::Descriptor) =
  error("A `Descriptor` cannot be passed to the constructor of a `TPS` with static resolution")

"""
    tpstype(::Type{T}, D) where {T<:Union{Float64,ComplexF64}}

Returns the `TPS` type with number type `T` and `Descriptor` resolution `D`: `TPS64{D}` or 
`ComplexTPS64{D}`.
"""
tpstype(::Type{Float64}, D) = TPS64{D}
tpstype(::Type{ComplexF64}, D) = ComplexTPS64{D}

"""
    TPS64(d::Descriptor=GTPSA.desc_current)
    TPS64(number, d::Descriptor=GTPSA.desc_current)
    TPS64(tps [, d::Descriptor])
    TPS64{D}([number|tps])

    ComplexTPS64(...)

Constructor to create a new `TPS` with `Float64` (`TPS64`) or `ComplexF64` (`ComplexTPS64`) 
coefficients, equal to `number` or a copy of `tps` if provided, else zero.

A constructed `TPS` must correspond to some previously defined `Descriptor`. As such, two "modes" of the `TPS` type may be 
constructed to determine how the `Descriptor` to use is resolved:

1. Dynamic `Descriptor` resolution -- The `Descriptor` is stored in each `TPS`:

| Ctor Call                     | Descriptor                                                      |
| :-------------------          | :--------------------------------------------                   |
| `TPS64()`                     | `GTPSA.desc_current`                                            |
| `TPS64(descriptor)`           | `descriptor`                                                    |
| `TPS64(number)`               | `GTPSA.desc_current`                                            |
| `TPS64(number, descriptor)`   | `descriptor`                                                    |
| `TPS64(tps)`                  | That of `tps` (and its resolution mode)                         |
| `TPS64(tps, descriptor)`      | `descriptor` (copies + changes `Descriptor`!)                   |

The created type will be `TPS64{GTPSA.Dynamic}`. Dynamic `Descriptor` resolution will always be
type stable, as the `Descriptor` for each `TPS` is not stored in the type definition. E.g., one
can have an array with elements of the concrete type `TPS64{GTPSA.Dynamic}` even though the
individual `TPS`s in the array may have differing `Descriptor`s. Another example is typing the
field of a struct as `TPS64{GTPSA.Dynamic}`, so that field can contain `TPS`s of different
`Descriptor`s in a type-stable fashion. For calls such as `zeros(TPS64, N)` or `TPS64(5.0)`,
only `GTPSA.desc_current` can be used.

2. Static `Descriptor` resolution -- The `Descriptor` is stored explicitly in the `TPS` type:

| Ctor Call                     | Descriptor                                                     |
| :-------------------          | :--------------------------------------------                  |
| `TPS64{descriptor}([number])` | `descriptor`                                                   |
| `TPS64{descriptor2}(tps)`     | `descriptor2` (copies + changes `Descriptor`!)                 |  

The created type will be `TPS64{descriptor}`. Care must be taken with static `Descriptor`
resolution to ensure type-stability, and in some cases it may not be possible. However, static
resolution has the benefit that the `Descriptor` is stored explicitly in the type. As such,
`GTPSA.desc_current` is never used with this mode. Calls such as `zeros(TPS64{descriptor}, N)`
can be made ensuring the `Descriptor` of the output is correct.

`TPS64` is a subtype of `Real`, and `ComplexTPS64` of `Number`.
"""
TPS64

@doc (@doc TPS64) ComplexTPS64


# A TPS is passed to C (tpsa_t *, as Ref{TPS64} in the low-level wrappers) as the pointer to its
# memory. An array of TPSs (tpsa_t *[], as Ptr{TPS64}) is passed as `tpsptrs(m)`, a Vector of 
# these pointers (a TPSPtr for a single TPS): the caller must GC.@preserve m.
# The TPSs must be stored in the array (rooted by it, and an output written there is kept): not 
# computed on access, as the conj copies of an adjoint of complex TPSs
function stored(m, i)
  t = m[i]
  # (a lazy string: formatting the type here would be a runtime dispatch in every caller)
  t === m[i] || error(lazy"An array of TPSs passed to the C library must store its TPSs (received a $(typeof(m)), whose elements are computed on access): collect it first")
  return t
end
struct TPSPtr{T}  # (not a RefValue: a method for it would invalidate code of Base)
  p::Base.RefValue{Ptr{T}}
end
for TPST in (:TPS64, :ComplexTPS64)
@eval begin
Base.cconvert(::Type{Ref{$TPST}}, t::$TPST) = t
Base.unsafe_convert(::Type{Ref{$TPST}}, t::$TPST) = Ptr{$TPST}(pointer(getfield(t, :m)))
tpsptrs(t::$TPST) = TPSPtr(Ref(Base.unsafe_convert(Ref{$TPST}, t)))
tpsptrs(m::AbstractArray{<:$TPST}) = Ptr{$TPST}[Base.unsafe_convert(Ref{$TPST}, stored(m, i)) 
                                                  for i in eachindex(m)]
Base.unsafe_convert(::Type{Ptr{$TPST}}, r::TPSPtr{$TPST}) =
  Ptr{$TPST}(Base.unsafe_convert(Ptr{Cvoid}, r.p))
end
end


"""
    numtype(t::Number)
    numtype(::Type{T}) where {T<:Number}

If a `TPS`, then returns the type of number which the `TPS` 
represents. Else, returns that number type.
"""
numtype

numtype(::Type{<:TPS64}) = Float64
numtype(::Type{<:ComplexTPS64}) = ComplexF64
numtype(::Type{T}) where {T<:Number} = T
numtype(::T) where {T<:Number} = numtype(T)

promote_rule(::Type{TPS64{D}}, ::Type{T}) where {T<:Real,D} = TPS64{D} 
promote_rule(::Type{TPS64{D}}, ::Type{ComplexTPS64{D}}) where {D} = ComplexTPS64{D}
promote_rule(::Type{ComplexTPS64{D}}, ::Type{TPS64{D}}) where {D} = ComplexTPS64{D}

const ERR_PROMOTE_MODES = "Cannot promote `TPS`s different descriptor resolution modes (maybe you " *
  "tried an out of place operation with one `TPS` dynamic and the other static descriptor resolution?)"
promote_rule(::Type{TPS64{D1}}, ::Type{TPS64{D2}}) where {D1,D2} = error(ERR_PROMOTE_MODES)
promote_rule(::Type{ComplexTPS64{D1}}, ::Type{TPS64{D2}}) where {D1,D2} = error(ERR_PROMOTE_MODES)
promote_rule(::Type{TPS64{D1}}, ::Type{ComplexTPS64{D2}}) where {D1,D2} = error(ERR_PROMOTE_MODES)
promote_rule(::Type{ComplexTPS64{D1}}, ::Type{ComplexTPS64{D2}}) where {D1,D2} = error(ERR_PROMOTE_MODES)

promote_rule(::Type{ComplexTPS64{D}}, ::Type{T}) where {D,T<:Number} = ComplexTPS64{D}
# A non-Real number type gives a complex TPS, except a Union of number types (e.g. the eltype
# of a Vector holding both Float64s and TPSs), which promotes component-wise: otherwise
# promote_type(Union{Float64,TPS64}, TPS64) would be ComplexTPS64. The recursion over the
# two members of the Union (T.a, T.b) is constant-folded, so the result is inferred
promote_rule(::Type{TPS64{D}}, ::Type{T}) where {D,T<:Number} =
  T isa Union ? promote_type(promote_type(TPS64{D}, T.a), T.b) : ComplexTPS64{D}
promote_rule(::Type{T}, ::Type{TPS64{D}}) where {T<:AbstractIrrational,D} = TPS64{D}
promote_rule(::Type{T}, ::Type{ComplexTPS64{D}}) where {T<:AbstractIrrational,D} = ComplexTPS64{D}
promote_rule(::Type{T}, ::Type{TPS64{D}}) where {T<:Rational,D} = TPS64{D}
promote_rule(::Type{T}, ::Type{ComplexTPS64{D}}) where {T<:Rational,D} = ComplexTPS64{D}
# (Base's promote_rule(BigFloat, <:Real) = BigFloat and the one of TPS64 with a Real recurse)
promote_rule(::Type{BigFloat}, ::Type{TPS64{D}}) where {D} = TPS64{D}

for TPST in (:TPS64, :ComplexTPS64)
@eval begin
# (promote_type: with G = $TPST{Dynamic}, promote_rule would be the error rule of two modes)
promote_rule(::Type{$TPST}, ::Type{G}) where {G} = promote_type($TPST{Dynamic}, G)
promote_rule(::Type{G}, ::Type{$TPST}) where {G<:Rational} = promote_rule(G, $TPST{Dynamic})
promote_rule(::Type{G}, ::Type{$TPST}) where {G<:AbstractIrrational} = promote_rule(G, $TPST{Dynamic})
end
end

real(::Type{<:TPS{D}}) where {D} = TPS64{D}
complex(::Type{<:TPS{D}}) where {D} = ComplexTPS64{D}
eps(::Type{T}) where {T<:TPS} = eps(numtype(T))
floatmin(::Type{T}) where {T<:TPS} = floatmin(numtype(T))
floatmax(::Type{T}) where {T<:TPS} = floatmax(numtype(T))

Base.broadcastable(o::TPS) = Ref(o)








