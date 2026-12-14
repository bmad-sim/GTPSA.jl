struct Dynamic end

#=
    `mutable struct TPS64{D} <: Real`
    `mutable struct ComplexTPS64{D} <: Number`

Structs representing a truncated power series with `Float64` and `ComplexF64` coefficients
respectively. `D` is `GTPSA.Dynamic` for dynamic `Descriptor` resolution, or the `Descriptor`
for static resolution. The definition here is 1-to-1 with the GTPSA C library definition.

### Fields
- `d::Ptr{Desc}`             -- Ptr to low-level descriptor struct
- `lo::UInt8`                -- Lowest used order
- `hi::UInt8`                -- Highest used order
- `mo::UInt8`                -- Max order
- `ao::UInt8`                -- Allocated order
- `uid::Cint`                -- Special user field for external use (and padding)
- `nam::NTuple{16,UInt8}`    -- TPS name, max string length = GTPSA.NAMSZ = 15 chars
- `coef::Ptr{T}`             -- An array containing all of the monomial coefficients up to the TPS max order
=#
for (TPST, T, S) in ((:TPS64, :Float64, :Real), (:ComplexTPS64, :ComplexF64, :Number))
@eval begin

mutable struct $TPST{D} <: $S
  d::Ptr{Desc}                                            
  lo::UInt8                
  hi::UInt8     
  mo::UInt8  
  ao::UInt8
  uid::Cint            
  nam::NTuple{16,UInt8}  # NAMSZ = 16
  coef::Ptr{$T} # CRITICAL: Flexible array members in C must NOT BE USED! 
                # In the C code: change [] to * and fix malloc
  
  # Zero TPS with Descriptor d and max order mo (for internal use)
  function $TPST{D}(d::Ptr{Desc}, mo::UInt8) where {D}
    d != C_NULL || error("No Descriptor defined!")
    mo = min(mo, unsafe_load(d).mo)
    sz = unsafe_load(unsafe_load(d).ord2idx, mo+2)*sizeof($T)
    coef = Base.unsafe_convert(Ptr{$T}, @ccall jl_malloc(sz::Csize_t)::Ptr{Cvoid})
    nam = (0x0, 0x0, 0x0, 0x0, 0x0, 0x0, 0x0, 0x0, 0x0, 0x0, 0x0, 0x0, 0x0, 0x0, 0x0, 0x0)
    unsafe_store!(coef, $T(0))
    t = new{D}(d, 0x1, 0x0, mo, mo, Cint(0), nam, coef)
    f(t) = @ccall jl_free(t.coef::Ptr{Cvoid})::Cvoid
    finalizer(f, t)
    return t
  end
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


# We do NOT want to specialize the low-level routines for every Descriptor.
# And, it would be nice to just keep every ::RealTPS instead of ::RealTPS{D} ... where {D}
# However, cconvert/unsafe_convert need concrete types or to convert to or 
# else there will be allocations
# So here we will override the conversion:
for TPST in (:TPS64, :ComplexTPS64)
@eval begin
Base.cconvert(::Type{Ref{$TPST}}, t::$TPST{D}) where {D} = Base.cconvert(Ref{$TPST{D}}, t)
Base.unsafe_convert(::Type{Ptr{$TPST}}, r::Base.RefValue{$TPST{D}}) where {D} = Base.unsafe_convert(Ptr{$TPST{D}}, r)
# Supports static array types:
Base.unsafe_convert(::Type{Ptr{$TPST}}, mr::Base.RefValue) = Base.unsafe_convert(Ptr{$TPST}, Base.unsafe_convert(Ptr{Cvoid}, mr))
@static if VERSION >= v"1.11.0"
Base.unsafe_convert(::Type{Ptr{$TPST}}, mr::Base.MemoryRef{$TPST{D}}) where {D} = Base.unsafe_convert(Ptr{$TPST}, Base.unsafe_convert(Ptr{$TPST{D}}, mr))
end
# To call functions accepting tpsa*, Julia requires using Ref{TPS64} (single TPSA pointer).
# For arrays of mutable types, Julia's (inconsistent) syntax is Ptr{TPS64},
# while it probably should be Ptr{Ref{TPS64}} because of the mutability of TPS.
# This is a problem when trying to do basically Ref{Ref{TPS64}} (pointer to pointer 
# of single TPS). So the workaround is to define the following:
Base.unsafe_convert(::Type{Ptr{$TPST}}, r::Base.RefValue{Ptr{$TPST{D}}}) where {D} = Base.unsafe_convert(Ptr{$TPST}, Base.unsafe_convert(Ptr{$TPST{D}}, Base.unsafe_convert(Ptr{Cvoid}, r)))
Base.cconvert(::Type{Ptr{$TPST}}, t::$TPST{D}) where {D} = Ref(Base.unsafe_convert(Ptr{$TPST{D}}, pointer_from_objref(t)))
# NOTE: We need to have a GC.@preserve before the cconvert to keep t valid !!!!!
# This is only necessary for my mutable type. The other array inputs including isbits 
# types are ok and basically have the above defined for them.
# See https://github.com/JuliaLang/julia/issues/56873#event-15727452235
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

for TPST in (:TPS64, :ComplexTPS64)
@eval begin
promote_rule(::Type{$TPST}, ::Type{G}) where {G} = promote_rule($TPST{Dynamic}, G)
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








