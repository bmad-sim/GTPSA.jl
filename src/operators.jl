# Here, all out of place operators are defined ONLY for TPS
# --- zero ---
zero(t::TPS) = typeof(t)(t.d, t.mo)

function zero(t::AbstractArray{<:TPS})
  return map(ti->zero(ti), t)
end

# --- copy ---
copy(t1::TPS) = (t = zero(t1); copy!(t, t1); return t)

deepcopy_internal(t::TPS, stackdict::IdDict) = get!(()->copy(t), stackdict, t)::typeof(t)

# --- one ---
function one(t::AbstractArray{<:TPS})
  return map(ti->one(ti), t)
end

function one(t1::TPS)
  t = zero(t1)
  seti!(t, 0, 0, 1)
  return t
end

# --- array override ---
# If one specifies Array{TPS64,N}, make it default to Array{TPS64{GTPSA.Dynamic},N}
for TPST in (:TPS64, :ComplexTPS64)
@eval begin
Base.Array{$TPST,N}(::UndefInitializer, d::Vararg{Int,N}) where {N} =
  Array{$TPST{Dynamic},N}(undef, d...)
Base.convert(::Type{U}, a::AbstractArray) where {U<:Array{$TPST}} = U(a)
end
end

# --- zeros and ones (taken from Base.array.jl) --- 
# We overload this because we want each element of the array to be a separate allocated TPS
for (fname, felt) in ((:zeros, :zero), (:ones, :one))
  @eval begin
      $fname(::Type{T}, dims::Base.DimOrInd...) where {T<:TPS} = $fname(T, dims)
      $fname(::Type{T}, dims::NTuple{N, Union{Integer, Base.OneTo}}) where {T<:TPS,N} = $fname(T, map(to_dim, dims))
      function $fname(::Type{T}, dims::NTuple{N, Integer}) where {T<:TPS,N}
          #=if !isconcretetype(T)
            T1 = T{Dynamic}
          else
            T1 = T
          end=#
          a = Array{T,N}(undef, dims)
          for idx in eachindex(a)
            a[idx] = $felt(T)
          end
          return a
      end
      function $fname(::Type{T}, dims::Tuple{}) where {T<:TPS}
          #=if !isconcretetype(T)
            T1 = T{Dynamic}
          else
            T1 = T
          end=#
          a = Array{T}(undef)
          for idx in eachindex(a)
            a[idx] = $felt(T)
          end
          return a
      end
  end
end
# -- float --
float(t::Type{T}) where {T<:TPS} = T
float(t::TPS) = t

# --- rand ---
"""
    rand(::Type{T}) where {T<:TPS}

Generate a `TPS` with all random coefficients.
"""
function rand(::Type{T}) where {T<:TPS}
  t = zero(T)
  len = numcoefs(t)
  for i in 0:len-1
    t[i] = rand(numtype(t))
  end
  return t
end

# --- Compare ---
# As ForwardDiff's Dual numbers: == and isequal compare all coefficients, and <, <= and isless 
# compare the coefficients in order of the monomial index (scalar part first), the first pair 
# that differs deciding. A Number compares as a TPS with only a scalar part, as with a Dual 
# number isequal then checks the other coefficients with iszero.

# Index of the first coefficient where x and y differ (by eq0 for the scalar part, eq for the 
# others), or -1 if none
function firstdiff(eq0, eq, x, y)
  x isa TPSType && y isa TPSType && getdesc(x) != getdesc(y) &&
    error("Cannot compare TPSs with different Descriptors")
  t = x isa TPSType ? x : y
  eq0(coef(x, 0), coef(y, 0)) || return 0
  for i in 1:len(t)-1
    eq(coef(x, i), coef(y, i)) || return i
  end
  return -1
end
coef(x, i) = x isa TPSType ? geti(x, i) : (i == 0 ? x : zero(x))

isequal_number(a, b) = iszero(a) && iszero(b)

cmp_tps(::typeof(==), x, y) = firstdiff(==, ==, x, y) < 0
cmp_tps(::typeof(isequal), x, y) = 
  firstdiff(isequal, x isa TPSType && y isa TPSType ? isequal : isequal_number, x, y) < 0
cmp_tps(::typeof(<), x, y) = (i = firstdiff(==, ==, x, y); i >= 0 && coef(x, i) < coef(y, i))
cmp_tps(::typeof(<=), x, y) = (i = firstdiff(==, ==, x, y); i < 0 || coef(x, i) < coef(y, i))
cmp_tps(::typeof(isless), x, y) = 
  (i = firstdiff(isequal, isequal, x, y); i >= 0 && isless(coef(x, i), coef(y, i)))

# TPS64 is a Real: the other Real types resolve ambiguities with Base
for (T1, T2) in ((:TPS64, :TPS64), (:TPS64, :Real), (:Real, :TPS64), (:TPS64, :AbstractFloat), 
                 (:AbstractFloat, :TPS64), (:TPS64, :AbstractIrrational), 
                 (:AbstractIrrational, :TPS64)), op in (:<, :<=, :isless)
  @eval $op(x::$T1, y::$T2) = cmp_tps($op, x, y)
end

for (T1, T2) in ((:TPS, :TPS), (:TPS, :Number), (:Number, :TPS), (:TPS64, :TPS64), (:TPS64, :Real),
                 (:Real, :TPS64), (:TPS64, :AbstractFloat), (:AbstractFloat, :TPS64), 
                 (:TPS64, :AbstractIrrational), (:AbstractIrrational, :TPS64), (:TPS64, :Complex),
                 (:Complex, :TPS64)), op in (:(==), :isequal)
  @eval $op(x::$T1, y::$T2) = cmp_tps($op, x, y)
end

Base.hash(t::TPS, h::UInt) = hash(geti(t, 0), h)

isinf(t1::TPS) = isinf(geti(t1, 0))
isnan(t1::TPS) = isnan(geti(t1, 0))
isfinite(t1::TPS) = isfinite(geti(t1, 0))
isinteger(t1::TPS) = isinteger(geti(t1, 0))
eps(t1::TPS) = eps(numtype(t1))
# As ForwardDiff:
Base.rtoldefault(::Union{T,Type{T}}) where {T<:TPS} = Base.rtoldefault(real(numtype(T)))
floatmin(t1::TPS) = floatmin(numtype(t1))
floatmax(t1::TPS) = floatmax(numtype(t1))
signbit(t1::TPS) = signbit(geti(t1, 0))

# --- Basic unary ---
# TPS:
function +(t1::TPS)
  #t = zero(t1)
  #copy!(t,t1)
  return t1
end

function -(t1::TPS)
  t = zero(t1)
  mul!(t, -1, t1)
  return t
end

norm(t1::TPS) = abs(t1)

# --- Arithmetic +,-,*,/,^ ---
for (op, op!) in ((:+,:add!),(:-,:sub!),(:*,:mul!),(:/,:div!))
# (TPS64 with Complex resolves ambiguities with the Base methods for Real and Complex)
for (t1, t2) in ((:(TPS{D}),:(TPS{D})), (:(TPS{D}),:Number), (:Number,:(TPS{D})),
                 (:(TPS64{D}),:Complex), (:Complex,:(TPS64{D})), 
                 (:(TPS64{D}),:(Complex{Bool})), (:(Complex{Bool}),:(TPS64{D})))
@eval begin

function $op(t1::$t1, t2::$t2) where {D}
  use = t1 isa TPS ? t1 : t2
  t = (promote_type(typeof(t1),typeof(t2)))(use.d, MAD_TPSA_DEFAULT)
  $op!(t, t1, t2)
  return t
end

end
end
# TPSs with different Descriptor resolution modes (error from promote)
@eval $op(t1::TPS, t2::TPS) = $op(promote(t1, t2)...)
end

for (t1,t2) in ((:(TPS{D}),:(TPS{D})), (:(TPS{D}),:Number), (:Number,:(TPS{D})), 
                (:Integer,:(TPS{D})), (:(TPS{D}),:Integer), (:(TPS{D}),:Rational),
                (:(Irrational{:ℯ}),:(TPS{D})), (:(TPS64{D}),:Complex), (:Complex,:(TPS64{D})))
@eval begin
function ^(t1::$t1, t2::$t2) where {D}
  use = t1 isa TPS ? t1 : t2
  t = (promote_type(typeof(t1),typeof(t2)))(use.d, MAD_TPSA_DEFAULT)
  pow!(t, t1, t2)
  return t
end

end
end
^(t1::TPS, t2::TPS) = ^(promote(t1, t2)...)

# --- Rest of unary functions ---
for t = (:unit, :sqrt, :exp, :log, :sin, :cos, :tan, :cot, :sinh, :cosh, :tanh, :inv,
  :coth, :asin, :acos, :atan, :acot, :asinh, :acosh, :atanh, :acoth, :erf, :erfc, :erfcx, 
  :erfi, :wf, :sinc, :sincu, :sinhc, :sinhcu, :asinc, :asincu, :asinhc, :asinhcu, :csc, 
  :csch, :acsc, :acsch, :sec, :sech, :asec, :asech, :conj, :rect, :log10)
@eval begin
($t)(t1::TPS) = (t = zero(t1); $(Symbol(t,:!))(t, t1); return t)
end
end

# --- atan2 ---
atan(t1::TPS64{D}, t2::TPS64{D}) where {D} = (t = zero(t1); atan!(t, t1, t2); return t)
atan(t1::TPS64, a::Real) = (t = zero(t1); t[0] = a; atan!(t, t1, t);  return t)
atan(a::Real, t1::TPS64) = (t = zero(t1); t[0] = a; atan!(t, t, t1);  return t)
atan(t1::TPS64, t2::TPS64) = atan(promote(t1, t2)...)

# --- Unary functions that return TPS64 ---
for t = (:real,  :imag, :angle, :abs)
@eval begin
($t)(t1::TPS{D}) where {D} =
  (t = TPS64{D}(t1.d, MAD_TPSA_DEFAULT); $(Symbol(t,:!))(t, t1); return t)
end
end

# --- Unary functions that return ComplexTPS64 --- 
polar(t1::TPS{D}) where {D} = (t = ComplexTPS64{D}(t1.d, MAD_TPSA_DEFAULT); polar!(t,t1); return t)

complex(t1::TPS) = complex(typeof(t1))(t1)
complex(tre::TPS64{D}, tim::TPS64{D}) where {D} =
  (t = ComplexTPS64{D}(tre.d, MAD_TPSA_DEFAULT); complex!(t, tre=tre, tim=tim); return t)
complex(tre::TPS64{D}, tim::Real) where {D} =
  (t = ComplexTPS64{D}(tre.d, MAD_TPSA_DEFAULT); complex!(t, tre=tre, tim=tim); return t)
complex(tre::Real, tim::TPS64{D}) where {D} =
  (t = ComplexTPS64{D}(tim.d, MAD_TPSA_DEFAULT); complex!(t, tre=tre, tim=tim); return t)
complex(tre::TPS64, tim::TPS64) = complex(promote(tre, tim)...)

# --- hypot ---
hypot(a::TPS{D}, b::Number...) where {D} =
  (t = TPS64{D}(a.d, MAD_TPSA_DEFAULT); hypot!(t, a, b...); return t)
hypot(a::TPS{D}...) where {D} = (t = TPS64{D}(a[1].d, MAD_TPSA_DEFAULT); hypot!(t, a...); return t)

# --- sin(h)cos(h)(q) ---
sincos(t1::TPS) = (s = zero(t1); c = zero(t1); sincos!(s, c, t1); return (s, c))

"""
    sinhcosh(x)

Simultaneously compute the hyperbolic sine and hyperbolic osine of x, where x is in radians,
returning a tuple `(hyperbolic sine, hyperbolic cosine)`.
"""
sinhcosh(t1::TPS) = (s = zero(t1); c = zero(t1); sinhcosh!(s, c, t1); return (s, c))

"""
    sincosq(x)

Returns a tuple `(sinc(sqrt(x)), cos(sqrt(x))`
"""
sincosq(t1::TPS) = (s = zero(t1); c = zero(t1); sincosq!(s, c, t1); return (s, c))

"""
    sinhcoshq(x)

Returns a tuple `(sinhc(sqrt(x)), cosh(sqrt(x))`
"""
sinhcoshq(t1::TPS) = (s = zero(t1); c = zero(t1); sinhcoshq!(s, c, t1); return (s, c))

"""
    sincosmq(x)

Returns a tuple `sin(sqrt(x))-1)/x, (cos(sqrt(x))-1)/x`
"""
sincosmq(t1::TPS) = (s = zero(t1); c = zero(t1); sincosmq!(s, c, t1); return (s, c))

"""
    sinhcoshmq(x)

Returns a tuple `sinh(sqrt(x))-1)/x, (cosh(sqrt(x))-1)/x`
"""
sinhcoshmq(t1::TPS) = (s = zero(t1); c = zero(t1); sinhcoshmq!(s, c, t1); return (s, c))

# --- divc ---

"""
    divc(a::TPS, b::TPS; tol::Float64=0.)

Computes `c = a / b` by cancellation (supports singularities), however may fail.
"""
divc(a::TPS64, b::TPS64; tol::Float64=eps()) = (c = zero(a); divc!(c, a, b; tol=tol); return c)
divc(a::ComplexTPS64, br::TPS64; tol::Float64=eps()) = (c = zero(a); b = complex(br); divc!(c, a, b; tol=tol); return c)
divc(ar::TPS64, b::ComplexTPS64; tol::Float64=eps()) = (c = zero(b); a = complex(ar); divc!(c, a, b; tol=tol); return c)
divc(a::ComplexTPS64, b::ComplexTPS64; tol::Float64=eps()) = (c = zero(a); divc!(c, a, b; tol=tol); return c)
