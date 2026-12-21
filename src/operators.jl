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
# (A vector: one of a matrix is the identity matrix)
function one(t::AbstractVector{<:TPS})
  return map(ti->one(ti), t)
end

function one(t1::TPS)
  t = zero(t1)
  seti!(t, 0, 0, 1)
  return t
end

# --- zeros and ones (taken from Base.array.jl) --- 
# We overload this because we want each element of the array to be a separate allocated TPS
for (fname, felt) in ((:zeros, :zero), (:ones, :one))
  @eval begin
      $fname(::Type{T}, dims::Base.DimOrInd...) where {T<:TPS} = $fname(T, dims)
      $fname(::Type{T}, dims::NTuple{N, Union{Integer, Base.OneTo}}) where {T<:TPS,N} = $fname(T, map(to_dim, dims))
      function $fname(::Type{T}, dims::NTuple{N, Integer}) where {T<:TPS,N}
          T1 = isconcretetype(T) ? T : T{Dynamic} # zeros(TPS64, n) has TPS64{GTPSA.Dynamic}s
          a = Array{T1,N}(undef, dims)
          for idx in eachindex(a)
            a[idx] = $felt(T1)
          end
          return a
      end
      function $fname(::Type{T}, dims::Tuple{}) where {T<:TPS}
          T1 = isconcretetype(T) ? T : T{Dynamic}
          a = Array{T1}(undef)
          for idx in eachindex(a)
            a[idx] = $felt(T1)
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

# (TPSs of different Descriptors are not equal, so that they can be keys of a Dict or a Set; 
# ordering them is an error)
samedesc(x, y) = !(x isa TPSType && y isa TPSType) || getdesc(x) == getdesc(y)
cmp_tps(::typeof(==), x, y) = samedesc(x, y) && firstdiff(==, ==, x, y) < 0
cmp_tps(::typeof(isequal), x, y) = samedesc(x, y) &&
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

# Base's functions of Real numbers promote a number by its type, with GTPSA.desc_current for 
# dynamic resolution: here the number takes the Descriptor of the TPS t (the first TPS argument)
# (Base's number types: those of ForwardDiff and ReverseDiff have their own methods)
const BaseReal = Union{AbstractFloat,Integer,Rational,AbstractIrrational}
like(t, x::TPSType) = x
like(t, x) = (r = zero(t); r[0] = x; return r)

max(x::TPS64, y::TPS64) = ifelse(isless(y, x), x, y)
min(x::TPS64, y::TPS64) = ifelse(isless(y, x), y, x)
minmax(x::TPS64, y::TPS64) = ifelse(isless(y, x), (y, x), (x, y))
for f in (:max, :min, :minmax)
  @eval $f(x::TPS64, y::BaseReal) = $f(x, like(x, y))
  @eval $f(x::BaseReal, y::TPS64) = $f(like(y, x), y)
end
# (Base's isapprox, with promote(x, y) replaced: the number itself is used in x - y)
isapprox(x::TPS, y::Union{BaseReal,Complex{<:BaseReal}}; kwargs...) = isapprox_tps(x, y, x, like(x, y); kwargs...)
isapprox(x::Union{BaseReal,Complex{<:BaseReal}}, y::TPS; kwargs...) = isapprox_tps(x, y, like(y, x), y; kwargs...)
isapprox(x::TPS, y::TPS; kwargs...) = invoke(isapprox, Tuple{Number,Number}, x, y; kwargs...)
function isapprox_tps(x, y, x′, y′; atol::Real=0, rtol::Real=Base.rtoldefault(x,y,atol),
                      nans::Bool=false, norm::Function=abs)
  return x == y || (isfinite(x) && isfinite(y) && norm(x-y) <= max(atol, rtol*max(norm(x′), norm(y′)))) ||
         (nans && isnan(x) && isnan(y))
end
sign(t::TPS64) = t > 0 ? one(t) : (t < 0 ? -one(t) : zero(t))
deg2rad(t::TPS) = t*(pi/180)
rad2deg(t::TPS) = t*(180/pi)

# Three arguments, at least one a TPS64: all combinations
for (X, Y, Z) in ((:TPS64, :BaseReal, :BaseReal), (:BaseReal, :TPS64, :BaseReal), 
                  (:BaseReal, :BaseReal, :TPS64), (:TPS64, :TPS64, :BaseReal), 
                  (:TPS64, :BaseReal, :TPS64), (:BaseReal, :TPS64, :TPS64), (:TPS64, :TPS64, :TPS64))
@eval begin
muladd(x::$X, y::$Y, z::$Z) = x*y + z
function clamp(x::$X, lo::$Y, hi::$Z)
  t = x isa TPS64 ? x : (lo isa TPS64 ? lo : hi)
  return ifelse(x > hi, like(t, hi), ifelse(x < lo, like(t, lo), like(t, x)))
end
end
end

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

# --- Functions of Base without a C function ---
# (else Base's methods for Real numbers call them with float(t), which is t: a MethodError). 
# Written with the scalar part s and the rest u = t - s (whose scalar part is exactly 0), so that 
# the scalar part is Base's function of s
exp2(t1::TPS) = (s = geti(t1, 0); exp2(s)*exp((t1 - s)*log(2)))
exp10(t1::TPS) = (s = geti(t1, 0); exp10(s)*exp((t1 - s)*log(10)))
expm1(t1::TPS) = (s = geti(t1, 0); expm1(s) + exp(s)*(exp(t1 - s) - 1))
log2(t1::TPS) = (s = geti(t1, 0); log2(s) + log(1 + (t1 - s)/s)/log(2))
log1p(t1::TPS) = (s = geti(t1, 0); log1p(s) + log(1 + (t1 - s)/(1 + s)))
function cbrt(t1::TPS64)
  s = geti(t1, 0)
  s == 0 && throw(GTPSAError("invalid domain cbrt of a TPS with zero scalar part"))
  return cbrt(s)*(1 + (t1 - s)/s)^(1/3)
end
sinpi(t1::TPS) = (s = geti(t1, 0); u = pi*(t1 - s); sinpi(s)*cos(u) + cospi(s)*sin(u))
cospi(t1::TPS) = (s = geti(t1, 0); u = pi*(t1 - s); cospi(s)*cos(u) - sinpi(s)*sin(u))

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
