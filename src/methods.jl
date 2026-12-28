# --- norm --- 

"""
    normTPS(t1::TPS)

Calculates the 1-norm of the `TPS`, which is the sum of 
the `abs` of all coefficients.
"""
normTPS(t1::RealTPS) = mad_tpsa_nrm(t1)
normTPS(t1::ComplexTPS) = mad_ctpsa_nrm(t1)

# --- setTPS! ---

"""
    setTPS!(t::TPS, t1::Number; change::Bool=false) -> t

General function for setting a TPS `t` equal to `t1`. If `change` is `true`, then `t` and `t1` can 
have different `Descriptor`s: the i-th variable/parameter of `t1` becomes the i-th of `t`, and 
monomials that the `Descriptor` of `t` does not have are removed. The variables and parameters are 
numbered together (the parameters after the variables), so with more variables in `t` a parameter 
of `t1` becomes a variable of `t`.
"""
function setTPS!(t::TPS, t1::Number; change::Bool=false) 
  if !(t1 isa TPS) # just a regular number
    clear!(t)
    t[0] = t1
  elseif change && getdesc(t) != getdesc(t1)
    convert_desc!(t, t1)
  else
    copy!(t, t1)
  end
  return t
end

# Copy to a TPS with another Descriptor
function convert_desc!(t::TPS, t1::TPS)
  clear!(t)
  desc = getdesc(t).desc
  nn1 = numnn(t1)
  n = min(numnn(t), nn1)
  mono = Vector{UInt8}(undef, nn1)
  v = Ref{numtype(t1)}()
  # Terms of t1 with higher orders than those of t are not needed (the terms are sorted by order)
  endidx = unsafe_load(unsafe_load(t1.d).ord2idx, min(t.mo, t1.mo)+2)
  idx1 = cycle!(t1, -1, nn1, mono, v)
  while 0 <= idx1 < endidx
    if all(j->mono[j] == 0, n+1:nn1)
      idx = mad_desc_idxm(desc, n, mono)  # -1 if the Descriptor does not have the monomial
      idx >= 0 && seti!(t, idx, 0, v[])
    end
    idx1 = cycle!(t1, idx1, nn1, mono, v)
  end
  return t
end

# --- Evaluate ---
"""
    evaluate!(y, m, x) -> y
  
Evaluates the `TPS` function `m` at the point `x` and mutates `y` to contain the result.
  
# Arguments
- `y::Union{Ref{T},AbstractArray{T}}`          -- Container to store result of evaluating `m` at `x`
- `m::Union{TPS,AbstractArray{<:TPS}}` -- `TPS` or `TPS` map to evaluate
- `x::Union{Ref{T},AbstractArray{T}}`          -- Value(s) of the variables to evaluate `m` at
"""
function evaluate!(
  y::Union{Ref{T},AbstractArray{T}}, 
  m::Union{TPS,AbstractArray{<:TPS}}, 
  x::Union{Ref{T},AbstractArray{T}}
) where {T<:Union{Float64,ComplexF64}}
  ny = length(y)
  n = length(m)
  nx = length(x)

  ny == n || error("Incorrect output length, received length $ny but need $n")
  numnn(first(m)) == nx || error("Not enough input arguments")
  # (an output that is not contiguous memory is written through a copy, an immutable one errors)
  xc, yc = cmem(x), cmem(y)
  # (the C library evaluates at most nv TPSs at once)
  foreach_chunk(n, numvars(first(m))) do r
    mr, yr = m isa TPS ? (m, yc) : (view(m, r), view(yc, r))
    T == Float64 ? mad_tpsa_eval!(Cint(length(r)), mr, Cint(nx), xc, yr) : 
                   mad_ctpsa_eval!(Cint(length(r)), mr, Cint(nx), xc, yr)
  end
  yc === y || copyto!(y, yc)
  return y
end

# x for a pointer to contiguous memory: x itself if it is, else a copy (e.g. a view with a stride)
cmem(x) = x isa Ref || x isa DenseArray || (x isa StridedVector && stride(x, 1) == 1) ? x : 
          collect(x)

# Calls f(r) for the ranges r of 1:n of length nc at most
function foreach_chunk(f::F, n, nc) where {F}
  for i in 1:nc:n
    f(i:min(i+nc-1, n))
  end
end


"""
    evaluate(m, x)

Evaluates the `TPS` function `m` at the result `x`.

# Arguments
- `m::Union{TPS,AbstractArray{<:TPS}}`    -- `TPS` or `TPS` map to evaluate
- `x::Union{Number,AbstractArray{<:Number}}` -- Value(s) of the variable(s) to evaluate `m` at

`Evaluate` can also be called by "calling" `m`, e.g. `m(x)`, `m([x[1], x[2], ...])`, or 
`m(x[1], x[2], ...)` is also allowed.
"""
function evaluate(m::Union{TPS,AbstractArray{<:TPS}}, x::Union{Number,AbstractArray{<:Number}})
  T = promote_type(eltype(m), eltype(x))
  T == eltype(m) ? mprom = m : mprom = T.(m)
  GTPSA.numtype(T) == eltype(x) ? xprom = x : xprom = (GTPSA.numtype(T)).(x)
  if xprom isa Number
    xprom = Ref{GTPSA.numtype(T)}(xprom)
  end
  m isa TPS ? y = Ref{GTPSA.numtype(T)}() : y = similar(mprom, GTPSA.numtype(T))
  evaluate!(y, mprom, xprom)
  return m isa TPS ? y[] : y
end

(f::TPS)(x::AbstractArray{<:Number}) = evaluate(f, x)
(f::TPS)(x::Number) = evaluate(f, x)
(f::TPS)(x::Number, xs::Number...) = evaluate(f, vcat(x, collect(xs)))

(f::AbstractArray{<:TPS})(x::AbstractArray{<:Number}) = evaluate(f, x)
(f::AbstractArray{<:TPS})(x::Number) = evaluate(f, x)
(f::AbstractArray{<:TPS})(x::Number, xs::Number...) = evaluate(f, vcat(x, collect(xs)))



# --- F . grad ---
"""
    fgrad!(g::TPS, F::AbstractArray{<:TPS}, h::TPS) -> g

Calculates `F⋅∇h` and sets `g` equal to the result.
"""
function fgrad!(g::TPS, F::AbstractArray{<:TPS}, h::TPS) 
  nn = numnn(h)
  length(F) <= nn || error("Incorrect length of F; received $(length(F)), should be <= $nn")
  numtype(h) == Float64 ? mad_tpsa_fgrad!(Cint(length(F)), F, h, g) : mad_ctpsa_fgrad!(Cint(length(F)), F, h, g)
  return g
end
  
"""
    fgrad(F::AbstractArray{<:TPS}, h::TPS)

Calculates `F⋅∇h`.
"""
function fgrad(F::AbstractArray{<:TPS}, h::TPS)
  T1 = promote_type(typeof(h), eltype(F))
  T1 == typeof(h) ? hprom = h : hprom = T1(h)
  T1 == eltype(F) ? Fprom = F : Fprom = T1.(F)
  g = zero(hprom)
  fgrad!(g, Fprom, hprom)
  return g
end


# --- Integral ---
"""
    integ!(t::TPS, t1::TPS, var=1) -> t
    ∫!(t::TPS, t1::TPS, var=1) -> t

Integrates `t1` wrt the variable `var` and sets `t` equal to the result. 
"""
integ!(t::TPS64, t1::TPS64, var=1) = (mad_tpsa_integ!(t1, t, Cint(var)); return t)
integ!(t::ComplexTPS64, t1::ComplexTPS64, var=1) = (mad_ctpsa_integ!(t1, t, Cint(var)); return t)
const ∫! = integ!

"""
    integ(t1::TPS, var::Integer=1)
    ∫(t1::TPS, var::Integer=1)

Integrates `t1` wrt the variable `var`. 
"""
integ(t1::TPS, var=1) = (t = zero(t1); integ!(t, t1, var); return t)
const ∫ = integ

# --- Derivative ---
# Low-level equivalent calls for TPS and ComplexTPS64:
mad_deriv!( t1::TPS64,    t::TPS64,    var) = mad_tpsa_deriv!(t1, t, Cint(var))
mad_deriv!( t1::ComplexTPS64, t::ComplexTPS64, var) = mad_ctpsa_deriv!(t1, t, Cint(var))
mad_derivm!(t1::TPS64,    t::TPS64,    n, ords) = mad_tpsa_derivm!(t1, t, Cint(n), ords)
mad_derivm!(t1::ComplexTPS64, t::ComplexTPS64, n, ords) = mad_ctpsa_derivm!(t1, t, Cint(n), ords)

"""
    deriv!(t::TPS, t1::TPS, monomialindex...; prms=()) -> t 
    ∂!(t::TPS, t1::TPS, monomialindex...; prms=()) -> t

Sets `t` to the derivative `deriv(t1, monomialindex...; prms=prms)` in-place.
"""
deriv!(t::TPS, t1::TPS, idx::Vararg{Any,N}; prms=()) where {N} =
  (low_deriv!(t, t1, idx, prmpairs(prms)); return t)

low_deriv!(t::TPS, t1::TPS, ::Tuple{}, ::Tuple{}) = mad_deriv!(t1, t, 1)
low_deriv!(t::TPS, t1::TPS, idx::Tuple{Integer}, ::Tuple{}) = mad_deriv!(t1, t, idx[1])
function low_deriv!(t::TPS, t1::TPS, idx, prms)
  (hascolon(idx) || hascolon(prms)) && error("`deriv` needs the order of each variable and parameter")
  # (the C function needs orders, not pairs)
  ords = idx isa Tuple{Pair,Vararg} || idx === () ? slicemono(t1, idx, prms, 0x0) : monomial(t1, idx, prms)
  mad_derivm!(t1, t, length(ords), ords)
end

const ∂! = deriv!

"""
    deriv(t1::TPS, monomialindex...; prms=())
    ∂(t1::TPS, monomialindex...; prms=())

Differentiates `t1` with respect to the variable/parameter given by an integer (the first variable 
if not specified), or with respect to a monomial specified by orders or by pairs, as in `t1[...]` 
(see the Monomial Indexing section of the GTPSA manual).

# Examples
```julia-repl
julia> d = Descriptor(2, 5);

julia> Δx = vars(d);

julia> f = Δx[1] + 2*Δx[2] + 3*Δx[1]*Δx[2];

julia> deriv(f, 1)
TPS64{GTPSA.Dynamic}:
Descriptor(2, 5)
 COEFFICIENT             ORDER   EXPONENTS
 1.0000000000000000E+00    0     0 0
 3.0000000000000000E+00    1     0 1

julia> deriv(f, (1,1))
TPS64{GTPSA.Dynamic}:
Descriptor(2, 5)
 COEFFICIENT             ORDER   EXPONENTS
 3.0000000000000000E+00    0     0 0

julia> deriv(f, 2=>1)
TPS64{GTPSA.Dynamic}:
Descriptor(2, 5)
 COEFFICIENT             ORDER   EXPONENTS
 2.0000000000000000E+00    0     0 0
 3.0000000000000000E+00    1     1 0
```
"""
deriv(t1::TPS, idx::Vararg{Any,N}; prms=()) where {N} = deriv!(zero(t1), t1, idx...; prms=prms)

const ∂ = deriv

# --- getord ---

"""
    getord!(t::TPS, t1::TPS, order::Integer) -> t

Extracts one homogenous polynomial from `t1` of the given order and 
sets `t` to the result in-place.
"""
getord!(t::TPS64, t1::TPS64, order::Integer) =
  (mad_tpsa_getord!(t1, t, UInt8(order)); return t)
getord!(t::ComplexTPS64, t1::ComplexTPS64, order::Integer) =
  (mad_ctpsa_getord!(t1, t, UInt8(order)); return t)

"""
    getord(t1::TPS, order::Integer)

Extracts one homogenous polynomial from `t1` of the given order.
"""
getord(t1::TPS, order::Integer) = (t = zero(t1); getord!(t, t1, order); return t)


# --- cutord ---
"""
    cutord!(t::TPS, t1::TPS, order::Integer) -> t

Cuts out the monomials in `t1` at the given order and above. Or, if `order` 
is zero or negative, will cut monomials with orders at and below `abs(order)`. `t` 
is set to the result. See the documentation for `cutord` for examples.
"""
cutord!(t::TPS64, t1::TPS64, order::Integer) = (mad_tpsa_cutord!(t1, t, Cint(order)); return t)
cutord!(t::ComplexTPS64, t1::ComplexTPS64, order::Integer) =
  (mad_ctpsa_cutord!(t1, t, Cint(order)); return t)


"""
    cutord(t1::TPS, order::Integer)

Cuts out the monomials in `t1` at the given order and above. Or, if `order` 
is zero or negative, will cut monomials with orders at and below `abs(order)`: 
`cutord(t1, 0)` removes only the scalar part.

# Examples
```julia-repl
julia> d = Descriptor(1, 10);

julia> Δx = first(vars(d));

julia> cutord(sin(Δx), 5)
TPS64{GTPSA.Dynamic}:
Descriptor(1, 10)
 COEFFICIENT             ORDER   EXPONENTS
 1.0000000000000000E+00    1     1
-1.6666666666666666E-01    3     3

julia> cutord(sin(Δx), -5)
TPS64{GTPSA.Dynamic}:
Descriptor(1, 10)
 COEFFICIENT             ORDER   EXPONENTS
-1.9841269841269841E-04    7     7
 2.7557319223985893E-06    9     9
```
"""
cutord(t1::TPS, order::Integer) = (t = zero(t1); cutord!(t, t1, order); return t)

# --- clearord! ---
"""
    clearord!(t::TPS, order::Integer) -> t

Clears all monomial coefficients in `t` at order `order`.
"""
clearord!(t::TPS64, order::Integer)        = (mad_tpsa_clrord!(t, UInt8(order)); return t)
clearord!(t::ComplexTPS64, order::Integer) = (mad_ctpsa_clrord!(t, UInt8(order)); return t)

"""
    clearord(t1::TPS, order::Integer)

Returns a new TPS equal to `t1` but with all monomial coefficients 
at the given `order` cleared (set equal to 0).
"""
clearord(t1::TPS, order::Integer) = (t = zero(t1); copy!(t,t1); clearord!(t,order); return t)


# --- scalar ---
"""
    scalar(t::TPS)

Extracts the scalar part of the TPS. Equivalent to `t[0]` but 
this can be easily broadcasted.
"""
scalar(t::TPS) = t[0]

# fallback for non TPS types 
scalar(t::Number) = t[1]

# --- composition ---
"""
    compose!(m, m2, m1) -> m

Composes the `TPS`s (or `TPS` maps) `m2 ∘ m1`, and sets `m` equal to the result. If 
the GTPSA has more than 1 variable or parameter, then `m1` must be an array with length 
equal to the total number of variables and parameters.

# Arguments
- `m::Union{AbstractArray{<:TPS},TPS}`    
- `m2::Union{AbstractArray{<:TPS},TPS}`
- `m1::Union{AbstractArray{<:TPS},TPS}`
"""
function compose!(
  m::Union{AbstractArray{<:TPS},TPS}, 
  m2::Union{AbstractArray{<:TPS},TPS},
  m1::Union{AbstractArray{<:TPS},TPS}
)
  n = length(m)
  n2 = length(m2)
  n1 = length(m1)

  # Checks:
  n == n2 || error("Incorrect output length, received length $n but need $n2")
  numnn(first(m2)) == n1 || error("Not enough input arguments")
  if numtype(first(m)) == Float64
    mad_tpsa_compose!(Cint(-n), m2, Cint(n1), m1, m)
  else
    mad_ctpsa_compose!(Cint(-n), m2, Cint(n1), m1, m)
  end
  return m
end

"""
    compose(m2, m1)

Composes the `TPS` (map) functions `m2 ∘ m1`

# Arguments
- `m2::Union{AbstractArray{<:TPS},TPS}`
- `m1::Union{AbstractArray{<:TPS},TPS}`

`Compose` can also be called by "calling" `m2` with `m1`, e.g. `m2(m1)`, or using the 
composition operator `m2 ∘ m1`.
"""
function compose(m2::Union{AbstractArray{<:TPS},TPS}, m1::Union{AbstractArray{<:TPS},TPS})
  T = promote_type(eltype(m1), eltype(m2))
  T == eltype(m1) ? m1prom = m1 : m1prom = T.(m1)
  T == eltype(m2) ? m2prom = m2 : m2prom = T.(m2)
  m = zero(m2prom)
  compose!(m, m2prom, m1prom)
  return m
end

∘(m2::Union{AbstractArray{<:TPS},TPS}, m1::Union{AbstractArray{<:TPS},TPS}) = compose(m2, m1)

(f::TPS)(g::AbstractArray{<:TPS}) = compose(f, g)
(f::TPS)(g::TPS) = compose(f, g)
(f::TPS)(g::TPS, gs::TPS...) = compose(f, vcat(g, collect(gs)))

(f::AbstractArray{<:TPS})(g::AbstractArray{<:TPS}) = compose(f, g)
(f::AbstractArray{<:TPS})(g::TPS)= compose(f, g)
(f::AbstractArray{<:TPS})(g::TPS, gs::TPS...)= compose(f, vcat(g, collect(gs)))


# --- translate ---
"""
    translate!(m, m1, x) -> m

Sets `m` to `m1` with its expansion point translated by `x`.

# Arguments
- `m::Union{AbstractArray{<:TPS},TPS}`    -- Output `TPS` or `TPS` map containing `m` translated by `x`
- `m1::Union{AbstractArray{<:TPS},TPS}` -- `TPS` or `TPS` map to translate by `x`
- `x::Union{Ref{T},AbstractArray{T}}`             -- Amount to translate the expansion point of `m1` by each variable. If the GTPSA has only 1 variable, then this may be a `Ref`.
"""
function translate!(
  m::Union{AbstractArray{<:TPS},TPS}, 
  m1::Union{AbstractArray{<:TPS},TPS}, 
  x::Union{Ref{T},AbstractArray{T}}
) where {T<:Union{Float64,ComplexF64}}
  n = length(m)
  n1 = length(m1)
  nx = length(x)

  # Checks:
  n == n1 || error("Incorrect output length, received length $n but need $n1")
  numvars(first(m1)) == nx || error("Length of `x` must be equal to the number of variables")
  xc = cmem(x)
  # (the C library translates at most nv TPSs at once)
  foreach_chunk(n1, nx) do r
    m1r, mr = m1 isa TPS ? (m1, m) : (view(m1, r), view(m, r))
    T == Float64 ? mad_tpsa_translate!(Cint(length(r)), m1r, Cint(nx), xc, mr) : 
                   mad_ctpsa_translate!(Cint(length(r)), m1r, Cint(nx), xc, mr)
  end
  return m
end

"""
    translate(m1, x)

Translates the expansion point of `m1` by `x`.

# Arguments
- `m1::Union{AbstractArray{<:TPS},TPS}`  -- `TPS` or `TPS` map to translate
- `x::Union{Number,AbstractArray{<:Number}}` -- Amount(s) to translate the expansion point of each variable
"""
function translate(m1::Union{AbstractArray{<:TPS},TPS}, x::Union{Number,AbstractArray{<:Number}})
  T = promote_type(eltype(m1), eltype(x))
  T == eltype(m1) ? m1prom = m1 : m1prom = T.(m1)
  T == eltype(x) ? xprom = x : xprom = (GTPSA.numtype(T)).(x)
  if xprom isa Number
    xprom = Ref{GTPSA.numtype(T)}(xprom)
  end
  m = zero(m1prom)
  translate!(m, m1prom, xprom)
  return m
end


# --- inv! ---

"""
    inv!(m, m1)

Inverts the `TPS` map `m1` and sets `m` equal to the result. The scalar part of 
`m1` is ignored, so the user is responsible for ensuring the coordinate system 
is correct by either translating `m` or translating the coordinate system.

Also see `GTPSA.inv`, which only acts on `AbstractVector{<:TPS}` types.

# Arguments
- `m::AbstractArray{<:TPS}`
- `m1::AbstractArray{<:TPS}`
"""
function inv!(m::AbstractArray{<:TPS}, m1::AbstractArray{<:TPS})
  n = length(m)
  n1 = length(m1)
  nn = numnn(first(m1))
  nv = numvars(first(m1))
  n1 == nn || error("Length of `m1` must equal the number of variables + parameters in the GTPSA to invert")
  n  >= nv || error("Length of result `m` must be at least equal to the number of variables in the GTPSA to invert")

  # The C function needs the parameters in the result (the same as those of m1)
  mc = n < nn ? vcat(view(m, 1:nv), view(m1, nv+1:nn)) : m
  for i=nv+1:min(n,nn)
    copy!(m[i], m1[i])
  end
  
  check_invertible(m1)
  if numtype(first(m1)) == Float64
    mad_tpsa_minv!(Cint(nn), m1, Cint(nv), mc)
  else
    mad_ctpsa_minv!(Cint(nn), m1, Cint(nv), mc)
  end

  return m
end

# The C library inverts a singular linear part with only a warning (a least-squares solution of
# the linear system): the linear part in the variables must be invertible, for a partial inverse
# (select[i] != 0 for the variables solved for) with the identity in the other rows
function check_invertible(m1, select=nothing)
  nv = Int(numvars(first(m1)))
  J = [isnothing(select) || select[i] != 0 ? geti(m1[i], j) : numtype(first(m1))(i == j) 
       for i in 1:nv, j in 1:nv]
  LinearAlgebra.issuccess(LinearAlgebra.lu!(J; check=false)) ||
    throw(GTPSAError("invalid singular map: its linear part in the variables" *
                     (isnothing(select) ? "" : " solved for") * " is not invertible"))
  return
end

"""
    inv(m1::AbstractVector{<:TPS})

Returns the inverse of the `TPS` map `m1`. The scalar part of `m1` is ignored, 
so the user is responsible for ensuring the coordinate system is correct by 
either translating `m` or translating the coordinate system.

`inv` is not defined for a single `TPS` because it will clash with the 
regular `Number` function `inv`, which should calculate `1/x` instead.
To invert a single `TPS` function, call `first(inv([f]))`.
"""
function inv(m1::AbstractVector{<:TPS})
  m = zero(m1)
  inv!(m, m1)
  return m
end


