# --- Monomial indices ---
# The index of a monomial is an Integer (the i-th coefficient), a list (Tuple or AbstractVector) 
# of the orders of the variables and parameters, or Pairs variable => order. With a Colon (as an 
# order, as the last order for all the following ones, or with the Pairs for all the others) it 
# is the index of a slice. `prms` are Pairs parameter => order, or a Colon.
const ANY   = 0xff  # Any order, in the orders of a slice
const UNSET = 0xfe  # Order not specified

indexerror() = error("Invalid index of a TPS. Use an integer for the i-th coefficient, e.g. " *
  "`t[3]`, a tuple or vector of the orders, e.g. `t[(2,0,1)]`, or pairs variable => order, " *
  "e.g. `t[1=>2, 3=>1]`. For several coefficients use e.g. `[t[i] for i in 1:3]`.")

# (known from the types, except for a vector of abstract eltype, e.g. [2,:,1])
hascolon(x) = false
hascolon(::Colon) = true
hascolon(p::Pair) = hascolon(p.second)
hascolon(::Tuple{}) = false
hascolon(x::Tuple) = hascolon(first(x)) || hascolon(Base.tail(x))
hascolon(::AbstractVector{<:Integer}) = false
hascolon(x::AbstractVector) = any(hascolon, x)

order(o::Integer) = 0 <= o < UNSET ? o % UInt8 : error("Invalid order $o")
order(::Colon) = ANY
order(o) = indexerror()

prmpairs(p::Union{Pair,Colon}) = (p,)
prmpairs(p::Tuple{Vararg{Union{Pair,Colon}}}) = p
prmpairs(p::AbstractVector) = prmpairs((p...,))
prmpairs(p) = error("`prms` must be pairs parameter => order, e.g. `prms=1=>2` or " *
  "`prms=(1=>2, 3=>1)`")

# A monomial of N numbers as passed to C: the orders (T = UInt8), or sparse (T = Cint) as 
# variable, order, variable, order, ...
struct MonoRef{T,N}
  m::Base.RefValue{NTuple{N,T}}
end
Base.eltype(::MonoRef{T}) where {T} = T
Base.length(::MonoRef{T,N}) where {T,N} = N
Base.unsafe_convert(::Type{Ptr{T}}, m::MonoRef{T}) where {T} =
  Ptr{T}(Base.unsafe_convert(Ptr{Cvoid}, m.m))

# Monomial of an index without Colons
monomial(t::TPS, idx::Tuple{Union{Tuple,AbstractVector}}, ::Tuple{}) = monorders(first(idx))
@inline function monomial(t::TPS, idx::Tuple{Vararg{Pair}}, prms::Tuple{Vararg{Pair}})
  length(idx) + length(prms) <= 8 || return slicemono(t, idx, prms, 0x0)
  nv = numvars(t)
  p = sortpairs((map(p->cpair(p, 0), idx)..., map(p->cpair(p, nv), prms)...))
  return MonoRef(Ref(flatpairs(p)))
end
monomial(t::TPS, ::Tuple{}, ::Tuple{}) = indexerror()
monomial(t::TPS, idx, prms) = slicemono(t, idx, prms, 0x0)

monorders(o::Tuple{Vararg{Integer}}) = MonoRef(Ref(map(order, o)))
monorders(::Tuple{}) = MonoRef(Ref((0x0,)))
monorders(o::Vector{UInt8}) = o
monorders(o::AbstractVector) = UInt8[order(x) for x in o]
monorders(o) = indexerror()
monorders(::AbstractRange) = indexerror()

# The C library needs the variables in ascending order, and checks them and the orders
cpair(p::Pair{<:Integer,<:Integer}, nv) =
  p.first > 0 ? Cint(p.first+nv)=>Cint(p.second) : error("Invalid variable/parameter $(p.first)")
cpair(p, nv) = indexerror()
sortpairs(::Tuple{}) = ()
sortpairs(p::Tuple) = insertpair(first(p), sortpairs(Base.tail(p)))
insertpair(p, ::Tuple{}) = (p,)
insertpair(p, s::Tuple) =
  p.first <= first(s).first ? (p, s...) : (first(s), insertpair(p, Base.tail(s))...)
flatpairs(::Tuple{}) = ()
flatpairs(p::Tuple) = (first(p).first, first(p).second, flatpairs(Base.tail(p))...)

# Order of each variable and parameter of an index, ANY for a Colon, and rest if not specified
function slicemono(t::TPS, idx, prms, rest)
  nn = Int(numnn(t))
  m = fill(UNSET, nn)
  setorders!(m, Int(numvars(t))+1:nn, prms)
  setorders!(m, 1:nn, idx)
  return replace!(m, UNSET=>rest)
end

function setorders!(m, r, idx::Tuple{Union{Tuple,AbstractVector}})
  o = first(idx)
  o isa AbstractRange && indexerror()
  length(o) <= length(r) ||
    error("Received $(length(o)) orders for $(length(r)) variables and parameters")
  for (i, x) in enumerate(o)
    setorder!(m, r[i], x)
  end
  !isempty(o) && last(o) isa Colon && replace!(view(m, r), UNSET=>ANY)
  return
end
# (an integer here is a variable/parameter to first order)
setorders!(m, r, idx::Tuple{Integer}) = setorders!(m, r, (idx[1]=>1,))
setorders!(m, r, idx::Tuple{Integer,Colon}) = setorders!(m, r, (idx[1]=>1, :))
function setorders!(m, r, idx::Tuple)
  foreach(idx) do p
    p isa Colon && return
    p isa Pair{<:Integer} || indexerror()
    1 <= p.first <= length(r) || error("Invalid variable/parameter $(p.first)")
    setorder!(m, r[p.first], p.second)
  end
  any(p->p isa Colon, idx) && replace!(view(m, r), UNSET=>ANY)
  return
end
function setorder!(m, i, o)
  m[i] == UNSET || error("Order of variable/parameter $i specified more than once")
  m[i] = order(o)
end

# --- Setter ---
# (inlined: then the MonoRef is not allocated)
@inline getmono(t::TPS, m) =
  eltype(m) == Cint ? getsm(t, length(m), m) : getm(t, length(m), m)
@inline setmono!(t::TPS, v, m) =
  eltype(m) == Cint ? setsm!(t, length(m), m, 0, v) : setm!(t, length(m), m, 0, v)

setindex!(t::TPS, v, idx::Vararg{Any,N}; prms=()) where {N} = lowset!(t, v, idx, prmpairs(prms))

lowset!(t::TPS, v, idx::Tuple{Integer}, ::Tuple{}) = seti!(t, idx[1], 0, v)
function lowset!(t::TPS, v, idx, prms)
  (hascolon(idx) || hascolon(prms)) && error("A slice of a TPS cannot be set")
  return setmono!(t, v, monomial(t, idx, prms))
end

# --- Getter ---
getindex(t::TPS, idx::Vararg{Any,N}; prms=()) where {N} = lowget(t, idx, prmpairs(prms))
# (Base defines these for a Number)
getindex(t::TPS) = t
getindex(t::TPS, i::Integer) = geti(t, i)
getindex(t::TPS, i::Integer...) = lowget(t, i, ())
getindex(t::TPS, ::CartesianIndex{0}) = t

lowget(t::TPS, ::Tuple{}, ::Tuple{}) = t
lowget(t::TPS, idx::Tuple{Integer}, ::Tuple{}) = geti(t, idx[1])
lowget(t::TPS, idx, prms) = hascolon(idx) || hascolon(prms) ?
  lowslice!(zero(t), t, slicemono(t, idx, prms, 0x0), false) : getmono(t, monomial(t, idx, prms))

"""
    numcoefs(t::TPS)

Returns the maximum number of monomials (including the scalar part)
in the `TPS`/`ComplexTPS64` given its `Descriptor`. 
"""
numcoefs(t::TPS) = len(t)

firstindex(t::TPS) = 0
lastindex(t::TPS) = numcoefs(t)-1

# --- Slicing, par ---
# Sets r to the terms of t with the orders m (ANY: any order), for par with these orders removed
function lowslice!(r::TPS, t::TPS, m::Vector{UInt8}, par::Bool)
  r === t && error("The result of a slice cannot be the sliced TPS")
  getdesc(r) == getdesc(t) ||
    error("The result of a slice must have the Descriptor of the sliced TPS")
  clear!(r)
  monos = unsafe_load(t.d).To  # the monomial of each coefficient
  fixed = findall(!=(ANY), m)
  mr = zeros(UInt8, length(m))
  v = Ref{numtype(t)}()
  i = cycle!(t, -1, 0, C_NULL, v)
  while i >= 0
    mt = unsafe_load(monos, i+1)
    if all(j->unsafe_load(mt, j) == @inbounds(m[j]), fixed)
      if par
        for j in eachindex(m)
          m[j] == ANY && (mr[j] = unsafe_load(mt, j))
        end
        setm!(r, length(mr), mr, 0, v[])
      else
        seti!(r, i, 0, v[])
      end
    end
    i = cycle!(t, i, 0, C_NULL, v)
  end
  return r
end

"""
    GTPSA.slice!(r::TPS, t::TPS, monomialindex...; prms=()) -> r

Sets `r` to the slice `t[monomialindex..., prms=prms]` in-place.
"""
slice!(r::TPS, t::TPS, idx::Vararg{Any,N}; prms=()) where {N} =
  lowslice!(r, t, slicemono(t, idx, prmpairs(prms), 0x0), false)

"""
    par(t::TPS, monomialindex...; prms=())

Extracts the polynomial of all the terms of `t` with the specified orders of variables and 
parameters, and removes these variables and parameters from it. The index is as for `t[...]` (see 
the Monomial Indexing section of the GTPSA manual), except that variables and parameters that are 
not specified may have any order, and that an integer `i` is the `i`-th variable/parameter (to 
first order).

# Examples
```julia-repl
julia> d = Descriptor(5, 10; np=2, po=10, to=10);

julia> Δx = vars(d);

julia> Δk = prms(d);

julia> f = 2*Δx[1]^2*Δx[3] + 3*Δx[1]^2*Δx[2]*Δx[3]*Δx[4]^2*Δx[5]*Δk[1] + 6*Δx[3] + 5
TPS64{GTPSA.Dynamic}:
Descriptor(NV=5, MO=10, NP=2, PO=10, KO=1, TO=10)
 COEFFICIENT             ORDER   EXPONENTS
 5.0000000000000000E+00    0     0 0  0 0  0
 6.0000000000000000E+00    1     0 0  1 0  0
 2.0000000000000000E+00    3     2 0  1 0  0
 3.0000000000000000E+00    8     2 1  1 2  1  6^1

julia> par(f, 3)
TPS64{GTPSA.Dynamic}:
Descriptor(NV=5, MO=10, NP=2, PO=10, KO=1, TO=10)
 COEFFICIENT             ORDER   EXPONENTS
 6.0000000000000000E+00    0     0 0  0 0  0
 2.0000000000000000E+00    2     2 0  0 0  0
 3.0000000000000000E+00    7     2 1  0 2  1  6^1

julia> par(f, prms=1=>1)
TPS64{GTPSA.Dynamic}:
Descriptor(NV=5, MO=10, NP=2, PO=10, KO=1, TO=10)
 COEFFICIENT             ORDER   EXPONENTS
 3.0000000000000000E+00    7     2 1  1 2  1

julia> par(f, (2,:,1))
TPS64{GTPSA.Dynamic}:
Descriptor(NV=5, MO=10, NP=2, PO=10, KO=1, TO=10)
 COEFFICIENT             ORDER   EXPONENTS
 2.0000000000000000E+00    0     0 0  0 0  0
 3.0000000000000000E+00    5     0 1  0 2  1  6^1

julia> par(f, (2,0,1))
TPS64{GTPSA.Dynamic}:
Descriptor(NV=5, MO=10, NP=2, PO=10, KO=1, TO=10)
 COEFFICIENT             ORDER   EXPONENTS
 2.0000000000000000E+00    0     0 0  0 0  0

julia> par(f, 1=>2, 3=>1)
TPS64{GTPSA.Dynamic}:
Descriptor(NV=5, MO=10, NP=2, PO=10, KO=1, TO=10)
 COEFFICIENT             ORDER   EXPONENTS
 2.0000000000000000E+00    0     0 0  0 0  0
 3.0000000000000000E+00    5     0 1  0 2  1  6^1
```
"""
par(t::TPS, idx::Vararg{Any,N}; prms=()) where {N} = par!(zero(t), t, idx...; prms=prms)

"""
    GTPSA.par!(r::TPS, t::TPS, monomialindex...; prms=()) -> r

Sets `r` to `par(t, monomialindex...; prms=prms)` in-place.
"""
par!(r::TPS, t::TPS, idx::Vararg{Any,N}; prms=()) where {N} =
  lowslice!(r, t, slicemono(t, idx, prmpairs(prms), ANY), true)

# --- gradient, jacobian, hessian getters ---

"""
    GTPSA.gradient!(result, t::TPS; include_prms=true, unsafe_inbounds=false)

Extracts the first-order partial derivatives (evaluated at 0) from the TPS and fills the `result` 
vector in-place. The partial derivatives wrt the parameters will also be extracted 
when the `include_prms` flag is set to `true`. Note that this function is not 
calculating anything - just extracting the first-order monomial coefficients already 
in the TPS.

### Input
- `t`               -- `TPS`/`ComplexTPS64` to extract the gradient from
- `include_prms`  -- (Optional) Extract partial derivatives wrt parameters. Default is true
- `unsafe_inbounds` -- (Optional) Flag which, if false, ignores checking the size of `result`. The size of `result` is used to index the `TPS`. Default is `false`

### Output
- `result`         -- Vector to fill with the gradient of the TPS, must be 1-based indexing
"""
function gradient!(result, t::TPS; include_prms=true, unsafe_inbounds=false)
  Base.require_one_based_indexing(result)
  n = numvars(t)
  if include_prms
    n += numprms(t)
  end
  if !unsafe_inbounds && length(result) != n
    error("Incorrect size for result")
  end
  getv!(t, 1, length(result), result)
  return
end

"""
    GTPSA.gradient(t::TPS; include_prms=true)

Extracts the first-order partial derivatives (evaluated at 0) from the TPS. The partial 
derivatives wrt the parameters will also be extracted when the `include_prms` flag is 
set to `true`. Note that this function is not calculating anything - just extracting the 
first-order monomial coefficients already in the TPS.

### Input
- `t`              -- `TPS`/`ComplexTPS64` to extract the gradient from
- `include_prms` -- (Optional) Extract partial derivatives wrt parameters. Default is true

### Output
- `grad`           -- Gradient of the TPS
"""
function gradient(t::TPS; include_prms=true)
  n = numvars(t)
  if include_prms
    n += numprms(t)
  end
  grad = Vector{numtype(t)}(undef, n)
  getv!(t, 1, n, grad)
  return grad
end

"""
    GTPSA.jacobian!(result, m::AbstractArray{<:TPS}; include_prms=true, unsafe_inbounds=false)

Extracts the first-order partial derivatives (evaluated at 0) from the array of TPSs. 
and fills the `result` matrix in-place. The partial derivatives wrt the parameters will 
also be extracted when the `include_prms` flag is set to `true`. Note that this function 
is not calculating anything - just extracting the first-order monomial coefficients already 
in the TPSs.

### Input
- `m`               -- Array of TPSs to extract the Jacobian from, must be 1-based indexing
- `include_prms`  -- (Optional) Extract partial derivatives wrt parameters. Default is true
- `unsafe_inbounds` -- (Optional) Flag which, if false, ignores checking the size of `result`. The size of `result` is used to index the `TPS`. Default is `false`

### Output
- `result`         -- Matrix to fill with the Jacobian of `m`, must be 1-based indexing
"""
function jacobian!(result, m::AbstractArray{<:TPS}; include_prms=true, unsafe_inbounds=false)
  Base.require_one_based_indexing(result, m)
  n = numvars(first(m))
  if include_prms
    n += numprms(first(m))
  end
  
  if !unsafe_inbounds && size(result) != (length(m), n)
    error("Incorrect size for result")
  end


  for i=1:size(result, 2)
    for j=1:size(result, 1)
      result[j,i] = geti(m[j], i)
    end
  end
  return
end

"""
    GTPSA.jacobian(m::AbstractArray{<:TPS}; include_prms=true)

Extracts the first-order partial derivatives (evaluated at 0) from the array of TPSs. 
The partial derivatives wrt the parameters will also be extracted when the `include_prms` 
flag is set to `true`. Note that this function is not calculating anything - just extracting 
the first-order monomial coefficients already in the TPSs.

### Input
- `m`              -- Array of TPSs to extract the Jacobian from, must be 1-based indexing
- `include_prms` -- (Optional) Extract partial derivatives wrt parameters. Default is true

### Output
- `J`              -- Jacobian of `m`
"""
function jacobian(m::AbstractArray{<:TPS}; include_prms=true)
  Base.require_one_based_indexing(m)
  n = numvars(first(m))
  if include_prms
    n += numprms(first(m))
  end
  J = Matrix{numtype(first(m))}(undef, length(m), n)
  jacobian!(J, m; include_prms=include_prms)
  return J
end

"""
    GTPSA.jacobiant!(result, m::AbstractArray{<:TPS}; include_prms=true, unsafe_inbounds=false)

Extracts the first-order partial derivatives (evaluated at 0) from the array of TPSs, 
as the transpose of the Jacobian. The partial derivatives wrt the parameters will also 
be extracted when the `include_prms` flag is set to `true`. Note that this function is 
not calculating anything - just extracting the first-order monomial coefficients already 
in the TPSs and filling `result`.

### Input
- `m`               -- Vector of TPSs to extract the Jacobian from, must be 1-based indexing
- `include_prms`  -- (Optional) Extract partial derivatives wrt parameters. Default is true
- `unsafe_inbounds` -- (Optional) Flag which, if false, ignores checking the size of `result`. The size of `result` is used to index the `TPS`. Default is `false`

### Output
- `result`         -- Matrix to fill with the transpose of the Jacobian of `m`, must be 1-based indexing
"""
function jacobiant!(result, m::AbstractArray{<:TPS}; include_prms=true, unsafe_inbounds=false)
  Base.require_one_based_indexing(result, m)
  n = numvars(first(m))
  if include_prms
    n += numprms(first(m))
  end
  if !unsafe_inbounds && size(result) != (n, length(m))
    error("Incorrect size for result")
  end
  for i=1:size(result, 2)
    getv!(m[i], 1, size(result, 1), pointer(result, size(result, 1)*(i-1)+1))
  end
end

"""
    GTPSA.jacobiant(m::AbstractArray{<:TPS}; include_prms=true) where {N,P,I}

Extracts the first-order partial derivatives (evaluated at 0) from the array of TPSs, 
as the transpose of the Jacobian. The partial derivatives wrt the parameters will also 
be extracted when the `include_prms` flag is set to `true`. Note that this function is 
not calculating anything - just extracting the first-order monomial coefficients already 
in the TPSs.

### Input
- `m`              -- Array of TPSs to extract the Jacobian from, must be 1-based indexing
- `include_prms` -- (Optional) Extract partial derivatives wrt parameters. Default is true

### Output
- `Jt`             -- Transpose of the Jacobian of `m`
"""
function jacobiant(m::AbstractArray{<:TPS}; include_prms=true)
  Base.require_one_based_indexing(m)
  n = numvars(first(m))
  if include_prms
    n += numprms(first(m))
  end
  result = Matrix{numtype(first(m))}(undef, n, length(m))
  jacobiant!(result, m, include_prms=include_prms)
  return result
end


"""
    GTPSA.hessian!(result, t::TPS; include_prms=true, tmp_mono::Union{Nothing,Vector{UInt8}}=nothing, unsafe_fast=false, unsafe_inbounds=false)

Extracts the second-order partial derivatives (evaluated at 0) from the TPS 
and fills the `result` matrix in-place. The partial derivatives wrt the parameters will 
also be extracted when the `include_prms` flag is set to `true`. Note that this function 
is not calculating anything - just extracting the second-order monomial coefficients already 
in the TPS.

### Input
- `t`               -- `TPS`/`ComplexTPS64` to extract the Hessian from
- `include_prms`  -- (Optional) Extract partial derivatives wrt parameters. Default is true
- `tmp_mono`        -- (Optional) `Vector{UInt8}` to store the monomial, when different orders of truncation are used
- `unsafe_fast`     -- (Optional) Flag to specify that "fast" indexing should be used without checking. This will give incorrect results if any variable has a TO < 2. Default is `false`.
- `unsafe_inbounds` -- (Optional) Flag which, if false, ignores checking the size of `result`. The size of `result` is used to index the `TPS`. Default is `false`

### Output
- `result`         -- Matrix to fill with the Hessian of the TPS, must be 1-based indexing
"""
function hessian!(result, t::TPS; include_prms=true, tmp_mono::Union{Nothing,Vector{UInt8}}=nothing, unsafe_fast=false, unsafe_inbounds=false)
  Base.require_one_based_indexing(result)
  desc = unsafe_load(t.d)
  n = desc.nv
  if include_prms
    n += desc.np
  end

  if !unsafe_inbounds && size(result) != (n, n)
    error("Incorrect size for result")
  end

  nn = desc.nn

  result .= 0.

  # If all variables/variable+parameters have truncation order > 2, then 
  # the indexing is known beforehand and we can do it faster
  fast = true
  if !unsafe_fast
    i = 1
    while fast && i <= n
      if unsafe_load(desc.no, i) < 0x2
        fast = false  # use "slow" indexing
      end
      i += 1
    end
  end
  
  if fast
    idx = desc.nv+desc.np
    endidx = floor(n*(n+1)/2)+nn
    curdiag = 1
    col = 1
    v = Ref{numtype(t)}()
    idx = cycle!(t, idx, 0, C_NULL, v)
    while idx <= endidx && idx > 0
      h_idx = idx-nn
      while h_idx > curdiag
        col += 1
        curdiag += col
      end
      row = col-(curdiag-h_idx)
      #println("row = ", row, ", col = ", col)
      if row==col
        result[row,col] = 2*v[]
      else
        result[row,col] = v[]
        result[col,row] = v[]
      end
      idx = cycle!(t, idx, 0, C_NULL, v)
    end
  else
    # If there are some variables/parameters with TO == 1, we have to do it "slow"
    # because the indexing of TPSA index -> hessian index can be very complicated.
    # I saw slow in quotes because it is likely still much faster than the calculation
    # of the Hessian itself (this is just a getter)  
    idx = desc.nv+desc.np # start at 2nd order
    v = Ref{numtype(t)}()
    if isnothing(tmp_mono)
      mono = Vector{UInt8}(undef, nn)
    else
      length(tmp_mono) == nn || error("length(tmp_mono) must be $nn, received $(length(tmp_mono))")
      mono = tmp_mono
    end
    idx = cycle!(t, idx, nn, mono, v)
    while idx > 0 
      if sum(mono) > 0x2
        return result
      end
      i = findfirst(x->x==0x1, mono)
      if isnothing(i)
        i = findfirst(x->x==0x2, mono)
        if isnothing(i)
          return result
        end
        if i <= n
          result[i,i] = 2*v[]   # Multiply by 2 because taylor coefficient on diagonal is 1/2!*d2f/dx2
        end
      else 
        j = findlast(x->x==0x1, mono)
        if isnothing(j)
          return result
        end
        if i <= n && j <= n
          result[i,j] = v[]
          result[j,i] = v[]
        end
      end
      idx = cycle!(t, idx, nn, mono, v)
    end
  end
  return result
end

"""
    GTPSA.hessian(t::TPS; include_prms=true)

Extracts the second-order partial derivatives (evaluated at 0) from the TPS.
The partial derivatives wrt the parameters will also be extracted when the `include_prms` 
flag is set to `true`. Note that this function is not calculating anything - just extracting 
the second-order monomial coefficients already in the TPS.

### Input
- `t`              -- `TPS`/`ComplexTPS64` to extract the Hessian from
- `include_prms` -- (Optional) Extract partial derivatives wrt parameters. Default is true

### Output
- `H`              -- Hessian of the TPS
"""
function hessian(t::TPS; include_prms=true)
  desc = unsafe_load(t.d)
  n = desc.nv
  if include_prms
    n += desc.np
  end

  H = zeros(numtype(t), n, n)

  hessian!(H, t, include_prms=include_prms)
  return H
end
