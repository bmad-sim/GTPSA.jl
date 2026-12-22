struct Descriptor
  desc::Ptr{Desc}
  function Descriptor(desc::Ptr{Desc})::Descriptor
    d = new(desc)
    return d
  end
end

"""
    Descriptor(nv::Integer, vo::Integer; np::Integer=0, po::Integer=1, ko::Integer=1,
               to=vo+po, no=nothing)::Descriptor

Creates a TPSA `Descriptor` with `nv` variables truncated at order `vo`, and `np` parameters
truncated at order `po`. A monomial with orders `a` in the variables and `b` in the parameters
is kept if

- `sum(a) <= vo` and `sum(b) <= po`,
- `sum(b) <= ko` if it contains two or more parameters (cross terms),
- `sum(a) + sum(b) <= to`,
- each order in `a` and `b` is at most the individual order given in `no`.

With the default `ko = 1` there are no cross terms: e.g. with `np = 2` and `po = 2`, `k1^2` and
`k2^2` are kept but `k1*k2` is not.

### Input
- `nv` -- Number of variables
- `vo` -- Truncation order of the variables part of a monomial
- `np` -- (Optional) Number of parameters, default is 0
- `po` -- (Optional) Truncation order of the parameters part of a monomial, default is 1
- `ko` -- (Optional) Truncation order of the parameters part of monomials with two or more
          parameters, `ko <= po`, default is 1
- `to` -- (Optional) Truncation order of the monomials, `vo <= to <= vo+po`, default is `vo+po`
- `no` -- (Optional) `Vector` of the individual truncation orders of the `nv` variables and the
          `np` parameters. `vo` is raised to the largest order of the variables in `no`, and
          `po` to the largest order of the parameters.
"""
function Descriptor(nv::Integer, vo::Integer; np::Integer=0, po::Integer=1, ko::Integer=1,
                    to::Union{Integer,Nothing}=nothing,
                    no::Union{AbstractVector{<:Integer},Nothing}=nothing)
  # (the C library would change orders out of range silently)
  nv >= 1 || error("The number of variables nv = $nv must be at least 1")
  np >= 0 || error("The number of parameters np = $np must not be negative")
  isnothing(no) || length(no) == nv+np || error("`no` must have length nv+np = $(nv+np)")
  isnothing(no) || all(>(0), no) || error("Individual truncation orders in `no` must be > 0")
  vo >= 1 || error("The order of the variables vo = $vo must be at least 1")
  # (the orders raised by no)
  vo1 = isnothing(no) ? vo : max(vo, maximum(view(no, 1:nv)))
  if np > 0
    po >= 1 || error("The order of the parameters po = $po must be at least 1")
    po1 = isnothing(no) ? po : max(po, maximum(view(no, nv+1:nv+np)))
    1 <= ko <= po1 || error("The order of the cross terms of parameters ko = $ko must be in 1:po ",
                            "(po = $po1)")
    isnothing(to) || vo1 <= to <= vo1+po1 ||
      error("The total order to = $to must be in vo:vo+po ($vo1:$(vo1+po1))")
  else
    isnothing(to) || to == vo1 || error("Without parameters the total order to = $to must be vo ",
                                        "= $vo1")
  end
  no_ = isnothing(no) ? C_NULL : convert(Vector{Cuchar}, no)
  # (the C library keeps all Descriptors in a global table: one thread at a time)
  lock(DESC_LOCK)
  try
    d = Descriptor(mad_desc_newvpo(Cint(nv), UInt8(vo), Cint(np), UInt8(po), UInt8(ko),
                                   UInt8(something(to, 0)), no_))
    # (in a with_descriptor the current one is that given there)
    isnothing(DESC_SCOPED[]) && (GTPSA.desc_current = d)
    return d
  finally
    unlock(DESC_LOCK)
  end
end
const DESC_LOCK = Threads.SpinLock() # (the C function does not yield)
