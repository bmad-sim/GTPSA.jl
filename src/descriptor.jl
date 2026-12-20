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
- `vo` -- Truncation order of the variables part of a monomial (`mo` in MAD-NG)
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
  isnothing(to) || to >= vo || error("Truncation order to = $to < vo = $vo")
  isnothing(no) || length(no) == nv+np || error("`no` must have length nv+np = $(nv+np)")
  isnothing(no) || all(>(0), no) || error("Individual truncation orders in `no` must be > 0")
  no_ = isnothing(no) ? C_NULL : convert(Vector{Cuchar}, no)
  d = Descriptor(mad_desc_newvpo(Cint(nv), UInt8(vo), Cint(np), UInt8(po), UInt8(ko),
                                 UInt8(something(to, 0)), no_))
  GTPSA.desc_current = d
  return d
end
