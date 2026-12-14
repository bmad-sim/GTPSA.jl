struct Descriptor
  desc::Ptr{Desc}
  function Descriptor(desc::Ptr{Desc})::Descriptor
    d = new(desc)
    return d
  end
end

"""
    Descriptor(nv::Integer, mo::Integer)::Descriptor

Creates a TPSA `Descriptor` with `nv` variables, and a maximum truncation order `mo`.

### Input
- `nv` -- Number of variables in the TPSA
- `mo` -- Maximum truncation order of the TPSA
"""
function Descriptor(nv::Integer, mo::Integer)::Descriptor
  d = Descriptor(mad_desc_newv(Cint(nv), UInt8(mo)))
  GTPSA.desc_current = d
  return d
end

"""
    Descriptor(vos::Vector{<:Integer}, mo::Integer)::Descriptor

Creates a TPSA `Descriptor` with `length(vos)` variables with individual truncation 
orders specified in the Vector `vos`, and a maximum truncation order `mo` for the TPSA.

### Input
- `vos` -- `Vector` of the individual truncation orders of each variable
- `mo`  -- Maximum truncation order of the TPSA, <= sum(vos)
"""
function Descriptor(vos::Vector{<:Integer}, mo::Integer)::Descriptor
  all(vos .<= mo) == true || error("Atleast one variable truncation order is > the maximum truncation order!")
  mo <= sum(vos) || (@info "Maximum order too high: setting maximum order = sum($vos) = $(sum(vos))"; mo = sum(vos))
  nv = length(vos)
  np = 0
  po = 0
  no = vos
  d = Descriptor(mad_desc_newvpo(Cint(nv), UInt8(mo), Cint(np), UInt8(po), 0x0, 0x0,
                                 convert(Vector{Cuchar}, no)))
  GTPSA.desc_current = d
  return d
end

"""
    Descriptor(nv::Integer, mo::Integer, np::Integer, po::Integer)::Descriptor

Creates a TPSA `Descriptor` with `nv` variables and `np` parameters. The maximum 
truncation order is `mo` (including the parameters), and the truncation order for 
the parameters part of a monomial is `po`.

### Input
- `nv` -- Number of variables in the TPSA
- `mo` -- Maximum truncation order of the TPSA including variables and parameters
- `np` -- Number of parameters in the TPSA
- `po` -- Truncation order of the parameters part of a monomial
"""
function Descriptor(nv::Integer, mo::Integer, np::Integer, po::Integer)::Descriptor
  # mo is the total order, and the parameters cross terms are kept up to po
  np > 0 && max(po,1) > max(mo,1) && error("Invalid parameters maximum order: po > mo")
  d = Descriptor(mad_desc_newvp(Cint(nv), UInt8(mo), Cint(np), UInt8(po), UInt8(po),
                                UInt8(max(mo,1))))
  GTPSA.desc_current = d
  return d
end


"""
    Descriptor(vos::Vector{<:Integer}, mo::Integer, pos::Vector{<:Integer}, po::Integer)::Descriptor

Creates a TPSA `Descriptor` with `length(vos)` variables with individual truncation 
orders specified in `vos`, and `length(pos)` parameters with individual truncation 
orders specified in `pos`. The maximum truncation order including both variables and 
parameters is `mo`, and the truncation order for just the parameters part of the is `po`.

### Input
- `vos` -- `Vector` of the individual truncation orders of each variable
- `mo`  -- Maximum truncation order of the TPSA including variables and parameters
- `pos` -- `Vector` of the individual truncation orders of each parameter
- `po` -- Truncation order of the parameters part of a monomial
"""
function Descriptor(vos::Vector{<:Integer}, mo::Integer, pos::Vector{<:Integer}, po::Integer)::Descriptor
  nv = length(vos)
  np = length(pos)
  no = vcat(vos,pos)
  # mo is the total order, and the parameters cross terms are kept up to po
  mo = max(mo, maximum(no; init=0))
  po = max(po, maximum(pos; init=0))
  np > 0 && max(po,1) > max(mo,1) && error("Invalid parameters maximum order: po > mo")
  d = Descriptor(mad_desc_newvpo(Cint(nv), UInt8(mo), Cint(np), UInt8(po), UInt8(po), UInt8(mo),
                                 convert(Vector{Cuchar}, no)))
  GTPSA.desc_current = d
  return d
end
