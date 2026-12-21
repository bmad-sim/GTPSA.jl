# @FastGTPSA and @FastGTPSA! are TPSAInterface's @FastTPSA and @FastTPSA! (GTPSA 2): for GTPSA's 
# TPSs they use the temporaries of this directory (TempTPS, operators.jl), see tpsainterface.jl
"""
    @FastGTPSA

Alias of `@FastTPSA` (of TPSAInterface, exported by GTPSA).
"""
const var"@FastGTPSA" = var"@FastTPSA"

"""
    @FastGTPSA!

Alias of `@FastTPSA!` (of TPSAInterface, exported by GTPSA).
"""
const var"@FastGTPSA!" = var"@FastTPSA!"

# A temporary as a new TPS, and copied into the TPS t (for TPSAInterface's GTPSA backend)
function to_TPS(t1::TempTPS{T,D}) where {T,D}
  t = tpstype(t1)(t1.p.d, getmo(t1))
  copy!(t,t1)
  rel_temp!(t1)
  return t
end

function to_TPS!(t::TPS, t1, op!)
  if isnothing(op!)
    if t1 isa TPS || t1 isa TempTPS
      copy!(t,t1)
    else
      clear!(t)
      seti!(t, 0, 0, t1)
    end
  else
    (op!)(t,t,t1)
  end

  if t1 isa TempTPS
    rel_temp!(t1)
  end
  return t
end

# Fallback for non-TPS types
to_TPS(a) = a