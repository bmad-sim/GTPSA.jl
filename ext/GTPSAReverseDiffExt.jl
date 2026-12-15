module GTPSAReverseDiffExt
# A TPS64 with a TrackedReal of ReverseDiff is a TrackedReal whose value is a TPS64 (a TPS cannot
# hold TrackedReals): the methods of ReverseDiff apply, the TPS64 being a Real for them. These 
# methods resolve the ambiguities between those of GTPSA for TPS64 and those of ReverseDiff for
# TrackedReal with a Real.
using GTPSA: TPS64
using ReverseDiff: TrackedReal

for f in (:+, :-, :*, :/, :^, :<, :<=, :(==), :isequal, :isless, :atan)
  @eval begin
    Base.$f(x::TrackedReal, y::TPS64) = invoke(Base.$f, Tuple{TrackedReal,Real}, x, y)
    Base.$f(x::TPS64, y::TrackedReal) = invoke(Base.$f, Tuple{Real,TrackedReal}, x, y)
  end
end
Base.hypot(x::TPS64, y::TrackedReal) = invoke(hypot, Tuple{Real,TrackedReal}, x, y)

Base.promote_rule(::Type{TPS64{D}}, ::Type{TrackedReal{V,DV,O}}) where {D,V,DV,O} = 
  TrackedReal{promote_type(TPS64{D},V),DV,O}
Base.promote_rule(::Type{TPS64}, ::Type{TrackedReal{V,DV,O}}) where {V,DV,O} = 
  TrackedReal{promote_type(TPS64,V),DV,O}

end
