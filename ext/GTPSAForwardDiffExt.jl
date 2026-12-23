module GTPSAForwardDiffExt
# A TPS64 with a Dual number of ForwardDiff is a Dual whose value and partials are TPS64s (a TPS 
# cannot hold Duals): the methods of ForwardDiff apply, the TPS64 being a Real for them. These 
# methods resolve the ambiguities between those of GTPSA for TPS64 and those of ForwardDiff for
# Dual with a Real.
using GTPSA: TPS64
using ForwardDiff: Dual

for f in (:+, :-, :*, :/, :^, :<, :<=, :(==), :isequal, :isless, :atan)
  @eval begin
    Base.$f(x::Dual, y::TPS64) = invoke(Base.$f, Tuple{Dual,Real}, x, y)
    Base.$f(x::TPS64, y::Dual) = invoke(Base.$f, Tuple{Real,Dual}, x, y)
  end
end

Base.hypot(x::TPS64, y::Dual) = invoke(hypot, Tuple{Real,Dual}, x, y)
for R in (:AbstractFloat, :Integer, :Irrational, :Rational, :Real, :Dual)
  @eval Base.hypot(x::TPS64, y::Dual, z::$R) = invoke(hypot, Tuple{Real,Dual,$R}, x, y, z)
  R == :Dual ||
    @eval Base.hypot(x::TPS64, y::$R, z::Dual) = invoke(hypot, Tuple{Real,$R,Dual}, x, y, z)
end
Base.hypot(x::TPS64, y::Dual{T}, z::Dual{T}) where {T} = 
  invoke(hypot, Tuple{Real,Dual{T},Dual{T}}, x, y, z)

Base.promote_rule(::Type{TPS64{D}}, ::Type{Dual{T,V,N}}) where {D,T,V,N} = 
  Dual{T,promote_type(TPS64{D},V),N}

end
