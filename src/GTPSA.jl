module GTPSA


import Base:  +,
              -,
              *,
              /,
              ^,
              ∘,
              inv,
              atan,
              hypot,
              abs   ,
              sqrt  ,
              exp   ,
              log   ,
              log10 ,
              sin   ,
              cos   ,
              tan   ,
              csc   ,
              sec   ,
              cot   ,
              sinc  ,
              sinh  ,
              cosh  ,
              tanh  ,
              csch  ,
              sech  ,
              coth  ,
              asin  ,
              acos  ,
              atan  ,
              acsc  ,
              asec  ,
              acot  ,
              asinh ,
              acosh ,
              atanh ,
              acsch ,
              asech ,
              acoth ,
              zero  ,
              zeros ,
              one   ,
              ones  ,
              real  ,
              imag  ,
              conj  ,
              angle ,
              complex,
              Complex,
              promote_rule,
              getindex,
              setindex!,
              ==,
              <,
              >,
              <=,
              >=,
              !=,
              isequal,
              isless,
              isinf,
              isnan,
              isfinite,
              isinteger,
              show,
              copy,
              copy!,
              lastindex,
              firstindex,
              rand,
              unsafe_convert,
              eps,
              floatmin,
              floatmax,
              signbit,
              delete!,
              deepcopy_internal,
              float,
              sincos,
              max,
              min,
              minmax,
              sign,
              deg2rad,
              rad2deg,
              muladd,
              clamp,
              isapprox,
              exp2,
              exp10,
              expm1,
              log2,
              log1p,
              cbrt,
              sinpi,
              cospi

import LinearAlgebra
import LinearAlgebra: norm
import TPSAInterface as TI
using TPSAInterface: @FastTPSA, @FastTPSA!
import SpecialFunctions: erf, erfc, erfi, erfcx

using GTPSA_jll, Printf

export  
  # Layer 2 structs + functions NOT in Base:
  Descriptor,
  TPS,
  TPS64,
  ComplexTPS64,
  unit  ,
  sincu,
  sinhc ,
  sinhcu,
  asinc ,
  asincu,
  asinhc,
  asinhcu,
  erf   ,
  erfc  ,
  erfcx ,
  erfi  ,
  wf,
  norm,
  polar,
  rect, 
  clear!,
  sinhcosh,
  sincosq,
  sinhcoshq,
  sincosmq,
  sinhcoshmq,
  divc,  

  # Monomials as TPS:
  vars,
  prms,
  mono,

  # Convenience getters:
  #gradient,
  #gradient!,
  #jacobian,
  #jacobian!,
  #jacobiant,
  #jacobiant!,
  #hessian,
  #hessian!,
  

  # Methods:
  complex!,
  compose, compose!,
  cycle!,
  evaluate, evaluate!,
  inv!,
  fgrad, fgrad!,
  integ, ∫, integ!, ∫!,
  deriv, ∂, deriv!, ∂!,
  getord, getord!,
  cutord, cutord!,
  clearord, clearord!,
  translate, translate!,
  par,
  scalar,
  setTPS!,
  numcoefs,
  numtype,
  normTPS,
  
  # Temporaries (TPSAInterface's macros, with GTPSA's temporaries; @FastGTPSA is an alias):
  @FastTPSA,
  @FastTPSA!,
  @FastGTPSA,
  @FastGTPSA!

include("low_level/mono.jl")      # All functions in mad_mono.c (monomial utility functions, unused by GTPSA.jl)
include("low_level/desc.jl")      # All functions in mad_desc.c (Descriptor functions)
include("descriptor.jl")          # Descriptor struct and constructors
include("tps.jl")                 # TPS struct definition/ctors and promotion rules/type operators
include("fastgtpsa/temptps.jl")   # TempTPS (temporaries of @FastTPSA for GTPSA) struct definition and promotion rules
include("low_level/rtpsa.jl")     # All functions in mad_tpsa.c  (TPS64 functions)
include("low_level/ctpsa.jl")     # All functions in mad_ctpsa.c (ComplexTPS64 functions)
include("low.jl")                 # Interface to low-level TPS operators (cycle!, getsm, ...)
include("utils.jl")               # Utility functions 
include("inplace_operators.jl")   # In place (!) operators defined for TPS and TempTPS
include("operators.jl")           # TPS math overloaded operators/functions 
include("fastgtpsa/fastgtpsa.jl") # @FastGTPSA (alias of TPSAInterface.@FastTPSA); to_TPS
include("fastgtpsa/operators.jl") # TempTPS special math operators/functions
include("global.jl")              # Global variables
include("getset.jl")              # Indexing/slicing TPS, par, convenience getters (gradient, jacobian, hessian)
include("ctors.jl")               # vars, prms, mono
include("show.jl")                # Output
include("methods.jl")             # Higher-level TPS functions (setTPS!, clear!, derivatives, integrals, evaluate, etc)
include("tpsainterface.jl")       # Methods of TPSAInterface: the interface, and @FastTPSA with the temporaries

"""
    GTPSA.GTPSAError(msg)

An error reported by the GTPSA C library, e.g. a domain error or invalid arguments.
"""
struct GTPSAError <: Exception
  msg::String
end
Base.showerror(io::IO, e::GTPSAError) = print(io, "GTPSAError: ", e.msg)

# Called by the C library instead of exiting: the exception unwinds the C frames. The message
# starts with the location in the C source ("/path/mad_tpsa_fun.c:276: "): keep the file name.
c_error(msg::Cstring) = throw(GTPSAError(replace(unsafe_string(msg), r"^[^ :]*/" => "")))

# A TPS created by the C library and returned to the caller (mad_tpsa_newd, ...) is not one of
# its temporaries, which are freed at an error (the C library registers both)
c_untrack(p::Ptr) = @ccall MAD_TPSA.mad_tmp_untrack(p::Ptr{Cvoid})::Cvoid

function __init__()
  append!(TEMP_POOL_CACHE, fill(nothing, Threads.maxthreadid()))
  unsafe_store!(cglobal((:mad_error_handler, MAD_TPSA), Ptr{Cvoid}),
                @cfunction(c_error, Cvoid, (Cstring,)))
end

end
