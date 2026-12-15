# Stack of temporary TPSs of one number type
mutable struct TempStack
  t::Vector{Ptr{Cvoid}}  # Pointers to the TPSs
  tps::Vector{Any}       # The TPSs (keeps them from being garbage collected)
  n::Int                 # Number of TPSs in use
end

# Temporaries of one task for one Descriptor
struct TempPool
  d::Ptr{Desc}
  task::Task
  r::TempStack           # TPS64s
  c::TempStack           # ComplexTPS64s
end

# The temporaries of the current task for the Descriptor d (a task usually uses one or two
# Descriptors, so a Vector is faster than a Dict). The last one found on each thread is cached:
# a task can only change thread at a yield, so the entry of a thread is only used by the task
# running on it, and it is checked to belong to that task.
const TEMP_POOL_CACHE = Vector{Union{TempPool,Nothing}}()
__init__() = append!(TEMP_POOL_CACHE, fill(nothing, Threads.maxthreadid()))

function temp_pool(d::Ptr{Desc})
  tid = Threads.threadid()
  task = current_task()
  if tid <= length(TEMP_POOL_CACHE)
    p = @inbounds TEMP_POOL_CACHE[tid]
    !isnothing(p) && p.task === task && p.d == d && return p
  end
  p = task_temp_pool(d, task)
  tid <= length(TEMP_POOL_CACHE) && (@inbounds TEMP_POOL_CACHE[tid] = p)
  return p
end

function task_temp_pool(d::Ptr{Desc}, task::Task)
  pools = get!(Vector{TempPool}, task_local_storage(), :GTPSA_temps)::Vector{TempPool}
  for p in pools
    p.d == d && return p
  end
  p = TempPool(d, task, TempStack(Ptr{Cvoid}[], Any[], 0), TempStack(Ptr{Cvoid}[], Any[], 0))
  push!(pools, p)
  return p
end

"""
    struct TempTPS{T<:Union{Float64,ComplexF64},D}

This is for internal use only. `TempTPS` is a temporary `TPS`, taken from a stack of 
temporaries of the current task. When using the `@FastGTPSA` macro, all temporaries generated 
will be used from this stack, which grows as needed. "Constructors" of this type simply take 
a temporary from the stack, and "Destructors" (which must be manually called because this is 
immutable) release it.

### Fields
- `t::Ptr{Cvoid}`  -- Pointer to the `TPS` in the stack
- `p::TempPool`    -- The temporaries of the current task for the `Descriptor`
"""
struct TempTPS{T<:Union{Float64,ComplexF64},D}
  t::Ptr{Cvoid}
  p::TempPool

  function TempTPS{T,D}(in::Union{TPS{D},TempTPS{<:Number,D}}) where {T<:Union{Float64,ComplexF64},D}
    p = in isa TempTPS ? in.p : temp_pool(in.d)
    s = T == Float64 ? p.r : p.c
    s.n += 1
    if s.n > length(s.t)
      t = tpstype(T, Dynamic)(p.d, MAD_TPSA_DEFAULT)
      push!(s.tps, t)
      push!(s.t, pointer_from_objref(t))
    end
    return new{T,D}(@inbounds(s.t[s.n]), p)
  end

  TempTPS{T}(in::Union{TPS{D},TempTPS{<:Number,D}}) where {T<:Union{Float64,ComplexF64},D} = TempTPS{T,D}(in)
end

# --- "destructors" ---
# These release a temporary from the stack
function rel_temp!(t::TempTPS{T}) where {T}
  s = T == Float64 ? t.p.r : t.p.c
  # Make sure we release this actual temporary
  s.n > 0 && @inbounds(s.t[s.n]) == t.t || error("This should not have been reached! " *
    "Please submit an issue to GTPSA.jl with a minimal working example")
  s.n -= 1
  return
end

# --- temporary sanity checks/cleaners ---
# Clears all temporaries:
"""
    GTPSA.cleartemps!(d::Descriptor=GTPSA.desc_current)

Clears the stack of temporaries of the current task for the `Descriptor`. This is necessary 
to run if `GTPSA.checktemps(d::Descriptor=GTPSA.desc_current)` returns `false`; this occurs if 
an error is thrown during evaluation of an expression using `@FastGTPSA` or `@FastGTPSA!`, and 
the Julia session is not terminated.
"""
function cleartemps!(d::Descriptor=GTPSA.desc_current)
  d.desc == C_NULL && return
  p = temp_pool(d.desc)
  p.r.n = 0
  p.c.n = 0
  return
end

"""
    GTPSA.checktemps(d::Descriptor=GTPSA.desc_current)

Sanity check of the stack of temporaries of the current task for the `Descriptor`, used by 
`@FastGTPSA`. Returns `true` if everything is OK, else `false` in which case 
`GTPSA.cleartemps!(d::Descriptor=GTPSA.desc_current)` should be run. This may occur if an 
error is thrown during evaluation of an expression using `@FastGTPSA` or `@FastGTPSA!`.
"""
function checktemps(d::Descriptor=GTPSA.desc_current)
  d.desc == C_NULL && return false
  p = temp_pool(d.desc)
  return p.r.n == 0 && p.c.n == 0
end

# The TPS of this Ptr is kept from being garbage collected by its stack
Base.cconvert(::Type{Ref{TPS64}}, t::TempTPS{Float64,D}) where {D} = Ptr{TPS64{D}}(t.t)
Base.cconvert(::Type{Ref{ComplexTPS64}}, t::TempTPS{ComplexF64,D}) where {D} = Ptr{ComplexTPS64{D}}(t.t)

numtype(::Type{<:TempTPS{T}}) where {T} = T
numtype(::TempTPS{T}) where {T} = T

promote_rule(::Type{TempTPS{Float64,D}}, ::Type{T}) where {T<:Real,D} = TempTPS{Float64,D} 
promote_rule(::Type{TempTPS{Float64,D}}, ::Type{TempTPS{ComplexF64,D}}) where {D} = TempTPS{ComplexF64,D}
promote_rule(::Type{TempTPS{ComplexF64,D}}, ::Type{T}) where {T<:Number} where {D} = TempTPS{ComplexF64,D}
# (component-wise for a Union of number types, as for TPS)
promote_rule(::Type{TempTPS{Float64,D}}, ::Type{T}) where {T<:Number} where {D} =
  T isa Union ? promote_type(promote_type(TempTPS{Float64,D}, T.a), T.b) : TempTPS{ComplexF64,D}
promote_rule(::Type{T}, ::Type{TempTPS{Float64,D}}) where {T<:AbstractIrrational,D} = (T <: Real ? TempTPS{Float64,D} : TempTPS{ComplexF64,D})
promote_rule(::Type{T}, ::Type{TempTPS{ComplexF64,D}}) where {T<:AbstractIrrational,D} = TempTPS{ComplexF64,D}
promote_rule(::Type{T}, ::Type{TempTPS{Float64,D}}) where {T<:Rational,D} = (T <: Real ? TempTPS{Float64,D} : TempTPS{ComplexF64,D})
promote_rule(::Type{T}, ::Type{TempTPS{ComplexF64,D}}) where {T<:Rational,D} = TempTPS{ComplexF64,D}
promote_rule(::Type{TempTPS{Float64,D}}, ::Type{TPS64{D}}) where {D} = TempTPS{Float64,D}
promote_rule(::Type{TempTPS{Float64,D}}, ::Type{ComplexTPS64{D}}) where {D} = TempTPS{ComplexF64,D}
promote_rule(::Type{TempTPS{ComplexF64,D}}, ::Type{TPS64{D}}) where {D} = TempTPS{ComplexF64,D}
promote_rule(::Type{TempTPS{ComplexF64,D}}, ::Type{ComplexTPS64{D}}) where {D} = TempTPS{ComplexF64,D}

getmo(t::TempTPS) = unsafe_load(Base.unsafe_convert(Ptr{LowTempTPS}, t.t)).mo

# This struct just allows access to the fields of the temporaries
# because unsafe_load of mutable structs causes allocation in Julia
# instead of just reading the struct
struct LowTempTPS
  d::Ptr{Desc}                                            
  lo::UInt8                
  hi::UInt8     
  mo::UInt8  
  ao::UInt8
  uid::Cint            
  nam::NTuple{16,UInt8}  # NAMSZ = 16
  # End of compatibility
end