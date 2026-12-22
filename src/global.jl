const MAD_TPSA::String = :("libgtpsa")
const MAD_TPSA_DEFAULT::Cuchar = 255
const MAD_TPSA_SAME::Cuchar = 254
const MAD_DESC_CURR::Ptr{Desc} = C_NULL

# Global non-constants (types MUST be specified)
desc_current::Descriptor = Descriptor(MAD_DESC_CURR)   # Current Descriptor
const DESC_SCOPED = ScopedValue{Union{Nothing,Descriptor}}(nothing) # That of with_descriptor, or nothing
show_eps::Float64 = 1e-14                              # Print epsilon (MAD-NG's default)

# The Descriptor of a TPS made without one
current_descriptor() = something(DESC_SCOPED[], GTPSA.desc_current)::Descriptor

"""
    GTPSA.with_descriptor(f, d::Descriptor=GTPSA.current_descriptor())

Calls `f()` with `d` as the current `Descriptor`, only for the task that calls it and the tasks that it 
starts, and returns what `f` returns. `Descriptor`s constructed in `f` do not become the current one, neither 
there nor afterwards. So several tasks can use different `Descriptor`s, also where numbers are converted to 
`TPS`s, which `GTPSA.desc_current`, one for all tasks, does not allow.

On Julia 1.10, `with_logger` in `f` ends this for the code it runs: `GTPSA.desc_current` is used there.
"""
with_descriptor(f, d::Descriptor=current_descriptor()) = with(f, DESC_SCOPED => d)
