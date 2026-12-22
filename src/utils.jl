getdesc(t::TPS{Dynamic}) = Descriptor(t.d)
numvars(t::TPS{Dynamic}) = unsafe_load(t.d).nv
numprms(t::TPS{Dynamic}) = unsafe_load(t.d).np
numnn(t::TPS{Dynamic}) = unsafe_load(t.d).nn

getdesc(t::TempTPS{<:Number,Dynamic}) = Descriptor(t.p.d)

getdesc(::TPS{D}) where {D} = D
numvars(::TPS{D}) where {D} = unsafe_load(D.desc).nv
numprms(::TPS{D}) where {D} = unsafe_load(D.desc).np
numnn(::TPS{D}) where {D} = unsafe_load(D.desc).nn

getdesc(::TempTPS{T,D}) where {T,D} = D

getdesc(d::Descriptor) = d
numvars(d::Descriptor) = unsafe_load(d.desc).nv
numprms(d::Descriptor) = unsafe_load(d.desc).np
numnn(d::Descriptor) = unsafe_load(d.desc).nn

getdesc(n::Nothing) = current_descriptor()

"""
    varsord(d::Descriptor)
    varsord(t::TPS)

Returns the truncation order of the variables part of a monomial (`vo` of `Descriptor`).
"""
varsord(d) = Int(unsafe_load(getdesc(d).desc).vo)

"""
    prmsord(d::Descriptor)
    prmsord(t::TPS)

Returns the truncation order of the parameters part of a monomial (`po` of `Descriptor`).
"""
prmsord(d) = Int(unsafe_load(getdesc(d).desc).po)

"""
    totalord(d::Descriptor)
    totalord(t::TPS)

Returns the truncation order of the monomials (`to` of `Descriptor`): the highest total order.
"""
totalord(d) = Int(unsafe_load(getdesc(d).desc).mo) # (the C field mo is the total order)

numvars(n::Nothing) = unsafe_load(current_descriptor().desc).nv
numprms(n::Nothing) = unsafe_load(current_descriptor().desc).np
numnn(n::Nothing) = unsafe_load(current_descriptor().desc).nn
