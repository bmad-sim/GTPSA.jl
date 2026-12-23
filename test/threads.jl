# Descriptors created and used in several threads at once (run in a process of its own: a data race may end it).
# julia -t 8 threads.jl
using GTPSA
orders = [(nv, vo, np) for nv in 1:6 for vo in 1:5 for np in 0:3]
results = Vector{Float64}(undef, length(orders))
Threads.@threads for i in eachindex(orders)
  nv, vo, np = orders[i]
  d = np == 0 ? Descriptor(nv, vo) : Descriptor(nv, vo; np)
  t = 0.5 + sum(k*mono(d, k) for k in 1:nv+np)
  results[i] = scalar(sin(t)^2 + cos(t)^2) + GTPSA.normTPS(sin(t)^2 + cos(t)^2 - 1)
end
all(≈(1), results) || error("wrong results")
