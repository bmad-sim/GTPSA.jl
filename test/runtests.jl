using Test, JET
using BenchmarkTools: @benchmark, BenchmarkTools
using SpecialFunctions
import ForwardDiff, ReverseDiff
using GTPSA
import GTPSA: Desc

BenchmarkTools.DEFAULT_PARAMETERS.gctrial = false
BenchmarkTools.DEFAULT_PARAMETERS.evals = 2
BenchmarkTools.DEFAULT_PARAMETERS.samples = 1

include("test_dynamic.jl")
include("test_static.jl")
include("fast_tpsa.jl")
@testset "The current Descriptor of a task" begin
  d1, d2 = Descriptor(2, 3), Descriptor(4, 2)
  @test GTPSA.desc_current == d2
  # Only in f, with all that uses the current one, nested, and also if f throws
  GTPSA.with_descriptor(d1) do
    @test GTPSA.getdesc(TPS64(1.0)) == d1 && GTPSA.getdesc(convert(ComplexTPS64, 2)) == d1 && length(vars()) == 2
    @test GTPSA.getdesc(mono(1)) == d1 && GTPSA.numvars(nothing) == 2 && GTPSA.checktemps()
    @test GTPSA.with_descriptor(() -> GTPSA.getdesc(TPS64()), d2) == d2
    # (a Descriptor made in f does not become the current one)
    @test Descriptor(5, 1) != d1 && GTPSA.getdesc(TPS64()) == d1 && GTPSA.desc_current == d2
    @test fetch(Threads.@spawn GTPSA.getdesc(TPS64())) == d1
  end
  @test_throws "in f" GTPSA.with_descriptor(() -> error("in f"), d1)
  @test GTPSA.getdesc(TPS64()) == d2
  @test GTPSA.with_descriptor(() -> (Descriptor(3, 1); GTPSA.getdesc(TPS64()))) == d2 && GTPSA.desc_current == d2
  # Tasks that take turns, each with its own
  f(d) = GTPSA.with_descriptor(() -> all(_ -> (yield(); GTPSA.getdesc(TPS64(1.0)) == d), 1:50), d)
  @test all(fetch.([Threads.@spawn f(d) for d in repeat([d1, d2], 4)]))
end

@testset "Descriptors in several threads" begin
  @test success(`$(Base.julia_cmd()) -t 4 --project=$(Base.active_project()) $(joinpath(@__DIR__, "threads.jl"))`)
end

@testset "Compare with MAD" begin
  include("compare_MAD.jl")
  expected_out = """mad_mono.h downloaded.
  Comparing mad_mono.h to mono.jl...
  mad_desc.h downloaded.
  Comparing mad_desc.h to desc.jl...
  mad_tpsa.h downloaded.
  Comparing mad_tpsa.h to rtpsa.jl...
  mad_tpsa_sincoshmq: Number of C variables different from number of Julia variables! Skipping variable check...
  mad_ctpsa.h downloaded.
  Comparing mad_ctpsa.h to ctpsa.jl...
  mad_ctpsa_sincoshmq: Number of C variables different from number of Julia variables! Skipping variable check...
  mad_ctpsa_cplx found in GTPSA.jl, but not MAD_TPSA!
  mad_ctpsa_cplx found in GTPSA.jl, but not MAD_TPSA!
  mad_ctpsa_cplx found in GTPSA.jl, but not MAD_TPSA!
  """
  # sincoshmq in the header file (which this compare script reads) does not have a space between 
  # tpsa_t* and "a", so it looks like tpsa_t*a, tpsa_t *b, ... which messes up the variable count. 
  # so everything is ok, perhaps the script can be modified to account for this in the future but 
  # for now let it go
  @test compare_MAD() == expected_out
end