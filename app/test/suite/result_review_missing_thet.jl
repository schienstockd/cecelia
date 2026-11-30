# RESULT-REVIEW: result-83eb2647
#
# An OME-XML whose `TheZ="0"` plane for one timepoint carries no `DeltaT`: the DeltaT reader built its
# gaps over the stamped planes only, so the gap across the missing stamp read as a 60 s slowdown and
# every flagged frame after it came out one too low — a real slowdown between TheT 15 and 16 was
# reported at 14–15, plus a spurious 9–10, driving the QC finding and the T-crop re-index. Gaps are now
# per frame and the flagged ranges are TheT numbers.
@testset "RESULT-REVIEW result-83eb2647: an unstamped timepoint does not shift the flagged frames" begin
    mktempdir() do d
        secs = Dict(t => 30.0 * t + (t >= 16 ? 60.0 : 0.0) for t in 0:20)   # 15→16 took 90 s
        delete!(secs, 10)                                                    # TheT=10 unstamped
        mkpath(joinpath(d, "OME"))
        write(joinpath(d, "OME", "METADATA.ome.xml"), "<OME><Image><Pixels>" *
              join("<Plane TheZ=\"0\" TheT=\"$t\" DeltaT=\"$s\" DeltaTUnit=\"s\"/>" for (t, s) in sort(collect(secs))) *
              "</Pixels></Image></OME>")
        irr = Ref{Any}(nothing)
        @test Cecelia._delta_t_fallback(d; irregular = irr) == 30.0
        @test irr[]["frames"] == [[15, 16]]
    end
    # every timepoint stamped, one missing, otherwise steady: uniform per frame, nothing flagged
    mktempdir() do d
        mkpath(joinpath(d, "OME"))
        write(joinpath(d, "OME", "METADATA.ome.xml"), "<OME><Image><Pixels>" *
              join("<Plane TheZ=\"0\" TheT=\"$t\" DeltaT=\"$(30.0t)\" DeltaTUnit=\"s\"/>" for t in 0:20 if t != 10) *
              "</Pixels></Image></OME>")
        irr = Ref{Any}(nothing)
        @test Cecelia._delta_t_fallback(d; irregular = irr) == 30.0
        @test irr[] === nothing
    end
end
