# RESULT-REVIEW: result-6b91e90c
# Measuring an image made from one that is gone, with no brightness factor on record: nothing can say whether
# smoothing scaled it, so measuring must warn rather than pass it.

@testset "no factor on record and a source that is gone: measuring warns" begin
    proj = create_project!(name = "gain-gone-$(rand(1000:9999))")
    try
        s = add_set!(proj; name = "s")
        from(src) = add_image!(s; name = "crop", meta = Dict{String,Any}("crop_source_uid" => src, "crop_source_value_name" => "smoothed"))
        findings(img) = Cecelia.smooth_gain_findings(img, "default", mktempdir())      # a store without a record
        @test only(findings(from("gone00")))["code"] == "measure.smooth_gain_unknown"
        # how it was made is on record, without smoothing: nothing to warn about
        src = add_image!(s; name = "src")
        append_run_log!(src, "cleanupImages.denoise", "default", "done", Dict{String,Any}("k" => 1))
        img = add_image!(s; name = "crop", meta = Dict{String,Any}("crop_source_uid" => src.uid, "crop_source_value_name" => "denoised"))
        @test isempty(findings(img))
        @test isempty(findings(src))
    finally
        rm(proj.root; recursive = true)
    end
end
