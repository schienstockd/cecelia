# RESULT-REVIEW: result-4a8f9c78
# A registration of one denoised and one raw cycle is not processed like one whose cycles were all
# denoised: `claim_preprocessing` must tell them apart, and the claim check must say they differ.
# Uses `_cc_set` / `_cc_find` from claim_checks.jl (included before this file).

@testset "claim checks: a registration with a raw cycle differs from an all-denoised one" begin
    proj = create_project!(name = "claim-cycles-$(rand(1000:9999))")
    try
        s = add_set!(proj; name = "s")
        denoise, smooth = "cleanupImages.denoise", "cleanupImages.smooth"
        log!(img, fn, vn, h, p = Dict{String,Any}()) =
            append_run_log!(img, fn, vn, "done", merge(Dict{String,Any}("k" => 1), p); at = "2026-01-01T$(lpad(h, 2, '0')):00:00")
        # a cycle: an image copied from `vn` of one that was denoised, then smoothed
        function cycle(vn)
            o = add_image!(s; name = "o")
            log!(o, denoise, "default", 1); log!(o, smooth, "denoised", 2); log!(o, "editImages.copyImage", vn, 3)
            add_image!(s; name = "c", meta = Dict{String,Any}("copy_source_uid" => o.uid, "copy_source_value_name" => vn))
        end
        function registered(vns...)
            img = add_image!(s; name = "r", meta = Dict{String,Any}("register_source_uids" => [cycle(v).uid for v in vns]))
            log!(img, "segment.cellposeMeasure", "default", 10, Dict{String,Any}("outputValueName" => "B"))
            mkpath(Cecelia.img_label_props_dir(img)); write(Cecelia.img_label_props_path(img, "B"), "")
            img
        end
        steps(img) = (r = Cecelia.claim_preprocessing(img, ["default"]); @test isempty(r.unrecorded); r.steps)
        both, mixed = registered("denoised", "denoised"), registered("denoised", "default")
        @test steps(both) == [denoise]
        @test steps(mixed) == ["$denoise (cycle 1)"]
        @test steps(registered("default", "default")) == String[]
        # …also when the raw one comes first, and when a cycle lacks only one of the steps
        @test steps(registered("default", "denoised", "denoised")) == ["$denoise (cycles 2, 3)"]
        @test steps(registered("smoothed", "denoised")) == ["$denoise (cycle 1)", "$smooth (cycle 1)", "$denoise (cycle 2)"]
        @test steps(registered("smoothed", "smoothed")) == [denoise, smooth]

        differs(imgs) = [f["detail"]["evidence"]["variable"] for f in
            _cc_find(claim_checks(ClaimScope(_cc_set(imgs), ["B/qc"], "mean_intensity_1")), "claim.differs_across_images")]
        @test "preprocessing" in differs([both, mixed])
        @test isempty(differs([both, registered("denoised", "denoised")]))
        @test isempty(differs([mixed, registered("denoised", "default")]))
    finally
        rm(proj.root; recursive = true)
    end
end
