# RESULT-REVIEW: result-c0f7690a
# ── The set gating falls back to, for a table with no `_active`, stays the image's first set ──────────
#
# Legacy or imported images can carry `label_props` without an `_active` pointer. Gating (`_active_vn`,
# api/src/gating_api.jl) has always opened those on the first set of the LOADED image's map
# (`img.label_props`, a `Dict` in hash order). `label_props_active_name` is that rule; a sorted or
# `default`-first rule would move the user's gates to another segmentation's cells.

@testset "label_props fallback: the loaded image's first set, as gating always opened it" begin
    d = Dict{String,Union{String,Dict{String,Any}}}("nuc" => "nuc.h5ad", "cyto" => "cyto.h5ad")   # CciaImage.label_props
    @test label_props_active_name(d) == first([k for k in keys(d)])
    d2 = Dict{String,Union{String,Dict{String,Any}}}("nuc" => "a", "default" => "b")
    @test label_props_active_name(d2) == first([k for k in keys(d2)])
end
