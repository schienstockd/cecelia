# RESULT-REVIEW: result-3d242248
# ── A Claude measure run moves neither reader of "which label set is active" ─────────────────────────
#
# With no `_active`, gating opens a table on its first set (`label_props_active_name`) while
# `resolve_value_name` answers a literal `default`. The pin a Claude run writes (`label_props_active_pin`)
# must leave both answers as they were; when the two already disagree, the run is refused instead.

const _LP = Dict{String,Union{String,Dict{String,Any}}}

# a name that iterates ahead of `default` in the loaded image's Dict type, and one that iterates after
function _lp_order(ahead::Bool)
    for i in 1:500
        k = "s$(i)"
        d = _LP(k => "a.h5ad", "default" => "b.h5ad")
        (first(versioned_keys(d)) == k) == ahead && return d
    end
    error("no such name in 500 tries")
end

@testset "label_props_active_pin keeps gating and resolve_value_name where they were" begin
    resolve(d) = string(get(d, VERSIONED_ACTIVE_KEY, VERSIONED_DEFAULT_VAL))   # resolve_value_name's rule
    # `default` iterates first: both readers already say `default`, so that is the pin
    d = _lp_order(false)
    pin, conflict = label_props_active_pin(d)
    @test !conflict && pin == "default" == label_props_active_name(d) == resolve(d)
    # another set iterates first: gating says it, resolve_value_name says `default` — refuse, pin nothing
    d = _lp_order(true)
    @test label_props_active_name(d) != resolve(d)
    @test label_props_active_pin(d) == ("", true)
    # no `default` set: resolve_value_name names a set that does not exist; gating's real set is pinned
    d = _LP("zzz" => "a", "nuc" => "b")
    @test label_props_active_pin(d) == (first(versioned_keys(d)), false)
    # an explicit, valid `_active` is the pin; an empty table pins nothing
    @test label_props_active_pin(_LP("a" => "x", "b" => "y", "_active" => "b")) == ("b", false)
    @test label_props_active_pin(_LP()) == ("", false)
end

@testset "a Claude measure run on a table whose readers disagree is refused before any work" begin
    mktempdir() do dir
        img, paths = _label_import_project(dir)
        k = first(versioned_keys(_lp_order(true)))
        lp = """{"$(k)": "a.h5ad", "default": "b.h5ad"}"""
        write(state_file(img), """{"uID": "impLab", "filepath": {"default": "ccidImage.ome.zarr", "_active": "default"},
            "label_props": $(lp)}""")
        logs = String[]
        res = Cecelia._run_task(Cecelia.MeasureLabels(), img,
            Dict{String,Any}("outputValueName" => "claudes", "_via" => "claude"); on_log = l -> push!(logs, l))
        @test res === nothing
        @test any(l -> occursin("Claude can't measure here", l), logs)
        @test !haskey(read_ccid_raw(state_file(img))["label_props"], "claudes")
        # the same case is caught before launch, so no segmentation runs first (gui_mode.py refuses it)
        mp = Dict{String,Any}("outputValueName" => "claudes")
        @test run_write_check("segment.measureLabels", [img], mp)["defaultUnclear"] == [img.uid]
        @test run_write_check("segment.importLabelsMeasure", [img],
                              merge(mp, Dict{String,Any}("labelsPath" => paths.basePath)))["defaultUnclear"] == [img.uid]
        @test !haskey(run_write_check("segment.importLabels", [img],
                              merge(mp, Dict{String,Any}("labelsPath" => paths.basePath))), "defaultUnclear")   # measures nothing
    end
end
