# Motility snapshot: every motility output on two planted track tables, compared against the values
# committed in app/test/golden/motility_snapshot.json (inputs and generator in
# app/test/golden/motility_snapshot.jl). docs/todo/MOTILITY_REWRITE_PLAN.md, Decision 2.
#
# Tolerance: `isapprox(rtol = 1e-9, atol = 1e-6)`, except angles (any key naming an angle), which get
# `atol = 1e-4` degrees. A truly zero angle computed through `acos` near 1 comes out at ~1e-6° under a
# different but correct order of operations. `nothing` in the JSON is NaN.

include(joinpath(@__DIR__, "..", "golden", "motility_snapshot.jl"))

_snap_is_angle(path) = any(p -> occursin("angle", lowercase(p)) || p == "Angle", path)

function _snap_compare(exp, got, path::Vector{String}, bad::Vector{String})
    where_ = join(path, ".")
    if exp isa AbstractDict
        got isa AbstractDict || return push!(bad, "$where_: expected a dict")
        ek = Set(String(k) for k in keys(exp)); gk = Set(String(k) for k in keys(got))
        ek == gk || return push!(bad, "$where_: keys $(sort(collect(symdiff(ek, gk))))")
        for k in ek
            _snap_compare(exp[Symbol(k)], got[k], vcat(path, k), bad)
        end
    elseif exp isa AbstractVector
        (got isa AbstractVector && length(got) == length(exp)) ||
            return push!(bad, "$where_: length $(length(exp)) vs $(got isa AbstractVector ? length(got) : got)")
        for i in eachindex(exp)
            _snap_compare(exp[i], got[i], vcat(path, string(i)), bad)
        end
    elseif exp === nothing
        (got === nothing || (got isa Real && isnan(got))) || push!(bad, "$where_: expected NaN, got $got")
    elseif exp isa Bool
        got == exp || push!(bad, "$where_: $exp vs $got")
    elseif exp isa Real
        got isa Real && !isnan(got) || return push!(bad, "$where_: expected $exp, got $got")
        atol = _snap_is_angle(path) ? 1e-4 : 1e-6
        isapprox(Float64(got), Float64(exp); rtol = 1e-9, atol = atol) ||
            push!(bad, "$where_: expected $exp, got $got")
    else
        got == exp || push!(bad, "$where_: $exp vs $got")
    end
    bad
end

@testset "motility snapshot — $name" for name in ("lanes2d", "walks3d")
    snap = JSON3.read(read(MOTILITY_SNAPSHOT_PATH, String))[Symbol(name)]
    rows = [Float64.(r) for r in snap.rows]
    got = motility_snapshot_outputs(rows, Int(snap.dims))
    bad = _snap_compare(snap.outputs, got, String[], String[])
    isempty(bad) || @info "motility snapshot $name mismatches" first(bad, 20)
    @test isempty(bad)
end

@testset "motility snapshot — tracking.track_measures on a real movie" begin
    # The task end to end (loader, 2D collapse, per-cell assignment, per-track aggregates, windows) on
    # the committed real two-photon movie; inputs never change, so the outputs must not either.
    snap = JSON3.read(read(MOTILITY_TASK_SNAPSHOT_PATH, String))
    fx = fixture_for(:cells, :tracked, :real)
    # fails if the registry now hands back a different movie than the one the snapshot was taken on
    @test fx.uid == String(snap.fixture) && fx.value_name == String(snap.valueName)
    if fx.uid == String(snap.fixture)
        got = motility_task_outputs(joinpath(fx.dir, "labelProps"), fx.value_name)
        bad = _snap_compare(snap.runs, got, String[], String[])
        isempty(bad) || @info "motility task snapshot mismatches" first(bad, 20)
        @test isempty(bad)
    end
end
