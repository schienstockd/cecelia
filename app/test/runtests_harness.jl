# ── Downstream harness — its own entry point and CI job ───────────────────────────────────────────────
#
# Planted tracks and cells with a known answer, entering through the track-import plugin on an image
# record with no pixels, through the downstream tasks: planted effects, planted nulls, invariances
# (docs/todo/SYNTHETIC_AUDIT_VERDICT.md section 11). Apart from runtests.jl because it runs ~100 real
# tasks and took about a quarter of that suite's wall time; in CI the two run side by side.
#
# Run from the app/ directory:  julia -O0 --project test/runtests_harness.jl   (or `pixi run test-harness`)

using Cecelia
using Test
using JSON3
import DataFrames: DataFrame, nrow

include(joinpath(@__DIR__, "hermetic_config.jl"))

init_cecelia!()

@testset verbose=true "Cecelia downstream harness" begin
    # track measures first: it includes the plant and fixture helpers the other phases use
    for phase in ("track_measures", "behaviour", "phenotypes", "groups", "structure", "interactions", "bouts", "contact_events", "partners")
        include(joinpath(@__DIR__, "suite", "harness_$phase.jl"))
    end
end
