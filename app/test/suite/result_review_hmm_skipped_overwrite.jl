# RESULT-REVIEW: result-9ed7adde
# RESULT-REVIEW: result-361e3c0a
# An image without the states or measures a re-run works on loses what an earlier run of that name wrote there:
# kept, it would be pooled with the new fit's codes. The log names the run that emptied it, not the earlier one.
using Random: seed!

@testset "a re-run an image has no values for empties its column, and is logged as its maker" begin
    fx = fixture_for(:cells, :movie, :tracked)
    vn = fx.value_name
    seed!()   # every testset starts at the same seed: its ids would repeat those of a project another one left
    proj = create_project!(name = "skipow-$(rand(1000:9999))")
    s = add_set!(proj; name = "s")
    a, b = map(("a", "b")) do name
        img = add_image!(s; name = name)
        img.meta["SizeT"] = 20
        mkpath(img_label_props_dir(img))
        cp(joinpath(fx.dir, "labelProps", "$vn.h5ad"), joinpath(img_label_props_dir(img), "$vn.h5ad"))
        img.label_props[vn] = "$vn.h5ad"; img.label_props["_active"] = vn
        save!(img)
        img
    end
    save!(s); save!(proj)
    state(x) = "live.cell.hmm.state.$x"
    function fit!(img, x)      # planted states: every cell has one
        props = img_label_props_path(img, vn)
        ids = (label_props(props) |> select_cols(["track_id"]) |> as_df).label
        label_props(props) |> add_obs(DataFrame("label" => ids, state(x) => Float64.(1 .+ ids .% 2))) |> save!
    end
    transitions(img) = (label_props(img_label_props_path(img, vn)) |>
        select_cols(["live.cell.hmm.transitions.default"]) |> as_df)[!, 2]
    n_set(img) = count(v -> !ismissing(v) && !isempty(string(v)), transitions(img))
    run!(states) = run_task(Cecelia.HmmTransitions(), CciaImage[a, b], Dict{String,Any}(
        "pops" => ["$vn/_tracked"], "hmmStates" => state.(states), "colName" => "default"); on_log = _ -> nothing)
    fit!(a, "a"); fit!(b, "a"); fit!(a, "b")
    @test run!(["a"]) !== nothing
    @test n_set(b) > 0
    @test run!(["a", "b"]) !== nothing
    @test String(last(read_run_log(a))["status"]) == "done"
    e = last(read_run_log(b))
    @test String(e["status"]) == "done" && collect(String, e["params"]["hmmStates"]) == state.(["a", "b"])
    @test n_set(b) == 0
    @test n_set(a) > 0 && any(occursin(".", string(v)) for v in transitions(a) if !ismissing(v))   # a: both models

    # states on a measure `b` lacks, over a set fitted on speed before: no old code is left to pool
    speed_of(img) = label_props(img_label_props_path(img, vn)) |> select_cols(["live.cell.speed"]) |> as_df
    fit_states!(measure) = run_task(Cecelia.HmmStates(), CciaImage[a, b], Dict{String,Any}("pops" => ["$vn/_tracked"],
        "modelMeasurements" => [measure], "numStates" => 2, "colName" => "re"); on_log = _ -> nothing)
    codes(img) = filter(isfinite, Float64.(coalesce.((label_props(img_label_props_path(img, vn)) |>
        select_cols([state("re")]) |> as_df)[!, 2], NaN)))
    record(img) = Cecelia.hmm_fit_entry(img_label_props_path(img, vn), "re")
    @test fit_states!("live.cell.speed") !== nothing
    @test !isempty(codes(b)) && Set(record(b)["partOf"]) == Set([a.uid, b.uid])
    sp = speed_of(a)
    label_props(img_label_props_path(a, vn)) |>
        add_obs(DataFrame("label" => sp.label, "live.cell.window.speed" => 100 .- sp[!, 2])) |> save!
    @test fit_states!("live.cell.window.speed") !== nothing
    @test !isempty(codes(a)) && record(a)["partOf"] == [a.uid]
    @test isempty(codes(b)) && record(b) === nothing
    @test run!(["re"]) !== nothing
    @test n_set(a) > 0 && n_set(b) == 0

    # two segmentations of one image, one without the measure: only the fitted one has a record
    props, other = img_label_props_path(a, vn), joinpath(img_label_props_dir(a), "other.h5ad")
    cp(props, other)
    label_props(other) |> drop_obs(["live.cell.speed"]) |> save!
    a.label_props["other"] = "other.h5ad"; save!(a)
    Cecelia.put_props_sidecar_entry!(Cecelia.hmm_fit_path(other), "two", Dict("numStates" => 9))
    @test run_task(Cecelia.HmmStates(), CciaImage[a], Dict{String,Any}("pops" => ["$vn/_tracked", "other/_tracked"],
        "modelMeasurements" => ["live.cell.speed"], "numStates" => 2, "colName" => "two"); on_log = _ -> nothing) !== nothing
    decoded(p) = count(isfinite, Float64.(coalesce.((label_props(p) |> select_cols([state("two")]) |> as_df)[!, 2], NaN)))
    @test decoded(props) > 0 && Cecelia.hmm_fit_entry(props, "two")["partOf"] == [a.uid]
    @test decoded(other) == 0 && Cecelia.hmm_fit_entry(other, "two") === nothing
    rm(proj.root; recursive = true)
end
