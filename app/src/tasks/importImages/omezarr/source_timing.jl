# Frame interval from the SOURCE, for a store that arrives with none (Imaris: Bio-Formats hands over no
# timing). Tiers below the store's own value, measured before nominal: the source file's measured
# stamps (`_recover_ims_time_increment!`), then an interval its publisher MEASURED and declared at
# registration (`_apply_declared_time_increment!`, Immunemap timestamps — import only), then the file's
# nominal step (OIR/LSM settings: what was requested), then a declared frame rate. A nominal file step
# is recorded as `TimeIncrementNominal`. `_fill_source_time_increment!` is the one entry point, shared
# by import and the resync repair path.

"""
    _fill_source_time_increment!(zarr_meta, img_meta, src_path, run_dir; on_log) -> Bool

Fill `TimeIncrement` for a timelapse whose store has none: the source file's measured interval, else
a declared MEASURED one (`_declared_measured`), else the file's nominal step, else a declared frame
rate — unless the file's timestamps exist and are irregular, in which case there is no single interval
and none is invented. A no-op for a single timepoint or a store that already has one. `recover` is the
file tier, injectable so the decision is tested without a real `.ims`; it reports a nominal value
through `nominal` (and stamps `TimeIncrementNominal`), which a measured declaration then replaces — or,
when the declared timestamps have no steady interval, keeps with every timepoint marked irregular.

`declared = false` on the resync path: a declared interval applied at import was written into the
store (`sync_zarr_calibration!`), so resync reads it back from there. Resync must not apply one fresh:
by then the download is usually deleted, so an irregular file can no longer veto it.
"""
function _fill_source_time_increment!(zarr_meta::Dict{String,Any}, img_meta::AbstractDict,
                                      src_path::AbstractString, run_dir::AbstractString;
                                      on_log::Function = _ -> nothing,
                                      recover::Function = _recover_ims_time_increment!,
                                      declared::Bool = true)::Bool
    needs() = get(zarr_meta, "SizeT", 1) > 1 && get(zarr_meta, "TimeIncrement", 0.0) == 0.0
    needs() || return false
    irregular, nominal = Ref(false), Ref(false)
    if !isempty(src_path) && recover(zarr_meta, src_path, run_dir; on_log, irregular, nominal)
        # Measured stamps with no steady part contradict any single interval: keep the requested step, but
        # mark every timepoint as deviating from it, so the calibration QC warns. Resync too: the file is here.
        if nominal[] && _declared_irregular_throughout(img_meta)
            zarr_meta["TimeIncrementIrregular"] =
                _irregular_marker(Dict("irregularFrames" => [[0, zarr_meta["SizeT"] - 1]]))
            on_log("[WARN] Frame interval irregular throughout: the nominal $(zarr_meta["TimeIncrement"]) s is " *
                   "kept, but the measured timestamps have no steady interval")
            return true
        end
        # A nominal file step (what was requested) yields to an interval measured from timestamps —
        # unless the two agree within what the stamps can resolve, when the step is the finer number.
        (nominal[] && declared && _declared_measured(img_meta)) || return true
        if _declared_agrees(img_meta, zarr_meta["TimeIncrement"], zarr_meta["SizeT"])
            on_log("[INFO] Nominal frame interval kept: the measured declared one agrees within its stamps' resolution")
            # the measurement still says which frames deviate from it (a pause): flag them
            irr = _irregular_marker(get(img_meta["declaredTimeIncrement"], "irregular", nothing))
            isnothing(irr) || (zarr_meta["TimeIncrementIrregular"] = irr; on_log(_irregular_interval_log(irr)))
            return true
        end
        kept = copy(zarr_meta)
        foreach(k -> delete!(zarr_meta, k), TIME_META_KEYS)
        _apply_declared_time_increment!(zarr_meta, img_meta; on_log) &&
            (on_log("[INFO] Nominal frame interval in the file set aside for the measured declared one"); return true)
        merge!(zarr_meta, kept)                  # the declaration had no usable value: keep the nominal step
        return true
    end
    if irregular[]
        haskey(img_meta, "declaredTimeIncrement") && !_declared_irregular_throughout(img_meta) &&
            on_log("[WARN] Declared frame interval not applied: the file's own timestamps are irregular")
        return false
    end
    declared && _apply_declared_time_increment!(zarr_meta, img_meta; on_log)
end

"""
    _irregular_marker(timing) -> Union{Dict{String,Any},Nothing}

The `TimeIncrementIrregular` marker — `{"frames": [[first, last], …], "steadyFrames": [first, last],
"spread"}`, 0-based — from a `gap_timing`-shaped result read off an irregular series' steady part
(`steadyFrames`, `irregularFrames`, `spread`; String or Symbol keys): the Imaris runner's JSON
(`ims_meta.gap_timing`), the OME `DeltaT` reader (`_gap_timing`), an Immunemap declaration's
`irregular`. An empty `steadyFrames` = no steady part. The one builder of the shape the calibration QC (`metadata.frame_interval_irregular`),
the T-crop re-index (`crop_irregular_frames`) and the metadata dialog's clear read. `nothing` when it
carries no deviating frames (a uniform series). Pure.
"""
function _irregular_marker(timing)::Union{Dict{String,Any},Nothing}
    timing isa AbstractDict || return nothing
    g(k) = get(timing, k, get(timing, Symbol(k), nothing))
    frames = g("irregularFrames")
    (frames isa AbstractVector && !isempty(frames)) || return nothing
    irr = Dict{String,Any}("frames" => [collect(Int, r) for r in frames],
                           "steadyFrames" => collect(Int, something(g("steadyFrames"), Int[])))
    spread = g("spread")
    spread isa Real && (irr["spread"] = Float64(spread))
    irr
end

"""The import log line for a `TimeIncrementIrregular` marker: which timepoints the interval was taken
from and which deviate."""
_irregular_interval_log(irr::AbstractDict) =
    "[WARN] Frame interval irregular: taken from the steady timepoints " *
    "$(_frame_ranges_text([irr["steadyFrames"]])); timepoints $(_frame_ranges_text(irr["frames"])) deviate"

"""
    _recover_ims_time_increment!(zarr_meta, src_path, run_dir; on_log, irregular, nominal) -> Bool

Fill `TimeIncrement`/`TimeIncrementUnit` from an Imaris `.ims` SOURCE when the converted store has
none. Returns whether it filled anything. A NOMINAL value (the vendor's requested step, not measured)
sets `nominal[]` and records its source as `TimeIncrementNominal`, so the image says the interval was
requested rather than measured.

Bio-Formats' `ImarisHDFReader` reports no `TimeIncrement` and no per-plane `DeltaT` at all — it loads
the file's timing into the unstructured original-metadata table (what ImageJ's "Show Info" prints)
and never promotes it into the OME model. So bioformats2raw writes a store with no interval, and
`_delta_t_fallback` above has nothing to scrape: the number is in the source file and only reachable
by reading it directly. Same shape as the ImageJ Z-spacing fix in the task below, and for the same
reason — a source-specific calibration recovery Bio-Formats doesn't hand us.

Only ever ADDS a value: if the store already carried an interval, that is what bioformats2raw
actually found and it wins. An irregular series yields its steady part's interval, recorded with the
deviating frames as `TimeIncrementIrregular` (`{"frames": [[first, last], …], "steadyFrames": [first,
last], "spread"}`, 0-based) for the calibration QC; one with no steady part yields nothing — logged,
because "no interval" and "an interval we declined to guess" are different answers and only the second
is worth acting on.
"""
function _recover_ims_time_increment!(zarr_meta::Dict{String,Any}, src_path::AbstractString,
                                      run_dir::AbstractString;
                                      on_log::Function = _ -> nothing,
                                      irregular::Ref{Bool} = Ref(false),
                                      nominal::Ref{Bool} = Ref(false))::Bool
    endswith(lowercase(src_path), ".ims") || return false
    isfile(src_path) || return false

    result_file = joinpath(run_dir, "read_ims_time_interval.$(string(rand(UInt32); base = 16)).result.json")
    try
        ok = run_py("tasks/importImages/read_ims_time_interval_run.py",
                    (; imPath = src_path, resultPath = result_file), run_dir; on_log = on_log)
        (ok && isfile(result_file)) || return false
        res = JSON3.read(read(result_file, String))
        if haskey(res, :TimeIncrement)
            zarr_meta["TimeIncrement"] = Float64(res[:TimeIncrement])
            # The runner returns SECONDS and no unit, on purpose: ccid/NGFF spell it `second` and
            # OME-XML spells it `s`, so the unit belongs to whoever stores the value. Stamped here
            # exactly as the `_delta_t_fallback` path does; `sync_zarr_calibration!` converts at the
            # OME-XML boundary (enforced by `test_ome_unit_symbols.py`).
            zarr_meta["TimeIncrementUnit"] = "second"
            nominal[] = get(res, :nominal, false) === true
            nominal[] && (zarr_meta["TimeIncrementNominal"] = "Imaris source $(get(res, :source, "?"))")
            on_log("[INFO] Frame interval $(zarr_meta["TimeIncrement"]) s recovered from the Imaris " *
                   "source ($(get(res, :source, "?"))$(nominal[] ? ", nominal" : ""))")
            # Irregular, so the interval is its steady part's (`ims_meta.steady_interval`): record
            # which frames deviate — the calibration QC flags it (`metadata.frame_interval_irregular`).
            if get(res, :uniform, nothing) === false
                irr = _irregular_marker(res)
                if !isnothing(irr)
                    zarr_meta["TimeIncrementIrregular"] = irr
                    on_log(_irregular_interval_log(irr))
                end
            end
            return true
        end
        # Measured but with no steady part (random gaps, two rates): the file's own answer is "no
        # single interval", which a declared one must not then override.
        irregular[] = get(res, :uniform, nothing) === false
        on_log("[WARN] No frame interval in the Imaris source: $(get(res, :reason, "unknown"))")
    catch e
        @warn "Could not read Imaris time interval" src_path exception = e
    finally
        rm(result_file; force = true)
    end
    false
end
