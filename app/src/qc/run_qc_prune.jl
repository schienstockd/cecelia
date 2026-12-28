# The QC of analysis runs whose columns are gone. Several run families bank QC per run under
# `{vn}.{run}` (cluster runs, HMM runs, named aggregate runs) and, before that, under the bare `vn`
# (written by whichever run finished last). A path that drops a family's columns — a delete, a
# re-measure, a re-track — prunes that family's QC with `prune_stale_run_qc!`, so the QC and cohort
# reports stop showing metrics for runs that no longer exist.
#
# What a family is, for the prune and for a rename (segmentation_qc.jl): a NamedTuple of
# `table_path(img, s)` (the table its columns are on), `live(cols, k)` (do `cols` carry run `k`) and
# `any_live(cols)` (any run the bare record could be about).

# Does segmentation `s`, whose table has `cols`, have a run of `family` that files under `stem`?
_run_qc_live(family, cols, stem::AbstractString, s::AbstractString)::Bool =
    stem == s ? family.any_live(cols) : family.live(cols, stem[ncodeunits(s)+2:end])

"""
    prune_stale_run_qc!(img, vn, funs, family; on_log) -> nothing

Remove the QC under task funs `funs` on segmentation `vn` that no longer has a run:

- each per-run `{vn}.{k}` record when `live(cols, k)` is false for `vn`'s table columns, and
- the legacy bare-`vn` record once `any_live(cols)` is false (no run of the family is left).

`family` is described at the top of this file; a missing table has no columns. Value names may hold dots, so a record's name can't say whose it is: `B.x.json` is
segmentation `B`'s run `x`, or segmentation `B.x`'s legacy record. A record stays while any
segmentation it could belong to has a live run under that name — a shorter `s` (`vn` = `s.…`) with
`live(cols(s), rest)`, or a longer `s` (`s` = `vn.…`) with a live run or no table to tell by.
"""
function prune_stale_run_qc!(img, vn::AbstractString, funs, family; on_log = _ -> nothing)
    memo = Dict{String,Union{Nothing,Set{String}}}()
    cols_of(s) = get!(memo, s) do
        p = family.table_path(img, s)
        isfile(p) ? Set(col_names(label_props(p); data_type = :obs)) : nothing
    end
    mine    = something(cols_of(vn), Set{String}())
    segs    = String.(img_value_names(img))
    longer  = filter(s -> startswith(s, "$vn."), segs)
    shorter = filter(s -> startswith(vn, "$s."), segs)
    function held_by_longer(stem)
        for s in longer
            (stem == s || startswith(stem, "$s.")) || continue
            c = cols_of(s)
            (c === nothing || _run_qc_live(family, c, stem, s)) && return true
        end
        false
    end
    owned_by_shorter(stem) = any(s -> (c = cols_of(s); c !== nothing && _run_qc_live(family, c, stem, s)), shorter)
    for fun in funs
        # a cohort finding can outlive its run's record, so both folders say which runs there were
        dirs = filter(isdir, [qc_fun_dir(img, fun), qc_fun_dir(img, "cohort." * fun)])
        for f in unique!(String[f for d in dirs for f in readdir(d)])
            (endswith(f, ".json") && startswith(f, "$vn.")) || continue
            stem = f[1:end-5]
            stem == vn && continue   # the legacy record, below
            (_run_qc_live(family, mine, stem, vn) || held_by_longer(stem) || owned_by_shorter(stem)) ||
                drop_qc!(img, fun, stem; on_log)
        end
    end
    (family.any_live(mine) || owned_by_shorter(vn)) && return nothing
    for fun in funs
        drop_qc!(img, fun, vn; on_log)
    end
    nothing
end

"""
    prune_stale_bare_qc!(img, vn, funs, is_run; on_log) -> nothing

QC a family banks under the bare `vn` only (no per-run records; written by whichever run finished
last), removed once no obs column of `vn`'s cell table satisfies `is_run`. A `{vn}.{…}` record there
stays only while a longer segmentation of that name has a live run (`prune_stale_run_qc!`).
"""
prune_stale_bare_qc!(img, vn::AbstractString, funs, is_run::Function; on_log = _ -> nothing) =
    prune_stale_run_qc!(img, vn, funs, (; table_path = img_label_props_path, live = (_, _) -> false,
                                          any_live = cols -> any(is_run, cols)); on_log)
