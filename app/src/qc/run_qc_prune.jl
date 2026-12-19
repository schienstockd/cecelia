# The QC of analysis runs whose columns are gone. Several run families bank QC per run under
# `{vn}.{run}` (cluster runs, HMM runs, named aggregate runs) and, before that, under the bare `vn`
# (written by whichever run finished last). A path that drops a family's columns — a delete, a
# re-measure, a re-track — prunes that family's QC with `prune_stale_run_qc!`, so the QC and cohort
# reports stop showing metrics for runs that no longer exist.

"""
    prune_stale_run_qc!(img, vn, funs; table_path, live, any_live, on_log) -> nothing

Remove the QC under task funs `funs` on segmentation `vn` that no longer has a run:

- each per-run `{vn}.{k}` record when `live(cols, k)` is false for `vn`'s table columns, and
- the legacy bare-`vn` record once `any_live(cols)` is false (no run of the family is left).

`table_path(s)` is segmentation `s`'s table (the cell or the per-track table); a missing table has
no columns. Value names may hold dots, so a record's name can't say whose it is: `B.x.json` is
segmentation `B`'s run `x`, or segmentation `B.x`'s legacy record. A record stays while any
segmentation it could belong to has a live run under that name — a shorter `s` (`vn` = `s.…`) with
`live(cols(s), rest)`, or a longer `s` (`s` = `vn.…`) with a live run or no table to tell by.
"""
function prune_stale_run_qc!(img, vn::AbstractString, funs; table_path::Function, live::Function,
                             any_live::Function, on_log = _ -> nothing)
    memo = Dict{String,Union{Nothing,Set{String}}}()
    cols_of(s) = get!(memo, s) do
        p = table_path(s)
        isfile(p) ? Set(col_names(label_props(p); data_type = :obs)) : nothing
    end
    rest(stem, s) = stem[ncodeunits(s)+2:end]
    mine    = something(cols_of(vn), Set{String}())
    segs    = String.(img_value_names(img))
    longer  = filter(s -> startswith(s, "$vn."), segs)
    shorter = filter(s -> startswith(vn, "$s."), segs)
    function held_by_longer(stem)
        for s in longer
            (stem == s || startswith(stem, "$s.")) || continue
            c = cols_of(s)
            (c === nothing || (stem == s ? any_live(c) : live(c, rest(stem, s)))) && return true
        end
        false
    end
    owned_by_shorter(stem) = any(s -> (c = cols_of(s); c !== nothing && live(c, rest(stem, s))), shorter)
    for fun in funs
        dir = qc_fun_dir(img, fun)
        isdir(dir) || continue
        for f in readdir(dir)
            (endswith(f, ".json") && startswith(f, "$vn.")) || continue
            stem = f[1:end-5]
            stem == vn && continue   # the legacy record, below
            (live(mine, rest(stem, vn)) || held_by_longer(stem) || owned_by_shorter(stem)) ||
                _rm_if(joinpath(dir, f); on_log)
        end
    end
    (any_live(mine) || owned_by_shorter(vn)) && return nothing
    for fun in funs
        _rm_if(qc_path(img, fun, vn); on_log)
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
    prune_stale_run_qc!(img, vn, funs; table_path = s -> img_label_props_path(img, s), on_log,
                        live = (_, _) -> false, any_live = cols -> any(is_run, cols))
