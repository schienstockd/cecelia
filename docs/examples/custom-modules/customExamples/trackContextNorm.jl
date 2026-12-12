# A composite: no struct and no `_run_task` — the steps listed under `composite` in the JSON run in
# order, and the form is their params merged. `CompositeTask(fun_name)` is the one task type every
# composite shares; the spec path is what tells this one apart.
Cecelia.register_task!("customExamples.trackContextNorm", Cecelia.CompositeTask("customExamples.trackContextNorm");
                       spec = joinpath(@__DIR__, "trackContextNorm.json"))
