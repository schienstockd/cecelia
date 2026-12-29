# Drop-in module files for the tests of names two files share (`tasks/task/module_definitions.jl`).

module_tag(p) = "$(p)$(rand(100000:999999))"

"""
    with_module_files(check, files...)

Drop each `relpath => (helpers, value)` under a fresh `modules/`, loading after each one, then call
`check(tasks, cfg)`. Each file holds the top-level code `helpers` and a task on its own struct whose run
returns the expression `value`; with `value === nothing` it holds the helpers only. `tasks[i]` is
`(; path, fn, refusal(), run())`.
"""
function with_module_files(check, files...)
    cfg = mktempdir()
    tasks = map(files) do (rel, (helpers, value))
        fn, T = module_tag("helperCat.t"), module_tag("_HelperStruct")
        path = joinpath(cfg, "modules", split(rel, "/")...); mkpath(dirname(path))
        spec = splitext(path)[1] * ".json"
        if value !== nothing
            write(spec, JSON3.write(Dict("fun_name" => fn, "label" => fn, "resource_pool" => "cpu",
                                         "scope" => "image", "params" => [])))
            helpers *= """

                struct $T <: Cecelia.CciaTask end
                Cecelia._run_task(::$T, img::Cecelia.CciaImage, params::Dict{String,Any}; kw...) =
                    Dict{String,Any}("v" => $value)
                Cecelia.register_task!($(repr(fn)), $T(); spec = $(repr(spec)))
                """
        end
        write(path, helpers)
        load_custom_modules!(; dev_dir = cfg)
        (; path, fn, refusal = () -> custom_task_refusal(fn),
           run = () -> Base.invokelatest(Cecelia._run_task, Cecelia._task_from_fun_name(fn),
                                         CciaImage(uid = "i"), Dict{String,Any}())["v"])
    end
    try
        check(tasks, cfg)
    finally
        rm(joinpath(cfg, "modules"); recursive = true, force = true)
        load_custom_modules!(; dev_dir = cfg)
    end
end
