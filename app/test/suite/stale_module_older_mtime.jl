# RESULT-REVIEW: result-0479921d
#
# Installing an OLDER ref of a loaded plugin replaces its `.jl` with a file whose mtime is EARLIER than
# the one recorded at load (`tar -xzf` keeps the archive's mtimes). The loaded handler is still not the
# file on disk, so the module must count as stale — refused on the runner, reported on reload.
@testset "a module replaced by an OLDER file is stale too" begin
    cfg  = mktempdir()
    dir  = joinpath(cfg, "modules", "olderCat"); mkpath(dir)
    jl   = joinpath(dir, "older.jl")
    fn   = "olderCat.x$(rand(1000:9999))"
    T    = "_OlderMtime$(rand(1000:9999))"
    spec = joinpath(dir, "older.json")
    write(spec, JSON3.write(Dict("fun_name" => fn, "label" => "x",
                                 "resource_pool" => "cpu", "scope" => "image", "params" => [])))
    write(jl, """
        struct $T <: Cecelia.CciaTask end
        Cecelia.register_task!($(repr(fn)), $T(); spec = $(repr(spec)))
        """)
    try
        load_custom_modules!(; dev_dir = cfg)
        @test custom_task_stale_error(fn) === nothing
        # The file on disk is now OLDER than what was loaded: wind the recorded mtime forward rather
        # than the file's back, so no clock or filesystem resolution is involved.
        Cecelia._CUSTOM_MODULES_MTIME[jl] += 3600
        @test custom_task_stale_error(fn) isa String
        @test jl in custom_modules_stale()
        @test only(filter(m -> m.path == jl, custom_modules_report())).stale
    finally
        rm(jl; force = true); load_custom_modules!(; dev_dir = cfg)
    end
end
