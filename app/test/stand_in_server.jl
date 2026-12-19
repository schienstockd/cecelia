# ── Warm a stand-in server before a timed request ──────────────────────────────────────────────────
# Shared by the package suite (`app/test/runtests.jl`) and the API suite (`api/test/runtests.jl`).
#
# A test that stands in for the runner, a Pluto or a preview worker with an in-process
# `HTTP.listen!`/`serve!` compiles that handler closure on its FIRST request. The probes under test
# carry the short budgets production wants (`runner_ping`/`_runner_live_tasks` 2 s, the Pluto and
# preview probes 3 s read-idle), so on a slow runner the compile alone runs past the budget: the probe
# reads "not reachable" and the assertion fails for a reason that has nothing to do with the code.
#
# One request through the stand-in, with no budget, before the asserted one. Not a retry: the
# asserted probe still gets exactly one try at its real timeout; only the compile is moved out of it.
# Whatever it answers is ignored — the handler ran, which is the point.
function warm_stand_in(url::AbstractString)
    Cecelia.HTTP.get(url; retry = false, redirect = false, status_exception = false, request_timeout = 300)
    nothing
end
