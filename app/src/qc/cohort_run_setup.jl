# Cohort QC across same-named runs SET UP differently (qc_cohort.jl `_cohort_compute` reads this).
#
# A task whose same-named runs can differ between images (a pattern run with a stratified null on one
# image and the plain shuffle on another; a proximity run from structure cells on one and from a region
# edge on another) banks metrics that mean different things under the two setups. Its setup-dependent
# metrics compare only the images whose run matches the set's most common setup; the rest sit out those
# metrics (`setupDiffers` in the cohort doc) rather than being flagged for the difference.
#
# Filled from above, like `COHORT_COMPOSITE_STEPS`: the image-metric plots own the run signatures and
# the matching rule (`matching_run_images`, plotting/image_metrics.jl) and register them here, so the
# cohort check and the plots pool the same images and this tier never calls up into plotting.

"""
    COHORT_RUN_SETUP

`fun_name => [(; metrics, differs), …]`: groups of metrics, each with the part of the setup that changes
them — `differs(imgs, value_name) -> Vector{String}` gives the uids of the images whose run `value_name`
is set up unlike the most common one IN THAT RESPECT (a structure count depends on the structure, not on
which populations were counted). Registered by `register_cohort_run_setup!`; a metric in no group is
compared across every image.
"""
const COHORT_RUN_SETUP = Dict{String,Vector{Any}}()

function register_cohort_run_setup!(fun_name::AbstractString, metrics::AbstractVector, differs::Function)
    groups = get!(COHORT_RUN_SETUP, String(fun_name), Any[])
    ms = String[String(m) for m in metrics]
    filter!(g -> isempty(intersect(g.metrics, ms)), groups)       # re-registering a metric replaces it
    push!(groups, (metrics = ms, differs = differs))
end

# metric => the uids that sit it out, for one cohort check; empty for an unregistered task
function _cohort_setup_differs(imgs, fun_name, value_name)::Dict{String,Vector{String}}
    out = Dict{String,Vector{String}}()
    for g in get(COHORT_RUN_SETUP, string(fun_name), Any[])
        uids = sort!(String[u for u in g.differs(imgs, string(value_name))])
        isempty(uids) && continue
        for m in g.metrics; out[m] = uids; end
    end
    out
end
