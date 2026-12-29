# ── Smoothing's brightness factor: is all of it on the store? ────────────────────────────────────
#
# *Restore dynamic range* multiplies an image by its own factor. The factor is on the store
# (`write_intensity_gain`, zarr_utils.py) and measuring divides it out. A store smoothed before the factor
# was recorded can't be corrected, so its intensities don't compare with other images'. A task that writes
# a record for an image made from such a store lists those channels in it (`intensityGainUnknown`).

"""
    smooth_gain_unrecorded(img, value_name, store) -> Bool

Whether `store` (version `value_name` of `img`) may hold a smoothing factor it has no record of: it has no
record at all, and the run log says it was made from a smoothed image that was brightened, or doesn't say
how it was made (`claim_preprocessing`).
"""
function smooth_gain_unrecorded(img::CciaImage, value_name::AbstractString, store::AbstractString)::Bool
    attrs = cecelia_attrs(series_base(store))
    !isnothing(attrs) && haskey(attrs, :intensityGain) && return false
    lin = claim_preprocessing(img, [String(value_name)])
    !isempty(lin.unrecorded) || any(lin.steps) do s
        startswith(s, "cleanupImages.smooth") && get(lin.params[s], "restoreDynamicRange", true) !== false
    end
end

"""
    smooth_gain_findings(img, value_name, store) -> Vector

The warning for intensities measured on `store` when some of its channels may hold a factor nothing recorded.
"""
function smooth_gain_findings(img::CciaImage, value_name::AbstractString, store::AbstractString)
    attrs = something(cecelia_attrs(series_base(store)), Dict{Symbol,Any}())
    listed = !isempty(get(attrs, :intensityGainUnknown, ()))
    (listed || smooth_gain_unrecorded(img, value_name, store)) ?
        [qc_finding("warn", "measure.smooth_gain_unknown")] : Dict{String,Any}[]
end
