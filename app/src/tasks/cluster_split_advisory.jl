# ── "One large group can split into several": the note on every clustering form (#2834) ───────────
#
# A group that holds most of the data can come back as several, from Leiden and from k-means, and nothing in
# the result says so. The tip gives no way to tell the pieces apart: the heatmap's colours and printed values are
# both scaled across the run's clusters, so neither can. Shown at every value: no resolution or number of clusters rules it out
# (`test_clustering_dominant_group.py` holds that to planted groups; docs/CLUSTERING.md → Shared engine).

function _cluster_split_advisory(group::AbstractString, unit::AbstractString)
    (severity = "warn", message = "One large $group can split into several",
     tip = "Likely when one $group holds most $unit. The run can then give more groups than there are.")
end

for (fn, unit) in (("clustPops.cluster", "cells"), ("clustTracks.cluster", "tracks"))
    register_param_validator!(fn, "resolution", (_value, _imgs, _) -> _cluster_split_advisory("cluster", unit))
end

# regions: only the setting of the picked clustering method is on the form
for (key, method) in (("resolution", "leiden"), ("numClusters", "kmeans"))
    register_param_validator!("clustRegions.cluster", key,
        (_value, _imgs, siblings) -> string(get(siblings, "clusterMethod", "leiden")) == method ?
            _cluster_split_advisory("region", "cells") : nothing;
        reload_on = ["clusterMethod"])
end

# motifs: the resolution is fixed, and more windows split a large class more
register_param_validator!("behaviour.motif_discovery", "topK",
    (_value, _imgs, _) -> _cluster_split_advisory("motif class", "windows"))
