# RESULT-REVIEW: result-564cbfd2
# An ROI Claude adds from object ids must contain those objects' planes, even when the image's recorded
# SizeZ is short of the segmentation store (the import's meta and the store can disagree): the box drives
# the ROI movie the person reviews, and a box on the wrong plane shows a view without the event.
@testset "Claude ROI set: an object beyond the recorded SizeZ stays inside its ROI" begin
    cents = Dict(7 => (t = 40.0, z = 33.0, y = 200.0, x = 210.0))
    st, set = build_roi_set(Any[Dict{String,Any}("objects" => [7])], cents, (t = 181, z = 31, y = 468, x = 467);
                            suffix = "z", value_name = "cells")
    @test st == 200
    b = set["rois"][1]["box"]
    @test b["z0"] <= 33 <= b["z1"]                       # the object's own plane is in the box
    @test b["z0"] == 32                                   # padded one plane below, as anywhere else
    # the store's own size wins over the import's meta when the route could read it
    img = CciaImage(; uid = "roiZ", dir = mktempdir())
    img.meta["SizeZ"] = "31"; img.meta["SizeY"] = "468"; img.meta["SizeX"] = "467"; img.meta["SizeT"] = "181"
    @test Cecelia._roi_image_shape(img, (; nX = 467, nY = 468, nZ = 35)).z == 35
    @test Cecelia._roi_image_shape(img).z == 31
end
