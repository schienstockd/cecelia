# RESULT-REVIEW: result-84bd4a94
#
# The first edit reads a mask's highest id, then its fingerprint. A segmentation landing in between would
# give the log the new mask's fingerprint with the old one's highest id, and the next drawn cell the id of
# another cell.

@testset "edit log: not started on a mask replaced while it was read" begin
    dir = mktempdir(); store = joinpath(dir, "labels", "A.zarr")
    function write_store(pixels)
        rm(store; force = true, recursive = true); mkpath(joinpath(store, "0", "0"))
        write(joinpath(store, ".zgroup"), "{}"); write(joinpath(store, "0", ".zarray"), "{}")
        write(joinpath(store, "0", "0", "0"), pixels)
    end
    write_store("three cells")
    rev = Cecelia.store_rev(store)                       # …the highest id is read here: 3
    sleep(0.05); write_store("eight cells")
    @test_throws "replaced meanwhile" Cecelia.start_label_edits!(dir, "A", store; max_id = 3, rev)
    @test Cecelia.load_label_edits(dir, "A") === nothing
    Cecelia.start_label_edits!(dir, "A", store; max_id = 8, rev = Cecelia.store_rev(store))
    @test Cecelia.load_label_edits(dir, "A").next_id == 9
end
