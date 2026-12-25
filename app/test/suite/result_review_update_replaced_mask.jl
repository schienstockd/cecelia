# RESULT-REVIEW: result-5dd2dbb5
# A mask changed at another timepoint after its cells were measured. *Update measures* re-measures only the
# timepoints it edits, so it must notice, not leave the old rows of the other one in a table it calls measured.
@testset "update measures — not onto a table measured before the mask changed" begin
    mktempdir() do dir
        c = _update_project(dir)
        t1, other = (d = c.table(); d.label[d.centroid_t .== 1][1:2])
        # rewrites the mask at frame 1 and measures nothing
        c.ok(c.run!("segment.correct", Dict{String,Any}("valueName" => "A",
            "labelOps" => JSON3.write([Dict("op" => "label.remove", "t" => 1, "ids" => [t1])]))))
        start_label_edits!(c.img._dir, "A", c.mask; max_id = maximum(c.ids))
        b = c.at(c.table(), 0, 18.5)
        c.edit!("draw", b, [LabelEditRun(14, 12, 10, 0, b)])
        res, log = c.update!()
        @test res === nothing && any(contains("Run Measure labels"), log)
        @test pending_label_edits(c.img._dir, "A", c.mask) == 1            # the edit is not lost
        c.measure!()
        c.ok(c.update!())
        after = c.table()
        @test sort(after.label) == sort(setdiff(c.ids, t1))
        @test only(after.area[after.label .== b]) ≈ 1.1 * only(after.area[after.label .== other])
    end
end
