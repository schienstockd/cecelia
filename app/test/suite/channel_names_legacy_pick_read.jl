# RESULT-REVIEW: result-09024b38
# The cell-table read (`select_cols |> as_df`, what pop_df / gating / plots / notebooks use) and
# `selectable_cols` must apply the same rule as `resolve_channel_columns`: an old 0-based `Ch1` pick on
# names that now read `CH1, CH2, …` is not on this image — never read from `CH1` (channel 0).

@testset "a legacy Ch<n> pick is not read from the neighbouring channel by as_df / selectable_cols" begin
    h5 = fixture_path("testpr", "1", "KDIeEm", "labelProps", "B.h5ad")   # MAINT-EXEMPT: any cell table with 4 intensity channels; the channel names are set here
    if !have_fixture(h5)
        @test_skip "testpr fixture missing"
    else
        chans = ["CH1", "CH2", "CH3", "CH4"]
        d = label_props(h5; channel_names = chans) |> select_cols(["Ch1", "nuc_Ch1"]) |> as_df
        @test !("Ch1" in names(d)) && !("nuc_Ch1" in names(d))
        @test selectable_cols(label_props(h5; channel_names = chans), ["Ch1", "CH2", "ch2"]) == ["CH2", "ch2"]
        # other spellings still resolve, case-insensitively, to their own channel
        raw = label_props(h5) |> select_cols(["mean_intensity_1"]) |> as_df
        @test (label_props(h5; channel_names = chans) |> select_cols(["ch2"]) |> as_df).ch2 == raw.mean_intensity_1
        # ZEN's exact-case `Ch2` (its channel 1) still resolves on a ZEN image
        zen = ["Ch1", "Ch2", "Ch3", "Ch4"]
        @test (label_props(h5; channel_names = zen) |> select_cols(["Ch2"]) |> as_df).Ch2 == raw.mean_intensity_1
    end
end
