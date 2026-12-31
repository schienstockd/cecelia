# Find leads, the engine (app/src/leads.jl, docs/todo/FIND_LEADS_PLAN.md). Synthetic tables with a planted
# answer or none, the hand-computed numbers of the chance rule, the refusals, and one read of a project
# built from the committed movie, against the replicate plot of the same cells.
using Random: MersenneTwister, shuffle!
using Statistics: mean, std

# One movie per (mouse, place): `n` cells, half in /a and half in /b. A cell has a size, a depth, a frame
# and a track length that say nothing about its speed unless `speed` makes them. `speed(rng, cell)` gets
# `(; b, mouse, group, area)`; each mouse also has a level of its own, as real mice do.
function _lead_plant(seed; mice = 8, movies = 2, n = 60, area = (rng, b) -> 100 + 15randn(rng),
                     speed = (rng, c) -> 10 + 2randn(rng))
    rng = MersenneTwister(seed)
    uid, pop, sz, z, t, dur, sp = String[], String[], Float64[], Float64[], Float64[], Float64[], Float64[]
    replicates, groups, sex = Dict{String,String}(), Dict{String,String}(), Dict{String,String}()
    for m in 1:mice
        level = randn(rng)
        for k in 1:movies
            u = "m$(m)_$(k)"
            replicates[u] = "M$m"; groups[u] = isodd(m) ? "A" : "B"; sex[u] = m <= mice ÷ 2 ? "f" : "m"
            for i in 1:n
                b = iseven(i)
                a = area(rng, b)
                push!(uid, u); push!(pop, b ? "/b" : "/a"); push!(sz, a); push!(z, 40rand(rng))
                push!(t, rand(rng, 0:19)); push!(dur, 5 + 10rand(rng))
                push!(sp, level + speed(rng, (; b, mouse = m, group = groups[u], area = a)))
            end
        end
    end
    df = DataFrame("uID" => uid, "value_name" => "T", "pop" => pop, "area" => sz, "centroid_z" => z,
                   "centroid_t" => t, "live.track.duration" => dur, "live.cell.speed" => sp)
    nuisances = ["size" => "area", "depth" => "centroid_z", "time" => "centroid_t", "track length" => "live.track.duration"]
    LeadTable(df; replicates, groups, nuisances, levels = ["Sex" => sex])
end
_lead_pops(m = "live.cell.speed"; kw...) = lead_contrast(; measure = m, pops = ["T/a", "T/b"], kw...)
_lead_check(r, kind, at = "") = only(ch for ch in r.checks if string(ch.check) == kind && (isempty(at) || ch.at == at))
_lead_status(r, kind, at = "") = string(_lead_check(r, kind, at).status)
_lead_verdict(r) = string(lead_verdicts([r])[r.key].verdict)
_lead_code(f) = try f(); "" catch e; e isa LeadRefused ? string(e.code) : rethrow() end
_lead_reason(f) = try f(); "" catch e; e isa LeadRefused ? sprint(showerror, e) : rethrow() end

# A project of six copies of the committed tracked movie: mice M1–M6, three per panel, two dates.
_lead_design_of(; kw...) = experiment_design_from(merge(Dict{String,Any}("group" => ["Panel"], "parents" => ["Date", "Mouse"], "status" => "confirmed"),
                                                        Dict{String,Any}(string(k) => v for (k, v) in kw)))
function _lead_project(f)
    fx = fixture_for(:cells, :movie, :tracked, Symbol("track-table"))
    proj = create_project!(name = "leads-$(rand(1000:9999))")
    set = add_set!(proj; name = "s"); save!(proj)
    try
        src = Cecelia._load_image(fx.dir)
        for k in 1:6
            img = add_image!(set; name = "movie-$k")
            cp(joinpath(fx.dir, "labelProps"), joinpath(img._dir, "labelProps"); force = true)
            img.label_props = deepcopy(src.label_props); img.im_channel_names = deepcopy(src.im_channel_names)
            img.meta = merge(deepcopy(src.meta), Dict{String,Any}("PhysicalSizeX" => 1.0, "PhysicalSizeY" => 1.0, "PhysicalSizeZ" => 2.0,
                                                                  "PhysicalSizeUnit" => "µm", "PhysicalSizeZUnit" => "µm"))
            img.attr["Mouse"] = "M$k"; img.attr["Panel"] = k <= 3 ? "A" : "B"; img.attr["Date"] = isodd(k) ? "d1" : "d2"
            save!(img)
        end
        f(proj, set)
    finally
        rm(proj.root; recursive = true, force = true)
    end
end

@testset "leads: a contrast says what is wrong with it" begin
    c = lead_contrast(measure = "live.track.speed", pops = ["T/qc/a", "T/qc/b"], granularity = "tracks", pop_type = "flow")
    @test c.granularity == :track && string(c.kind) == "pops" && c.pop_type == "live"
    @test lead_contrast_key(lead_contrast_from(lead_contrast_dict(c))) == lead_contrast_key(c)
    refuses(needle; kw...) = occursin(needle, _lead_reason(() -> lead_contrast(; measure = "area", pops = ["T/a", "T/b"], kw...)))
    @test refuses("Name the measure"; measure = " ")
    @test refuses("doesn't name its segmentation"; pops = ["/a", "T/b"])
    @test refuses("two populations"; pops = ["T/a"])
    @test refuses("are the same cells"; pops = ["T/a", "T/a"])
    @test refuses("one population"; groups = ["A", "B"])
    @test refuses("two different groups"; pops = ["T/a"], groups = ["A", "A"])
    @test refuses("not \"movie\""; granularity = "movie")
    @test refuses("can't be compared"; pop_type = "branch")
    @test refuses("ask for granularity \"track\""; measure = "live.track.speed")
    @test occursin("Unknown field(s) unit", _lead_reason(() -> lead_contrast_from(Dict("measure" => "area", "pops" => ["T/a", "T/b"], "unit" => "cell"))))
    # on tracks a population and its tracked set are the same tracks; on cells they are not
    @test occursin("same tracks", _lead_reason(() -> lead_contrast(measure = "live.track.speed", pops = ["T/a", "T/a/_tracked"], granularity = :track)))
    @test lead_contrast(measure = "area", pops = ["T/a", "T/a/_tracked"]) isa LeadContrast
    # (A, B) is (B, A); a group pair too; another measure or grain is another contrast
    key(; kw...) = lead_contrast_key(lead_contrast(; measure = "area", pops = ["T/a", "T/b"], kw...))
    @test key() == key(pops = ["T/b", "T/a"]) != key(measure = "extent")
    @test key(pops = ["T/a"], groups = ["A", "B"]) == key(pops = ["T/a"], groups = ["B", "A"]) != key()
    @test key(granularity = :track) == key(granularity = :track, pops = ["T/b/_tracked", "T/a"]) != key()
end

@testset "leads: whether a set can be searched" begin
    movies(rows...) = (proj = create_project!(name = "leads-ready"); set = add_set!(proj; name = "s");
        foreach(((m, p),) -> (i = add_image!(set; name = "$m-$p"); i.attr["Mouse"] = m; i.attr["Panel"] = p; save!(i)), rows); (proj, set))
    design!(proj, set; kw...) = set_experiment_design!(proj, set, _lead_design_of(; parents = ["Mouse"], kw...))
    ready(rows...; kw...) = ((proj, set) = movies(rows...); design!(proj, set; kw...); r = lead_readiness(set); rm(proj.root; recursive = true); r)
    three = [("M1", "A"), ("M2", "A"), ("M3", "A")]
    @test ready(three...).reason == :ok                                              # one group: populations can be compared
    @test ready(three..., ("M4", "B"), ("M5", "B")).reason == :tooFewReplicates      # three against two
    r = ready(three..., ("M4", "B"), ("M5", "B"), ("M6", "B"))
    @test (r.reason, r.n, r.groups, r.replicate) == (:ok, 6, ["A" => 3, "B" => 3], ["Mouse"])
    @test ready(three..., ("M1", "B"), ("M2", "B"), ("M4", "B")).reason == :tooFewReplicates     # two mice hold both
    @test ready(three..., ("M1", "B"), ("M2", "B"), ("M3", "B")).reason == :ok
    @test ready(three..., ("M4", "B"); group = String[]).reason == :ok               # no group in the design
    @test ready(three...; status = "inferred").reason == :notConfirmed && ready(three...; status = "inferred", mode = "exploratory").reason == :ok
    @test ready(three...; parents = String[]).reason == :noReplicate && ready().reason == :noImages
    proj, set = movies(three...); @test lead_readiness(set).reason == :noDesign; rm(proj.root; recursive = true)
end

@testset "leads: the data stamp changes with what a comparison reads, and only then" begin
    proj = create_project!(name = "leads-stamp"); set = add_set!(proj; name = "s")
    imgs = map(1:3) do k
        i = add_image!(set; name = "i$k"); i.attr["Mouse"] = "M$k"; i.attr["Note"] = "x"; save!(i); i
    end
    set_experiment_design!(proj, set, _lead_design_of(; parents = ["Mouse"], group = String[]))
    stamps = [lead_data_stamp(set)]
    @test lead_data_stamp(set) == stamps[1]
    imgs[1].attr["Note"] = "y"; imgs[1].name = "renamed"                      # nothing a comparison reads
    @test lead_data_stamp(set) == stamps[1]
    imgs[1].attr["Mouse"] = "M9"; push!(stamps, lead_data_stamp(set))         # another replicate
    imgs[2].included = false; push!(stamps, lead_data_stamp(set))             # an image left out
    i = add_image!(set; name = "i4"); i.attr["Mouse"] = "M4"; push!(stamps, lead_data_stamp(set))      # a mouse added
    @test allunique(stamps)
    rm(proj.root; recursive = true)
end

@testset "leads: the values are the replicate plot's" begin
    t = _lead_plant(1)
    pick(r, k) = Dict(v.replicate => v.value for v in r.values if v.side == k)
    r = lead_compare(t, _lead_pops())
    for (k, p) in enumerate(["/a", "/b"])
        # by definition: a mouse's value is the mean over all its cells, movies pooled
        want = Dict(m => mean(t.cells[[t.replicates[u] == m && q == p for (u, q) in zip(t.cells.uID, t.cells.pop)], "live.cell.speed"])
                    for m in unique(values(t.replicates)))
        got = pick(r, k)
        @test keys(got) == keys(want) && all(got[m] ≈ want[m] for m in keys(want))
    end
    plot(attr) = Cecelia._summary_agg(t.cells, "points"; measure = "live.cell.speed", granularity = :cell, nbins = 10,
                                      normalize = :none, by_image = attr !== nothing, stat_unit = :image, unit_map = t.replicates,
                                      attr_map = attr, raw_points = true, stats_enabled = true, stats_test = :ttest,
                                      stats_paired = attr === nothing)
    pr = plot(nothing)
    for (k, sid) in enumerate(["T/a", "T/b"])
        s = only(s for s in pr["series"] if s["pop"] == sid)
        @test Dict(zip(s["pointUnits"], s["points"])) == pick(r, k)
    end
    @test pr["comparisons"]["test"] == "pairedttest" && pr["comparisons"]["pValue"] ≈ r.p
    @test r.pairing == :paired && r.n == (8, 8) && occursin("Paired t-test", r.test)
    # one population between the groups: each mouse is in one panel, so unpaired
    ra = lead_compare(t, lead_contrast(measure = "live.cell.speed", pops = ["T/a"], groups = ["A", "B"]))
    pa = plot(t.groups)
    for (k, g) in enumerate(["A", "B"])
        s = only(s for s in pa["series"] if s["uID"] == g && s["pop"] == "T/a")
        @test sort(s["points"]) == sort(collect(values(pick(ra, k))))
    end
    @test ra.pairing == :unpaired && ra.n == (4, 4) && ra.n_replicates == 8 && occursin("Welch", ra.test)
    # the second minus the first, and the other way round the same test
    back = lead_compare(t, _lead_pops(; pops = ["T/b", "T/a"]))
    @test back.effect ≈ -r.effect && back.p ≈ r.p && back.key == r.key
    @test r.effect ≈ mean(values(pick(r, 2))) - mean(values(pick(r, 1)))
    @test r.percent ≈ 100 * r.effect / mean(values(pick(r, 1)))
end

@testset "leads: a planted difference is a lead, for populations and for groups" begin
    r = lead_compare(_lead_plant(2; speed = (rng, c) -> 10 + 1.5c.b + 2randn(rng)), _lead_pops())
    @test _lead_verdict(r) == "lead" && r.n_agree == 8 && 1 < r.effect < 2
    @test all(ch -> string(ch.status) == "passed", r.checks) && isempty(lead_open_questions(r))
    @test Set(ch.at for ch in r.checks if string(ch.check) == "matched") == Set(["size", "depth", "time", "track length"])
    # matched for things that have nothing to do with it, the whole effect is left
    @test all(ch -> 0.8 < ch.numbers["kept"] < 1.2, [ch for ch in r.checks if string(ch.check) == "matched"])

    t = _lead_plant(3; speed = (rng, c) -> 10 + 6 * (c.group == "B") + 2randn(rng))
    ra = lead_compare(t, lead_contrast(measure = "live.cell.speed", pops = ["T/a"], groups = ["A", "B"]))
    @test _lead_verdict(ra) == "lead" && ra.n_agree == 8 && 4 < ra.effect < 8
    @test all(ch -> string(ch.status) == "passed", ra.checks)
    # a negative effect is as good
    rn = lead_compare(t, lead_contrast(measure = "live.cell.speed", pops = ["T/a"], groups = ["B", "A"]))
    @test _lead_verdict(rn) == "lead" && rn.effect ≈ -ra.effect && rn.n_agree == 8
    # what the ledger stores reads back to the same verdict
    row = JSON3.read(JSON3.write(lead_comparison_dict(ra)))
    @test lead_verdicts([row])[ra.key].verdict == lead_verdicts([ra])[ra.key].verdict
    @test lead_verdicts([row])[ra.key].p ≈ ra.p
end

@testset "leads: shuffled labels, many contrasts: no more leads than Holm allows" begin
    # 40 sets of 8 mice, 25 measures each, every label shuffled: cell type within each movie, panel across
    # mice. At 5 % per set 2 of 40 are expected to hold a false finding; more than 7 has odds of 1 in 700
    # (binomial). The chance rule is judged alone (checks taken as passed) and then with the checks.
    for kind in (:pops, :attr)
        chance, both = 0, 0
        for seed in 1:40
            rng = MersenneTwister(1000seed + (kind == :attr))
            t = _lead_plant(seed; movies = 1, n = 24)
            for g in values(Dict(u => findall(==(u), t.cells.uID) for u in unique(t.cells.uID)))
                t.cells[g, :pop] = shuffle!(rng, t.cells.pop[g])
            end
            mice = sort!(collect(keys(t.replicates)))
            groups = Dict(zip(mice, shuffle!(rng, repeat(["A", "B"], 4))))
            names_ = ["marker$k" for k in 1:25]
            for m in names_
                level = Dict(u => randn(rng) for u in mice)
                t.cells[!, m] = [level[u] + 2randn(rng) for u in t.cells.uID]
            end
            tt = LeadTable(t.cells; replicates = t.replicates, groups, levels = t.levels, nuisances = t.nuisances, channels = names_)
            rs = [lead_compare(tt, kind == :pops ? _lead_pops(m) :
                  lead_contrast(measure = m, pops = ["T/a"], groups = ["A", "B"])) for m in names_]
            leads(rows) = any(v -> string(v.verdict) == "lead", values(lead_verdicts(rows)))
            chance += leads([Dict("key" => r.key, "p" => r.p, "holds" => true) for r in rs])
            both += leads(rs)
        end
        @test chance <= 7
        @test both <= chance
    end
end

@testset "leads: a difference made only by size fails matched" begin
    # /b cells are larger and larger cells are faster; at one size the two are equally fast
    t = _lead_plant(4; n = 200, area = (rng, b) -> 100 + 15b + 15randn(rng), speed = (rng, c) -> 0.1c.area + 0.5randn(rng))
    r = lead_compare(t, _lead_pops())
    @test r.p < 1e-4 && r.n_agree == 8
    @test _lead_status(r, "matched", "size") == "failed" && _lead_status(r, "matched", "depth") == "passed"
    @test _lead_check(r, "matched", "size").numbers["kept"] < 0.5
    @test _lead_verdict(r) == "failed"
    # between groups: the mice of B have the larger cells
    big = [t.groups[u] == "B" for u in t.cells.uID]
    rng = MersenneTwister(9)
    t.cells[!, "area"] = [100 + 15b + 15randn(rng) for b in big]
    t.cells[!, "live.cell.speed"] = [0.1a + 0.5randn(rng) for a in t.cells.area]
    ra = lead_compare(t, lead_contrast(measure = "live.cell.speed", pops = ["T/a"], groups = ["A", "B"]))
    @test _lead_status(ra, "matched", "size") == "failed" && _lead_status(ra, "matched", "time") == "passed"
end

@testset "leads: matched, by hand" begin
    # three mice, the same cells. z falls in three thirds of 4, 2 and 3 cells; only the first two hold
    # both sides: differences 2 (3 against 1 cell, weight 3/4) and 4 (1 against 1, weight 1/2), so
    # (2 × 0.75 + 4 × 0.5) / 1.25 = 2.8, over 6 of the 9 cells
    z = [1, 1, 1, 1, 5, 5, 9, 9, 9]; pop = ["/a", "/a", "/a", "/b", "/a", "/b", "/b", "/b", "/b"]
    x = [1.0, 2, 3, 4, 2, 6, 5, 5, 5]
    df = reduce(vcat, [DataFrame("uID" => "u$m", "value_name" => "T", "pop" => pop, "centroid_z" => Float64.(z), "live.cell.speed" => x) for m in 1:3])
    t = LeadTable(df; replicates = Dict("u$m" => "M$m" for m in 1:3))
    c = _lead_pops()
    ch = lead_match(t, c, "centroid_z")
    # raw: b = mean(4, 6, 5, 5, 5) = 5, a = mean(1, 2, 3, 2) = 2
    @test ch.numbers["effect"] ≈ 2.8 && ch.numbers["kept"] ≈ 2.8 / 3 && ch.numbers["share"] ≈ 6 / 9
    @test string(ch.status) == "passed"
    # a nuisance that is the same everywhere takes nothing away
    t.cells[!, "flat"] .= 1.0
    @test lead_match(t, c, "flat").numbers["kept"] ≈ 1
    # …and one that separates the sides completely leaves nothing to compare: an open question
    t.cells[!, "apart"] = [p == "/a" ? 0.0 : 1.0 for p in t.cells.pop]
    @test string(lead_match(t, c, "apart").status) == "notRun" && occursin("both sides", lead_match(t, c, "apart").note)
    # between groups: thirds of all cells, mouse means within each. Low third: A 1, 1, 1 against B 4, 4, 4;
    # middle: A 2, 2, 2 against B 3, 3, 3; high: A only. Equal cells per third and side → (3 + 1) / 2 = 2
    rows = [(u, z, x) for (m, u) in enumerate(["a1", "a2", "a3"]) for (z, x) in ((0.0, 1.0), (5.0, 2.0), (9.0, 30.0))]
    append!(rows, [(u, z, x) for u in ["b1", "b2", "b3"] for (z, x) in ((0.0, 4.0), (5.0, 3.0))])
    g = LeadTable(DataFrame("uID" => first.(rows), "value_name" => "T", "pop" => "/a", "centroid_z" => getindex.(rows, 2), "live.cell.speed" => last.(rows));
                  replicates = Dict(u => u for u in unique(first.(rows))), groups = Dict(u => uppercase(u[1:1]) for u in unique(first.(rows))))
    m = lead_match(g, lead_contrast(measure = "live.cell.speed", pops = ["T/a"], groups = ["A", "B"]), "centroid_z")
    @test m.numbers["effect"] ≈ 2 && m.numbers["share"] ≈ 12 / 15
    @test string(m.status) == "failed"            # the raw effect is 3.5 − 11 = −7.5, the other way round
end

@testset "leads: agree and one out" begin
    # each mouse's own difference, given
    function paired(d)
        n = length(d)
        df = DataFrame("uID" => repeat(["u$i" for i in 1:n], inner = 2), "value_name" => "T", "pop" => repeat(["/a", "/b"], n),
                       "live.cell.speed" => reduce(vcat, [[10.0 + i, 10.0 + i + d[i]] for i in 1:n]))
        lead_compare(LeadTable(df; replicates = Dict("u$i" => "M$i" for i in 1:n)), _lead_pops())
    end
    even = [1.0, 1.1, 0.9, 1.2, 1.0, 1.1, 0.9]
    @test _lead_status(paired(even), "agree") == "passed" && _lead_status(paired(even), "oneOut") == "passed"
    odd = paired(vcat(0.1 * even, 8.0))              # one mouse carries it, all eight agree
    @test odd.n_agree == 8 && _lead_status(odd, "agree") == "passed"
    ch = _lead_check(odd, "oneOut")
    @test string(ch.status) == "failed" && ch.numbers["without"] == "M8"
    @test ch.numbers["kept"] ≈ mean(0.1 * even) / odd.effect
    @test _lead_verdict(odd) == "failed"
    # up to six all have to agree, from seven on all but one
    @test _lead_status(paired(vcat(even[1:5], -0.1)), "agree") == "failed"
    @test _lead_status(paired(vcat(even[1:6], -0.1)), "agree") == "passed"
    @test _lead_status(paired(vcat(even[1:6], -0.1, -0.1)), "agree") == "failed"
    @test paired(vcat(even[1:6], 0.0)).n_agree == 6              # no difference agrees with nothing

    # unpaired: how many mice one line puts on their own group's side
    function unpaired(a, b)
        us = vcat(["a$i" for i in eachindex(a)], ["b$i" for i in eachindex(b)])
        df = DataFrame("uID" => us, "value_name" => "T", "pop" => "/a", "live.cell.speed" => Float64.(vcat(a, b)))
        lead_compare(LeadTable(df; replicates = Dict(u => u for u in us), groups = Dict(u => u[1:1] for u in us)),
                     lead_contrast(measure = "live.cell.speed", pops = ["T/a"], groups = ["a", "b"]))
    end
    @test unpaired([1, 2, 3], [4, 5, 6]).n_agree == 6
    @test unpaired([4, 5, 6], [1, 2, 3]).n_agree == 6            # downwards too
    r = unpaired([1, 2, 5], [4, 6, 7])
    @test r.n_agree == 5 && r.n_replicates == 6 && _lead_status(r, "agree") == "failed"
    @test _lead_status(unpaired([1, 2, 3, 6], [5, 7, 8, 9]), "agree") == "passed"       # 7 of 8
    @test _lead_status(unpaired([1, 2, 6, 6], [5, 5, 8, 9]), "agree") == "failed"       # 6 of 8
    @test unpaired([1, 2, 3], [4, 5, 900]).n_agree == 6          # one far-off mouse doesn't make the others disagree
    far = _lead_check(unpaired([1, 2, 3], [4, 5, 900]), "oneOut")
    @test string(far.status) == "failed" && far.numbers["without"] == "b3"
end

@testset "leads: the same way round at every level of another attribute" begin
    # /b is faster in the f mice only, by enough that the mean over all is up
    t = _lead_plant(5; speed = (rng, c) -> 10 + (c.mouse <= 4 ? 5c.b : -1.5c.b) + randn(rng))
    r = lead_compare(t, _lead_pops())
    ch = _lead_check(r, "otherLevels", "Sex")
    @test r.effect > 0 && string(ch.status) == "failed" && occursin("Sex m", ch.note)
    @test ch.numbers["effects"]["f"] > 4 && ch.numbers["effects"]["m"] < -1
    # one level only, or a level with one mouse, or no other attribute: it could not run
    status(levels) = (r = lead_compare(LeadTable(t.cells; replicates = t.replicates, levels), _lead_pops()); _lead_check(r, "otherLevels"))
    @test string(status(["Sex" => Dict(u => "f" for u in keys(t.replicates))]).status) == "notRun"
    @test string(status(Pair{String,Dict{String,String}}[]).status) == "notRun"
    lone = status(["Sex" => Dict(u => m == "M8" ? "m" : "f" for (u, m) in t.replicates)])
    @test string(lone.status) == "passed" && lone.numbers["skipped"] == ["m"]
    # a panel imaged on its own day can't be looked at within a day
    day = Dict(u => g == "A" ? "d1" : "d2" for (u, g) in t.groups)
    ra = lead_compare(LeadTable(t.cells; t.replicates, t.groups, levels = ["Date" => day]),
                      lead_contrast(measure = "live.cell.speed", pops = ["T/a"], groups = ["A", "B"]))
    @test _lead_status(ra, "otherLevels", "Date") == "notRun" && length(lead_open_questions(ra)) >= 1
end

@testset "leads: which replicates count" begin
    t = _lead_plant(6; mice = 5, movies = 1)
    c = _lead_pops()
    without(f) = LeadTable(t.cells[.!f.(t.cells.uID, t.cells.pop), :]; t.replicates, t.groups)
    # partly paired: the mice that hold both, the others named
    r = lead_compare(without((u, p) -> (u == "m1_1" && p == "/a") || (u == "m2_1" && p == "/b")), c)
    @test r.pairing == :partial && r.n == (3, 3) && r.replicates_left_out == ["M1", "M2"]
    @test length(r.values) == 8                                   # …and still shown
    @test occursin("Only 2 replicate(s) hold both", _lead_reason(() ->
        lead_compare(without((u, p) -> u in ("m1_1", "m2_1", "m3_1") && p == "/a"), c)))
    # an image the design gives no replicate is left out and named, not counted as a mouse of its own
    reps = filter(p -> first(p) != "m4_1", t.replicates)
    r = lead_compare(LeadTable(t.cells; replicates = reps), c)
    @test r.images_dropped == ["m4_1"] && r.n == (4, 4) && !any(v -> v.replicate in ("M4", "m4_1"), r.values)
    # three per group when not paired: 3 of A, 2 of B
    ca = lead_contrast(measure = "live.cell.speed", pops = ["T/a"], groups = ["A", "B"])
    @test occursin("B has 2 replicate(s)", _lead_reason(() -> lead_compare(t, ca)))
    @test occursin("No replicate has a value", _lead_reason(() -> lead_compare(t, _lead_pops(; pops = ["T/a", "T/zzz"]))))
    @test occursin("No measure \"nope\"", _lead_reason(() -> lead_compare(t, _lead_pops("nope"))))
    # what kind of refusal: only the last three say something about the data
    @test _lead_code(() -> lead_contrast(measure = " ", pops = ["T/a", "T/b"])) == "request"
    @test _lead_code(() -> lead_compare(t, ca)) == _lead_code(() -> lead_compare(t, _lead_pops(; pops = ["T/a", "T/zzz"]))) == "replicates"
    @test _lead_code(() -> lead_compare(t, _lead_pops("nope"))) == "measure"
    # enough mice hold the cells and too few the measure: the measure is short, not the mice
    some = copy(t.cells); some[.!in.(some.uID, Ref(["m1_1", "m2_1"])), "live.cell.speed"] .= NaN
    held(; kw...) = LeadTable(some; t.replicates, t.groups, images = collect(keys(t.replicates)), kw...)
    @test _lead_code(() -> lead_compare(held(), c)) == "measure"
    @test startswith(_lead_reason(() -> lead_compare(held(), c)), "Only 2 of the 5 replicates with both T/a and T/b have live.cell.speed for both")
    @test _lead_code(() -> lead_compare(held(; lacking = Dict("T/a" => ["m3_1", "m4_1", "m5_1"])), c)) == "replicates"
    # the same rule when no image has the measure on both sides
    none = copy(t.cells); none[none.pop .== "/b", "live.cell.speed"] .= NaN
    within(df) = () -> Cecelia._lead_same_movies(df, c, t.replicates)
    @test _lead_code(within(none)) == "measure"
    two_mice = none[in.(none.uID, Ref(["m1_1", "m2_1"])), :]
    @test _lead_code(within(two_mice)) == "replicates" && occursin("Only 2 replicate(s) hold both", _lead_reason(within(two_mice)))
    # the images without a side's population: for groups, of that group's own images
    named(; kw...) = LeadTable(t.cells; t.replicates, t.groups, images = sort!(collect(keys(t.replicates))), kw...)
    r = lead_compare(named(; lacking = Dict("T/a" => ["m2_1", "m1_1"])), c)
    @test r.images_of == (5, 5) && r.images_lacking == (["m1_1", "m2_1"], String[])
    t6 = _lead_plant(6; mice = 6, movies = 1)
    r = lead_compare(LeadTable(t6.cells; t6.replicates, t6.groups, images = collect(keys(t6.replicates)), lacking = Dict("T/a" => ["m2_1"])), ca)
    @test r.images_of == (3, 3) && r.images_lacking == (String[], ["m2_1"])
    # a percentage needs a measure whose zero means none
    @test lead_compare(t, _lead_pops("centroid_z")).percent === nothing
    t.cells[1, "live.cell.speed"] = -1.0
    @test lead_compare(t, c).percent === nothing
end

@testset "leads: which measures belong together" begin
    rel(a, b; channels = ["CD4", "CD8"]) = lead_measures_related(a, b; channels)
    for (a, b, want) in [("live.cell.speed", "live.track.speed", true), ("live.track.speed", "live.cell.speed.mean", true),
                         ("live.cell.angle", "live.track.straightness", true), ("live.track.duration", "live.track.trackLength", true),
                         ("live.track.duration", "live.cell.speed", false), ("area", "surface_area", true), ("area", "sphericity", true),
                         ("area", "live.cell.speed", false), ("area", "CD4", false), ("CD4", "nuc_CD4", true), ("CD4.mean", "af_cd4", true),
                         ("CD4", "CD8", false), ("flow.cell.contact#T_qc", "live.cell.min_distance#T_qc", true),
                         ("flow.cell.contact#A", "flow.cell.contact#B", false), ("live.cell.approach#A", "live.cell.speed", true),
                         ("centroid_z", "live.cell.speed", false), ("centroid_z", "centroid_x", false),
                         ("area.sum", "live.track.duration", true), ("area.mean", "live.track.duration", false),
                         ("my.score", "area", nothing), ("my.score", "my.score", true)]
        @test rel(a, b) === want
        @test rel(b, a) === want
    end
    built(col, m) = Cecelia.lead_built_from(col, m; channels = ["CD4"])
    @test built("area", "area") && built("surface_area", "area") && built("live.track.duration", "num_cells")
    @test built("area", "sphericity") === false                 # a shape can still be matched for size
    @test built("live.track.duration", "live.track.trackLength") === false     # …and a path for its duration
    @test built("live.track.trackLength", "live.track.duration") === true
    @test built("area", "my.score") === nothing
end

@testset "leads: a difference by definition is refused, an unknown one is an open question" begin
    t = _lead_plant(7)
    with(definition; sources = String[], cells = t.cells) =
        LeadTable(cells; t.replicates, t.groups, t.nuisances, t.levels, definition, sources)
    c = _lead_pops()
    @test occursin("differ by definition", _lead_reason(() -> lead_compare(with(["CD4", "live.track.speed"]), c)))
    @test _lead_status(lead_compare(with(["area"]), c), "definition") == "passed"
    r = lead_compare(with(["my.score"]), c)
    @test _lead_status(r, "definition") == "notRun" && _lead_check(r, "definition") in lead_open_questions(r)
    @test occursin("my.score", _lead_check(r, "definition").note)
    @test _lead_check(r, "definition").numbers["unknown"] == ["my.score"]
    # by what the compared measure is made of
    @test occursin("differ by definition", _lead_reason(() -> lead_compare(with(["live.cell.angle"]; sources = ["live.cell.speed"]), c)))
    # one population between groups is gated the same way in both: nothing by definition
    ca = lead_contrast(measure = "live.cell.speed", pops = ["T/a"], groups = ["A", "B"])
    # (a definition is given for groups only when the gate is not the same on every image: an open question)
    @test !any(ch -> string(ch.check) == "definition", lead_compare(with(String[]), ca).checks)
    @test _lead_status(lead_compare(with(["live.cell.speed"]), ca), "definition") == "notRun"
    @test _lead_status(lead_compare(with(["area"]), ca), "definition") == "passed"
    # the nuisance that is the measure, or built from it, is skipped and says so
    rs = lead_compare(t, _lead_pops("area"))
    @test _lead_status(rs, "matched", "size") == "notRun" && occursin("size is area", _lead_check(rs, "matched", "size").note)
    # an unknown measure that size takes away: size may be made of it, so open, not failed
    sized = _lead_plant(4; n = 200, area = (rng, b) -> 100 + 15b + 15randn(rng), speed = (rng, c) -> 0.1c.area + 0.5randn(rng))
    sized.cells[!, "my.score"] = sized.cells[!, "live.cell.speed"]
    ch = _lead_check(lead_compare(sized, _lead_pops("my.score")), "matched", "size")
    @test string(ch.status) == "notRun" && ch.numbers["kept"] < 0.5 && occursin("not known", ch.note)
end

@testset "leads: Holm, and what more comparisons can do" begin
    # by hand: sorted 0.005×4 = 0.02, 0.01×3 = 0.03, 0.03×2 = 0.06, 0.04×1 = 0.04 → raised to 0.06
    @test Cecelia._holm([0.01, 0.04, 0.03, 0.005]) ≈ [0.03, 0.06, 0.06, 0.02]
    @test Cecelia._holm([0.6, 0.7]) == [1.0, 1.0] && isempty(Cecelia._holm(Float64[]))
    row(k, p, holds = true) = Dict("key" => k, "p" => p, "holds" => holds)
    v(rows, k) = string(lead_verdicts(rows)[k].verdict)
    rows = [row("a", 0.01), row("b", 0.04), row("c", 0.03), row("d", 0.005)]
    @test [v(rows, k) for k in ("a", "b", "c", "d")] == ["lead", "maybe", "maybe", "lead"]
    @test lead_verdicts(rows)["a"].n_contrasts == 4 && lead_verdicts(rows)["a"].p_adjusted ≈ 0.03
    # a failed one is out but still counts as a comparison made
    @test v([row("a", 0.001, false), row("b", 0.03)], "a") == "failed" && v([row("a", 0.001, false), row("b", 0.03)], "b") == "lead"
    @test v([row("a", 0.04, false), row("b", 0.03)], "b") == "maybe"
    # asking again on the same data counts once, also with the sides swapped (a last digit apart); after the data
    # changed both count, and the latest is judged; no p counts as 1
    @test lead_verdicts([row("a", 0.03), row("a", 0.03)])["a"].n_contrasts == 1
    @test lead_verdicts([row("a", 0.03), row("a", 0.03 + 1e-16)])["a"].n_contrasts == 1
    @test lead_verdicts([row("a", 0.3), row("a", 0.03)])["a"].p_adjusted ≈ 0.06 && v([row("a", 0.3), row("a", 0.03)], "a") == "maybe"
    @test v([row("a", 0.3), row("a", 0.01)], "a") == "lead" && v([row("a", 0.01), row("a", 0.3)], "a") == "failed"
    # a maybe is clear alone and not after the count; not clear alone is no maybe, however few were made
    @test v([row("a", 0.058)], "a") == "failed" && v([row("a", 0.05)], "a") == "failed" && v([row("a", 0.049), row("b", 0.9)], "a") == "maybe"
    @test v([row("a", nothing)], "a") == "failed" && v([row("a", NaN)], "a") == "failed"
    # adding contrasts, strong or null, never promotes a maybe
    rng = MersenneTwister(11)
    for _ in 1:200
        base = [row("k$i", 0.1rand(rng)^2) for i in 1:rand(rng, 2:15)]
        more = vcat(base, [row("x$i", rand(rng) < 0.5 ? 1e-9 : rand(rng)) for i in 1:rand(rng, 1:20)])
        a, b = lead_verdicts(base), lead_verdicts(more)
        @test all(k -> b[k].p_adjusted >= a[k].p_adjusted - 1e-12 && !(string(a[k].verdict) == "maybe" && string(b[k].verdict) == "lead"), keys(a))
    end
end

@testset "leads: read from a project" begin
    # six copies of the committed tracked movie as six mice of two panels: real cells and tracks through the
    # real readers. Each mouse's speeds are scaled a little, and the cells right of the middle are planted 40 % faster.
    _lead_project() do proj, set
        mid = 0.0
        for (k, img) in enumerate(set._images)
            p = img_label_props_path(img, "B")
            df = label_props(p) |> as_df
            mid = Float64(sort(df.centroid_x)[nrow(df) ÷ 2])
            f = 1 + 0.03k
            label_props(p) |> add_obs(DataFrame("label" => df.label, "live.cell.speed" => f .* df[!, "live.cell.speed"] .* ifelse.(df.centroid_x .> mid, 1.4, 1.0))) |> save!
            half(v) = (w = sort!(filter(isfinite, Float64.(v))); w[length(w) ÷ 2])      # both sides of a cut hold cells
            quick, bright = half((label_props(p) |> as_df)[!, "live.cell.speed"]), half(df[!, "mean_intensity_2"])
            m = load_pop_tree(img; value_name = "B")
            gate(ch, lo, hi) = RectangleGate(ch, "centroid_y", LinearTransform(), LinearTransform(), lo, hi, -1e6, 1e6)
            add_pop!(m, "qc"; gate = RectangleGate("area", "mean_intensity_1", LinearTransform(), LinearTransform(), -1e9, 1e9, -1e9, 1e9))
            for (side, lo, hi) in (("left", -1e6, mid), ("right", mid + 1e-3, 1e6))
                add_pop!(m, side; parent = "/qc", gate = gate("centroid_x", lo, hi))
            end
            for (n, fun) in (("fast", "gt"), ("slow", "lte"))
                add_pop!(m, n; filter_measure = "live.cell.speed", filter_fun = fun, filter_values = quick)
                add_pop!(m, "big"; parent = "/$n", filter_measure = "area", filter_fun = "gt", filter_values = 0.0)
            end
            k > 1 && add_pop!(m, "some"; gate = gate("centroid_x", -1e6, mid))      # not drawn on the first movie
            add_pop!(m, "notfast"; boolean_op = "and", boolean_pops = String[], boolean_not = ["/fast"])
            add_pop!(m, "bright"; filter_measure = "mean_intensity_2", filter_fun = "gt", filter_values = bright)
            add_pop!(m, "dim"; filter_measure = "mean_intensity_2", filter_fun = "lte", filter_values = bright)
            save_pop_tree!(m, img)
            tc = load_pop_tree(img; value_name = "B", pop_type = "trackclust")
            for (n, id) in (("Scanning", 0), ("Directed", 1))
                add_pop!(tc, n; filter_measure = "clusters.movement", filter_fun = "in", filter_values = [id])
            end
            save_pop_tree!(tc, img)
        end
        design = _lead_design_of
        cells(measure, a, b; kw...) = lead_contrast(; measure, pops = ["B/$a", "B/$b"], kw...)
        c = cells("live.cell.speed", "qc/left", "qc/right")

        # what has to be there first
        @test occursin("no design yet", _lead_reason(() -> lead_compare(set, c)))
        set_experiment_design!(proj, set, design(status = "inferred"))
        @test occursin("only suggested", _lead_reason(() -> lead_compare(set, c)))
        set_experiment_design!(proj, set, design(parents = String[]))
        @test occursin("names no replicate", _lead_reason(() -> lead_compare(set, c)))
        set_experiment_design!(proj, set, design(status = "inferred", mode = "exploratory"))
        @test lead_compare(set, c) isa LeadComparison
        set_experiment_design!(proj, set, design())

        imgs, uids = set._images, set.image_uids
        plot(c, targets, attr) = plot_summary_data(imgs, uids, c.pop_type, targets, "points"; scope = attr === nothing ? :summarised : :per_image,
            granularity = c.granularity, measure = c.measure, stat_unit = :image, unit_map = design_replicates(imgs, uids, ["Date", "Mouse"]),
            attr_map = attr, raw_points = true)
        side(r, k) = Dict(v.replicate => v.value for v in r.values if v.side == k)
        r = lead_compare(set, c)
        pr = plot(c, [("B", "/qc/left"), ("B", "/qc/right")], nothing)
        for (k, sid) in enumerate(["B/qc/left", "B/qc/right"])
            s = only(s for s in pr["series"] if s["pop"] == sid)
            @test length(s["points"]) == 6 && Dict(zip(s["pointUnits"], s["points"])) == side(r, k)
        end
        # two populations that share cells: the comparison reads each whole, and so does a plot told to
        shared = cells("live.cell.speed", "qc/left", "qc")
        lim = lead_plot_limits(set, shared)
        @test lim.share && !lim.uneven && !lim.unplaced
        rs = lead_compare(set, shared)
        at(targets, chart = "points"; imgs = imgs, uids = uids, kw...) = plot_summary_data(imgs, uids, shared.pop_type, targets, chart; scope = :summarised,
            measure = "live.cell.speed", stat_unit = :image, unit_map = design_replicates(imgs, uids, ["Date", "Mouse"]), raw_points = true, kw...)
        pts(pr, sid) = (s = only(s for s in pr["series"] if s["pop"] == sid); Dict(zip(s["pointUnits"], s["points"])))
        both = [("B", "/qc/left"), ("B", "/qc")]
        whole = at(both; whole_pops = true)
        @test pts(whole, "B/qc/left") == side(rs, 1) && pts(whole, "B/qc") == side(rs, 2)
        # not told, a plot gives a shared cell to one of them, as before: `qc` is what `left` leaves
        @test pts(at(both), "B/qc/left") == side(rs, 1) && pts(at(both), "B/qc") != side(rs, 2)
        @test at(both) == at(both; whole_pops = false)
        # one read of all their cells where the populations are pooled: a shared cell never counts twice
        @test at(both, "histogram"; whole_pops = true, collapse_series = true) == at(both, "histogram"; collapse_series = true)
        # populations with nothing in common draw the same numbers either way, whatever the chart
        apart = [("B", "/qc/left"), ("B", "/qc/right")]
        for chart in ("points", "boxplot", "bar", "histogram", "count")
            @test isequal(at(apart, chart), at(apart, chart; whole_pops = true))
        end
        one = plot_summary_data(imgs[1], shared.pop_type, both, "boxplot"; measure = "live.cell.speed", whole_pops = true)
        alone = plot_summary_data(imgs[1], shared.pop_type, both[2:2], "boxplot"; measure = "live.cell.speed")
        @test isequal(only(s for s in one["series"] if s["pop"] == "B/qc"), only(alone["series"]))
        # the planted 40 % is found over six near-copies; depth, time and size don't carry it
        @test r.n == (6, 6) && r.effect > 0 && r.n_agree == 6 && r.p < 0.001
        @test Set(ch.at for ch in r.checks if string(ch.check) == "matched") == Set(["size", "depth", "time", "track duration"])
        @test Set(ch.at for ch in r.checks if string(ch.check) == "otherLevels") == Set(["Panel", "Date"])
        # a population not drawn on every movie: the mouse without it is left out, by name
        rs = lead_compare(set, cells("live.cell.speed", "some", "qc/right"))
        @test rs.n == (5, 5) && rs.pairing == :partial && rs.replicates_left_out == ["d1 × M1"]
        @test lead_compare(set, lead_contrast(measure = "live.track.speed", pops = ["B/some/_tracked", "B/qc/right/_tracked"], granularity = :track)).n == (5, 5)
        # two movies per mouse, the population drawn on one of them: both sides come from that movie alone, or the
        # movies' own difference (each is 3 % faster than the one before) would be in the effect
        for (k, img) in enumerate(set._images); img.attr["Pair"] = "P$(cld(k, 2))"; end
        set_experiment_design!(proj, set, design(parents = ["Pair"], group = String[]))
        two = lead_compare(set, cells("live.cell.speed", "some", "qc/right"))
        alone = label_props(set._images[2]; value_name = "B") |> as_df
        right = alone.centroid_x .> mid
        @test two.n == (3, 3) && isempty(two.replicates_left_out)
        @test two.images_of == (6, 6) && two.images_lacking == ([set._images[1].uid], String[])     # no refusal, so it says so
        @test lead_comparison_dict(two)["imagesLacking"] == [Dict("of" => 6, "uids" => [set._images[1].uid]), Dict("of" => 6, "uids" => String[])]
        @test only(v.value for v in two.values if v.side == 2 && v.replicate == "P1") ≈ sum(filter(isfinite, alone[right, "live.cell.speed"])) / count(isfinite, alone[right, "live.cell.speed"])
        @test lead_plot_limits(set, cells("live.cell.speed", "some", "qc/right")).uneven && lead_plot_limits(set, cells("area", "qc/left", "qc/right")) == (; uneven = false, one_sided = false, unplaced = false, share = false)
        # the plot told to leave that movie out has the comparison's values, and only then
        @test !lead_plot_limits(set, cells("live.cell.speed", "some", "qc/right")).one_sided
        ims, us = set._images, set.image_uids
        by_pair(; kw...) = Dict(s["pop"] => Dict(zip(s["pointUnits"], s["points"])) for s in plot_summary_data(ims, us, two.contrast.pop_type,
            [("B", "/some"), ("B", "/qc/right")], "points"; scope = :summarised, measure = "live.cell.speed", stat_unit = :image,
            unit_map = design_replicates(ims, us, ["Pair"]), raw_points = true, kw...)["series"])
        told = by_pair(shared_images = true, whole_pops = true)
        for (k, sid) in enumerate(["B/some", "B/qc/right"])
            @test told[sid] == Dict(v.replicate => v.value for v in two.values if v.side == k)
        end
        @test by_pair(whole_pops = true)["B/qc/right"]["P1"] != told["B/qc/right"]["P1"]
        # the same with the population drawn, but no cell in it
        m1 = load_pop_tree(set._images[1]; value_name = "B")
        add_pop!(m1, "some"; gate = RectangleGate("centroid_x", "centroid_y", LinearTransform(), LinearTransform(), -9e6, -8e6, -1e6, 1e6))
        save_pop_tree!(m1, set._images[1])
        empty_too = lead_compare(set, cells("live.cell.speed", "some", "qc/right"))
        @test [v.value for v in empty_too.values] == [v.value for v in two.values]
        @test empty_too.images_lacking == two.images_lacking
        del_pop!(m1, "/some"); save_pop_tree!(m1, set._images[1])
        set_experiment_design!(proj, set, design())
        @test lead_plot_limits(set, cells("live.cell.speed", "some", "qc/right")).one_sided      # M1 has one side: the plot would show it
        # each on movies the other lacks: no comparison of different mice as if they were two groups
        for (k, img) in enumerate(set._images)
            t = load_pop_tree(img; value_name = "B")
            add_pop!(t, k <= 3 ? "early" : "late"; gate = RectangleGate("centroid_x", "centroid_y", LinearTransform(), LinearTransform(), -1e6, 1e6, -1e6, 1e6)); save_pop_tree!(t, img)
        end
        @test occursin("No image has both", _lead_reason(() -> lead_compare(set, cells("area", "early", "late"))))
        # drawn on every movie and empty on all: cells the data lacks. Depth is there per cell: a limit of `compare`
        for img in set._images
            t = load_pop_tree(img; value_name = "B")
            add_pop!(t, "none"; gate = RectangleGate("centroid_x", "centroid_y", LinearTransform(), LinearTransform(), -9e6, -8e6, -1e6, 1e6)); save_pop_tree!(t, img)
        end
        @test _lead_code(() -> lead_compare(set, cells("area", "none", "qc/left"))) == "replicates"
        on_tracks(m) = () -> lead_compare(set, lead_contrast(measure = m, pops = ["B/qc/left/_tracked", "B/qc/right/_tracked"], granularity = :track))
        @test _lead_code(on_tracks("centroid_z.mean")) == "level" && occursin("the set has centroid_z on cells", _lead_reason(on_tracks("centroid_z.mean")))
        @test _lead_code(on_tracks("centroid_x.mean")) == "level"      # there per cell, and never offered
        @test _lead_code(on_tracks("nope")) == "measure"
        # between groups, sizes in pixels and depth need the same unit in every image
        between(m) = lead_contrast(measure = m, pops = ["B/qc"], groups = ["A", "B"])
        metas = [deepcopy(i.meta) for i in set._images]
        @test lead_compare(set, between("area")) isa LeadComparison && lead_compare(set, between("centroid_z")) isa LeadComparison
        set._images[6].meta["PhysicalSizeX"] = 0.5; set._images[6].meta["PhysicalSizeY"] = 0.5
        @test occursin("differ in pixel size", _lead_reason(() -> lead_compare(set, between("area"))))
        @test lead_compare(set, cells("area", "qc/left", "qc/right")) isa LeadComparison         # within a movie it is one unit
        rv = lead_compare(set, between("live.cell.speed"))
        @test _lead_status(rv, "matched", "size") == "notRun" && _lead_status(rv, "matched", "depth") != "notRun"
        delete!(set._images[6].meta, "PhysicalSizeZ")
        @test occursin("can't be compared between groups", _lead_reason(() -> lead_compare(set, between("centroid_z"))))
        @test !("centroid_z" in only(o.measures for o in lead_measures(set) if o.segmentation == "B" && o.granularity == :cell))
        for (i, m0) in zip(set._images, metas); i.meta = m0; end
        # a track plot of it skips the movie without it
        @test Set(pop_df(set._images, uids, "live", ["/some/_tracked"]; value_name = "B", granularity = :track).uID) == Set(uids[2:end])
        # what can be asked at all: no code, no id, the channels by the names they are compared under
        offers = Dict(o.granularity => o.measures for o in lead_measures(set) if o.segmentation == "B")
        @test "live.cell.speed" in offers[:cell] && "centroid_z" in offers[:cell] && "live.track.speed" in offers[:track]
        @test !any(m -> m in ("track_id", "label", "bbox-0") || startswith(m, "clusters.") || startswith(m, "live.cell.hmm."), vcat(values(offers)...))
        # a channel one movie lacks can't be compared, so it isn't offered; the others are
        chans = channel_names(set._images[end]; value_name = "B"); named = deepcopy(set._images[end].im_channel_names)
        offered_channels() = intersect(only(o.measures for o in lead_measures(set) if o.segmentation == "B" && o.granularity == :cell), chans)
        @test offered_channels() == chans
        for (k, v) in set._images[end].im_channel_names; v isa AbstractVector && (v[1] = "Other"); end
        try
            @test offered_channels() == chans[2:end]
            why = _lead_reason(() -> lead_compare(set, cells(chans[1], "qc/left", "qc/right")))
            @test why == "$(chans[1]) is not on every image, or is there twice, so it can't be used"      # names the measure, no image ids
        finally
            set._images[end].im_channel_names = named
        end
        @test lead_plot_limits(set, cells("area", "qc", "qc/left")).share && !lead_plot_limits(set, cells("area", "qc/left", "qc/right")).share
        # told apart by position, under a size gate both share
        @test _lead_check(r, "definition").numbers["definedBy"] == ["centroid_x", "centroid_y"]
        @test _lead_status(r, "definition") == "passed"
        @test _lead_status(lead_compare(set, cells("area", "qc/left", "qc/right")), "definition") == "passed"   # /qc is on size, for both

        # groups, on tracks, by a channel's raw column
        ca = lead_contrast(measure = "live.track.speed", pops = ["B/_tracked"], groups = ["A", "B"], granularity = :track)
        ra = lead_compare(set, ca)
        amap = image_attr_groups(imgs, uids, ["Panel"])
        pa = plot(ca, [("B", "/_tracked")], amap)
        for (k, g) in enumerate(["A", "B"])
            s = only(s for s in pa["series"] if s["uID"] == g)
            @test sort(s["points"]) == sort(collect(values(side(ra, k)))) && length(s["points"]) == 3
        end
        @test ra.contrast.attr == ["Panel"]
        @test Set(ch.at for ch in ra.checks if string(ch.check) == "matched") == Set(["size", "depth", "time", "track duration"])
        @test [ch.at for ch in ra.checks if string(ch.check) == "otherLevels"] == ["Date"]
        @test occursin("No image has Panel \"C\"", _lead_reason(() -> lead_compare(set, lead_contrast(measure = "area", pops = ["B/qc"], groups = ["A", "C"]))))
        rc = lead_compare(set, cells("mean_intensity_1", "qc/left", "qc/right"))
        @test rc.contrast.measure == "ch1" && rc.key == lead_compare(set, cells("ch1", "qc/right", "qc/left")).key

        ra_all(set) = lead_compare(set, lead_contrast(measure = "live.cell.speed", pops = ["B/_tracked"], groups = ["A", "B"]))
        # populations that share cells: the same numbers whichever is named first
        ab, ba = lead_compare(set, cells("area", "fast", "bright")), lead_compare(set, cells("area", "bright", "fast"))
        @test ab.key == ba.key && isequal(ab.p, ba.p) && ab.effect == -ba.effect && side(ab, 1) == side(ba, 2)
        # a position is compared in µm where every image has a pixel size
        rx = lead_compare(set, cells("centroid_z", "fast", "slow"))
        @test img_is_calibrated(imgs[1]) && side(rx, 1)[design_replicates(imgs, uids, ["Date", "Mouse"])[uids[1]]] ≈ mean(pop_df(imgs[1], "live", ["/fast"]; value_name = "B", pop_cols = ["area"], centroids = :physical).centroid_z)

        # one population gated differently per image, compared between panels on what the gate is on
        rg = lead_compare(set, lead_contrast(measure = "live.cell.angle", pops = ["B/fast"], groups = ["A", "B"]))
        @test _lead_status(rg, "definition") == "notRun" && occursin("not the same way on every image compared", _lead_check(rg, "definition").note)
        @test !any(ch -> string(ch.check) == "definition", ra_all(set).checks)

        # the reader gives a shared cell to the population listed first, also when the other order was just read
        for (first_, second_) in (("/fast", "/bright"), ("/bright", "/fast"))
            alone = nrow(pop_df(imgs, uids, "live", [first_]; value_name = "B", pop_cols = ["area"]))
            both = pop_df(imgs, uids, "live", [first_, second_]; value_name = "B", pop_cols = ["area"])
            @test count(==(first_), both.pop) == alone
        end

        # by definition: gated on cell speed and compared on it or on track speed, below the gate, by a "not"
        # gate, by another marker's own channel, and by a clustering run on the measure
        refused(c) = occursin("by definition", _lead_reason(() -> lead_compare(set, c))) && _lead_code(() -> lead_compare(set, c)) == "definition"
        @test _lead_code(() -> lead_compare(set, cells("no.such", "qc/left", "qc/right"))) == "measure"
        @test refused(cells("live.cell.speed", "fast", "slow"))
        @test refused(cells("live.track.speed", "fast", "slow"; granularity = :track))
        @test refused(cells("live.cell.speed", "fast/big", "slow/big"))
        @test refused(cells("live.cell.angle", "fast", "notfast"))
        @test refused(cells("ch2", "bright", "dim")) && lead_compare(set, cells("ch3", "bright", "dim")) isa LeadComparison
        clusters(m) = lead_contrast(measure = m, pops = ["B/Scanning", "B/Directed"], granularity = :track, pop_type = "trackclust")
        @test refused(clusters("live.track.asphericity")) && refused(clusters("live.cell.speed.mean"))
        @test lead_compare(set, clusters("area.mean")) isa LeadComparison
        # the other direction: tracks gated on track speed, compared on cell speed
        for img in imgs
            tg = load_pop_tree(img; value_name = "B", pop_type = "track")
            v = sort((label_props(img_track_props_path(img, "B")) |> as_df)[!, "live.track.speed"])
            add_pop!(tg, "quick"; filter_measure = "live.track.speed", filter_fun = "gt", filter_values = v[length(v) ÷ 2])
            add_pop!(tg, "calm"; filter_measure = "live.track.speed", filter_fun = "lte", filter_values = v[length(v) ÷ 2])
            save_pop_tree!(tg, img)
        end
        # a class of tracks ("mostly fast/big") is made of the populations it chooses between, at every level
        cm = load_pop_tree(imgs[1]; value_name = "B")
        add_pop!(cm, "mostly fast"; track_class_of = "/fast")
        @test issubset(["live.cell.speed", "area", "ch2", "centroid_x"], Cecelia._lead_defining_columns(imgs[1], "B", cm, "/mostly fast"))
        @test refused(lead_contrast(measure = "live.cell.speed", pops = ["B/quick", "B/calm"], pop_type = "track"))
        # …and is cut differently where the majority a track needs is (stored on the parent)
        add_pop!(cm, "mostly big"; parent = "/fast", track_class_of = "/fast/big")
        stricter = deepcopy(cm); stricter.pops["/fast"].track_class = Dict{String,Any}("threshold" => 0.8)
        same_cut(n) = Cecelia._lead_same_cut("/fast/mostly big", "B", (imgs[1], cm), (imgs[2], n); track = false)
        @test same_cut(deepcopy(cm)) && !same_cut(stricter)
        # a run that recorded no features: not known, so an open question
        for img in imgs; rm(Cecelia._clustfeatures_path(img_track_props_path(img, "B"))); end
        @test _lead_status(lead_compare(set, clusters("live.track.asphericity")), "definition") == "notRun"
        # an HMM state is made of what its model was fitted on
        hmm = "live.cell.hmm.state.movement"
        @test Cecelia._lead_source_columns(imgs[1], "B", hmm * ".1") == [hmm * ".1"]
        Cecelia.put_props_sidecar_entry!(Cecelia.hmm_fit_path(img_label_props_path(imgs[1], "B")), "movement",
                                         Dict{String,Any}("modelMeasurements" => ["live.cell.speed", "mean_intensity_0"]))
        @test Cecelia._lead_source_columns(imgs[1], "B", hmm * ".1") == ["live.cell.speed", "ch0"]
        @test sort(Cecelia._lead_source_columns(imgs[1], "B", "popfrac:/fast/big")) == ["area", "live.cell.speed"]

        # a further measure to match for, and the ones that can't be
        @test lead_match(set, c, "sphericity") isa LeadCheck && haskey(lead_match(set, c, "sphericity").numbers, "kept")
        @test string(lead_match(set, c, "live.cell.angle").status) == "notRun"
        # names that match nothing
        @test occursin("No included image has a population \"B/nope\"", _lead_reason(() -> lead_compare(set, cells("area", "qc/left", "nope"))))
        @test occursin("No included image has a segmentation \"X\"", _lead_reason(() -> lead_compare(set, lead_contrast(measure = "area", pops = ["X/a", "X/b"]))))
        @test occursin("No measure", _lead_reason(() -> lead_compare(set, cells("nope", "qc/left", "qc/right"))))
        @test occursin("holds codes", _lead_reason(() -> lead_compare(set, cells("track_state", "qc/left", "qc/right"))))
        # an excluded image is not compared
        imgs[6].included = false
        @test lead_compare(set, c).n == (5, 5)
    end
end
