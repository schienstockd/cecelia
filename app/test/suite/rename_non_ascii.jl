# RESULT-REVIEW: result-4e770cd9
# Renaming or moving a population whose path has a non-ASCII character ("γδ": 2 characters, 4 bytes)
# rewrites its children, combination terms and `order` to the new path whole. The expected paths are the
# new parent path + "/" + the child's own name — by definition, not from the code.
@testset "rename / move: a non-ASCII path re-parents its subtree whole" begin
    m = PopulationTree(pop_type = "flow", value_name = "B")
    add_pop!(m, "γδ"; parent = ROOT, gate = RectangleGate("x", "y", 0, 10, 0, 10))
    add_pop!(m, "CD69+"; parent = "/γδ", gate = RectangleGate("x", "y", 0, 5, 0, 5))
    add_pop!(m, "notCD69"; parent = ROOT, boolean_op = "and", boolean_pops = String[],
             boolean_not = ["/γδ/CD69+"])
    @test rename_pop!(m, "/γδ", "gd") == "/gd"
    @test sort(pop_paths(m)) == ["/gd", "/gd/CD69+", "/notCD69"]
    @test m.pops["/gd/CD69+"].parent == "/gd" && m.pops["/gd/CD69+"].name == "CD69+"
    @test descendants(m, "/gd") == ["/gd/CD69+"]
    @test m.pops["/notCD69"].boolean_not == ["/gd/CD69+"]
    # and back: an ASCII prefix replaced by a non-ASCII one
    @test rename_pop!(m, "/gd", "γδT") == "/γδT"
    @test sort(pop_paths(m)) == ["/notCD69", "/γδT", "/γδT/CD69+"]
    @test m.pops["/notCD69"].boolean_not == ["/γδT/CD69+"]
end
