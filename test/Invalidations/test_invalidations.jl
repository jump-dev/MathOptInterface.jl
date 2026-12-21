# Copyright (c) 2017: Miles Lubin and contributors
# Copyright (c) 2017: Google Inc.
#
# Use of this source code is governed by an MIT-style license that can be found
# in the LICENSE.md file or at https://opensource.org/licenses/MIT.

module TestInvalidations

using Test

@testset "Import invalidations" begin
    # Load MOI's direct dependencies before measuring its first import.
    script = """
    import CodecBzip2, CodecZlib, ForwardDiff, JSON, LinearAlgebra
    import MutableArithmetics, NaNMath, OrderedCollections, PrecompileTools
    import Printf, SparseArrays, SpecialFunctions, Test
    using SnoopCompileCore
    invs = @snoop_invalidations import MathOptInterface
    import SnoopCompile
    trees = SnoopCompile.invalidation_trees(invs)
    show(stderr, MIME"text/plain"(), trees)
    println(stderr)
    println(sum(SnoopCompile.countchildren, trees; init = 0))
    """
    project = dirname(Base.active_project())
    cmd = `$(Base.julia_cmd()) --startup-file=no --code-coverage=none
           --project=$project -e $script`
    @test parse(Int, readchomp(cmd)) == 0
end

end  # module
