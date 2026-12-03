using Test
using Argus
using JuliaSyntax
using JuliaSyntax: source_location, filename, kind, @K_str, is_leaf, ParseError, flags

include("bindings.jl")
include("pattern.jl")
include("comment-pattern.jl")
include("syntax-class.jl")
include("rules.jl")

@testset "no show methods on types" begin
    # `show(::IO, ::Type{T})` invalidates compiled code that shows any type, in every loaded package.
    @test !any(method -> parentmodule(method) === Argus, methods(show, Tuple{IO, Type}))
end
