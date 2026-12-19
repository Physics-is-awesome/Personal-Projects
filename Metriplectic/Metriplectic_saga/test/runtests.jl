using Test
using MetriplecticDG
using LinearAlgebra

@testset "MetriplecticDG.jl" begin
    include("test_basis.jl")
    include("test_quadrature.jl")
    include("test_geometry.jl")
    include("test_mass_matrix.jl")
    include("test_projection.jl")
    include("test_differentiation.jl")
end
