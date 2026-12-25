using Test
using MetriplecticDG
using LinearAlgebra
using SparseArrays

@testset "MetriplecticDG.jl" begin
    include("test_basis.jl")
    include("test_quadrature.jl")
    include("test_geometry.jl")
    include("test_mesh.jl")
    include("test_mass_matrix.jl")
    include("test_projection.jl")
    include("test_differentiation.jl")
    include("test_dg_discretization.jl")
    include("test_tensor.jl")
    include("test_verdict.jl")
    include("test_global_assembly.jl")
    include("test_lifting.jl")
    include("test_product_mesh.jl")
    include("test_product_operators.jl")
    include("test_domains_fluxes.jl")
    include("test_functionals.jl")
    include("test_landau_bracket.jl")
    include("test_brackets.jl")
    include("test_homogeneous_landau_2v.jl")
    include("test_vlasov_oracle.jl")
    include("test_metriplectic_1d2v.jl")
    include("test_vlasov_1d2v_oracle.jl")
end
