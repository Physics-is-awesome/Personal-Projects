"""
    MetriplecticDG

Modular Julia infrastructure for structure-preserving discretizations of
metriplectic dynamical systems.

Phase I provides foundational 1D DG numerical infrastructure:
- Legendre polynomial basis on `[-1, 1]`
- Gauss–Legendre quadrature
- Affine 1D geometry mappings
- Local mass matrices
- Local L2 projection
- Reference/physical differentiation operators

## Mathematical conventions

- Reference interval: `[-1, 1]`.
- Legendre normalization: `P_n(1) = 1`, with
  `∫_{-1}^{1} P_m P_n dξ = 2/(2n+1) δ_{mn}`.
- Affine physical mapping: `x(ξ) = (a+b)/2 + (b-a)/2 * ξ`, with Jacobian
  `J = dx/dξ = (b-a)/2`.

## Coefficient-space gradients vs. variational derivative coefficients

For a discrete functional `F(u_h)` represented by coefficients `u`, the
coefficient-space gradient is `∇_u F`. The coefficients of the variational
(L2) derivative `δF/δu` satisfy `M δ = ∇_u F`, i.e.
`δ = M^{-1} ∇_u F`. Phase I provides the mass-matrix solves needed for this
conversion but does not implement functional derivative infrastructure yet.
"""
module MetriplecticDG

using LinearAlgebra: SymTridiagonal, Symmetric, cholesky, ldiv!, mul!, eigen

# Core
include("Core/Interfaces.jl")

# Geometry
include("Geometry/Elements.jl")

# Discretization
include("Discretization/Quadrature/GaussLegendre.jl")
include("Discretization/Basis/Legendre.jl")
include("Discretization/MassMatrix.jl")
include("Discretization/Projection.jl")
include("Discretization/Differentiation.jl")

# Exports
export AbstractBasis1D, AbstractQuadratureRule1D
export degree, nnodes, npolys

export LineElement
export reference_to_physical, physical_to_reference
export jacobian, derivative_scale, element_length, endpoints

export GaussLegendreRule, gauss_legendre
export quadrature_nodes, quadrature_weights, map_to_interval, integrate

export LegendreBasis
export legendre_value, legendre_derivative
export evaluate, evaluate!, evaluate_derivative, evaluate_derivative!
export vandermonde, vandermonde!, derivative_vandermonde, derivative_vandermonde!

export LocalMassMatrix
export assemble_mass_matrix, local_mass_matrix
export mass_matrix_apply, mass_matrix_apply!
export mass_matrix_solve, mass_matrix_solve!

export project_l2, project_l2!
export evaluate_polynomial, reconstruct, reconstruct!

export reference_derivative_matrix, reference_derivative_matrix!
export physical_derivative_matrix, physical_derivative_matrix!
export differentiate_reference, differentiate_physical
export derivative_coefficients, derivative_coefficients!
export derivative_coefficients_physical, derivative_coefficients_physical!

end # module
