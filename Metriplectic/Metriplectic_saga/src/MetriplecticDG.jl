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
`δ = M^{-1} ∇_u F`. The functional layer implements this conversion together
with quadrature-functionals and exact gradients for entropy, kinetic energy,
and free energy; AVF/difference-quotient discrete gradients remain future work.
"""
module MetriplecticDG

using LinearAlgebra: SymTridiagonal, Symmetric, cholesky, ldiv!, mul!, eigen, eigvals, norm, dot
using SparseArrays: sparse, spdiagm

# Core
include("Core/Interfaces.jl")
include("Core/domains.jl")
include("Core/Verdict.jl")

# Diagnostics
include("Diagnostics/StructureReport.jl")

# Geometry
include("Geometry/Elements.jl")
include("Geometry/Mesh1D.jl")
include("Geometry/Connectivity.jl")
include("Geometry/BoundaryConditions.jl")
include("Geometry/ProductMesh1D1V.jl")
include("Geometry/ProductMesh1D2V.jl")

# Discretization
include("Discretization/Quadrature/GaussLegendre.jl")
include("Discretization/Basis/Legendre.jl")
include("Discretization/MassMatrix.jl")
include("Discretization/Projection.jl")
include("Discretization/Differentiation.jl")
include("Discretization/DGSpace.jl")
include("Discretization/DGField.jl")
include("Discretization/GlobalMassMatrix.jl")
include("Discretization/Traces.jl")
include("Discretization/NumericalFluxes.jl")
include("Discretization/WeakDerivative.jl")
include("Discretization/Lifting.jl")
include("Discretization/TensorQuadrature.jl")
include("Discretization/TensorProducts.jl")
include("Discretization/TensorOperators.jl")
include("Discretization/TensorDGSpace.jl")
include("Discretization/ProductFaces.jl")
include("Discretization/ProductDGSpace.jl")
include("Discretization/ProductOperators.jl")
include("Discretization/ProductDGSpace1D2V.jl")
include("Discretization/ProductOperators1D2V.jl")
include("Discretization/domain_fluxes.jl")

# Functionals
include("Functionals/entropy.jl")
include("Functionals/energy.jl")
include("Functionals/derivatives.jl")
include("Functionals/derivatives1d2v.jl")

# Models: Landau kernel and metriplectic bracket model
include("Models/Landau/kernel.jl")
include("Structures/poisson.jl")
include("Structures/metric.jl")
include("Structures/poisson1d2v.jl")
include("Structures/metric1d2v.jl")
include("Models/Landau/homogeneous_2v.jl")
include("Models/Metriplectic/bracket_model.jl")
include("Models/Metriplectic/bracket_model1d2v.jl")

# Models: Vlasov advection compatibility layer
include("Models/Vlasov/advection.jl")
include("Models/Vlasov/boundary.jl")
include("Models/Vlasov/advection1d2v.jl")

# Diagnostics (oracles last)
include("Diagnostics/oracle_1d1v.jl")
include("Diagnostics/bracket_report.jl")
include("Diagnostics/metriplectic_1d2v.jl")
include("Diagnostics/vlasov_oracle_1d2v.jl")

# Exports
export AbstractBasis1D, AbstractQuadratureRule1D
export degree, nnodes, npolys

export LineElement
export reference_to_physical, physical_to_reference
export jacobian, derivative_scale, element_length, endpoints

export Mesh1D, uniform_mesh
export ncells, nvertices, vertices, domain, element, elements, cell_centers, cell_widths

export InteriorFace, BoundaryFace, PeriodicFace, MeshConnectivity
export interior_faces, boundary_faces, periodic_faces, nfaces

export AbstractBoundaryCondition, PeriodicBC, DirichletBC, NeumannBC, OpenBC
export BoundaryConditions, isperiodic, build_connectivity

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

export DGSpace, DGField
export basis, quadrature, mesh, ndofs_per_cell, ndofs_total
export element_mass_matrix
export coefficients, cell_coeffs, cell_coeffs_copy, set_cell_coeffs!
export evaluate_at, project_field

export global_dof, global_dof_range, to_global_vector, from_global_vector
export global_mass_diagonal, assemble_global_mass
export global_mass_apply, global_mass_apply!, global_mass_solve, global_mass_solve!

export jump, average
export broken_gradient_matrix, face_lifting_matrix, lifting_matrix, dg_gradient_matrix

export left_trace, right_trace, trace_value
export interface_traces, boundary_trace

export AbstractNumericalFlux, CentralFlux, UpwindFlux, RusanovFlux
export numerical_flux

export weak_derivative, weak_derivative!, weak_derivative_rhs!

export Verdict, VERDICT_STATUSES
export numerical_verdict, report_symmetry, report_psd, report_nullspace
export StructureReport, add_verdict!, verdicts, has_violation

export TensorQuadratureRule, tensor_quadrature
export TensorLegendreBasis, tensor_vandermonde
export tensor_derivative_vandermonde_x, tensor_derivative_vandermonde_y
export evaluate_tensor
export tensor_mass_matrix, apply_tensor_mass
export TensorDGSpace, ndofs, degrees

export DOMAIN_TAGS, isdomain, domain_axis
export IntegralTerm, domain_groups
export BoundaryClosure, BoundaryClosureSet
export has_closure, closure, boundary_closure_value
export AbstractFlux, Central, Upwind
export FluxSelection, select_flux, has_flux, flux_keys, advection_flux
export AssemblyContext

export ProductMesh1D1V, uniform_product_mesh
export xmesh, vmesh, ncells_x, ncells_v
export ProductElement, phase_element, cell_index, cell_indices
export jacobian_x, jacobian_v, element_length_x, element_length_v, element_volume
export product_reference_to_physical, product_physical_to_reference
export ProductBoundaryConditions, axis_periodic
export PhaseInteriorFace, PhasePeriodicFace, PhaseBoundaryFace, ProductConnectivity
export xfaces, vfaces, axis
export validate_closures

export ProductDGSpace, ProductDGField, zero_field, cell_degrees
export evaluate_physical_at
export tensor_mass_diagonal, assemble_global_mass_quadrature
export x_face_trace_matrices, x_face_trace_plus, x_face_trace_minus
export v_face_trace_matrices, v_face_trace_plus, v_face_trace_minus
export x_face_traces, v_face_traces, x_face_weights, v_face_weights
export reference_product_volume_gradient, local_volume_gradient_matrix

export AbstractEntropyFamily, BoltzmannEntropy, QuadraticEntropy, FermiDiracEntropy
export entropy_density, entropy_prime, entropy_second, compatible_mobility
export morrison_residual, entropy_family_name
export AbstractDiscreteFunctional, EntropyFunctional, KineticEnergyFunctional
export IsotropicKineticEnergyFunctional, FreeEnergyFunctional
export ProductQuadratureData, ProductNodalData
export product_quadrature_data, product_nodal_data
export functional_value, functional_gradient, functional_variational_derivative

export LandauKernel, landau_dimension, landau_tensor
export NodalLandauBracket, assemble_landau_psd_matrix, landau_bracket
export AbstractMetricStructure, LandauMetricStructure

export HomogeneousLandau2VModel, HomogeneousLandau2VTrajectory
export HomogeneousLandau2VInvariants, homogeneous_landau_2v_test_initial_data
export homogeneous_landau_2v_assumptions
export homogeneous_landau_2v_bracket
export homogeneous_landau_2v_metric_apply, homogeneous_landau_2v_metric_matrix
export homogeneous_landau_2v_rhs!, homogeneous_landau_2v_rhs
export homogeneous_landau_2v_invariants, homogeneous_landau_2v_entropy_production
export homogeneous_landau_2v_rk4_step, evolve_homogeneous_landau_2v
export homogeneous_landau_2v_report, run_homogeneous_landau_2v_prototype
export metric_operator_matrix, metric_apply, metric_bracket_gradients, metric_bracket

export AbstractPoissonStructure, PoissonStructure1D1V
export poisson_operator_matrix, poisson_apply, poisson_bracket_gradients
export poisson_bracket

export MetriplecticBracketModel, free_energy_functional
export metriplectic_rhs!, metriplectic_rhs, metriplectic_operator_matrix

export VlasovAdvection1D1V, required_flux_keys, model_assumptions
export vlasov_rhs!, vlasov_advection_matrix, mass_functional
export validate_vlasov_closures

export vlasov_test_initial_data, vlasov_accelerated_test_initial_data
export exact_vlasov_characteristic
export vlasov_projection_error, vlasov_spatial_convergence
export vlasov_temporal_convergence, vlasov_periodic_oracle, run_vlasov_oracle
export bracket_test_initial_data, bracket_structure_report, run_bracket_oracle

export DOMAIN_TAGS_1D2V
export ProductMesh1D2V, uniform_product_mesh_1d2v, v1mesh, v2mesh, ncells_v1, ncells_v2
export ProductElement1D2V, jacobian_v1, jacobian_v2, element_length_v1, element_length_v2
export ProductBoundaryConditions1D2V, ProductConnectivity1D2V, v1faces, v2faces
export TensorLegendreBasis3D, TensorQuadratureRule3D
export tensor_derivative_vandermonde_v1, tensor_derivative_vandermonde_v2
export ProductDGSpace1D2V, ProductDGField1D2V
export v1_face_trace_matrices, v1_face_trace_plus, v1_face_trace_minus
export v2_face_trace_matrices, v2_face_trace_plus, v2_face_trace_minus
export v1_face_traces, v2_face_traces, v1_face_weights, v2_face_weights
export ProductQuadratureData1D2V, ProductNodalData1D2V
export PoissonStructure1D2V
export LandauMetricStructure1D2V
export VlasovAdvection1D2V
export MetriplecticBracketModel1D2V
export Metriplectic1D2VInvariants, Metriplectic1D2VTrajectory
export metriplectic_1d2v_test_initial_data, metriplectic_1d2v_rk4_step
export evolve_metriplectic_1d2v, metriplectic_1d2v_assumptions
export metriplectic_1d2v_report, run_metriplectic_1d2v_oracle
export vlasov_1d2v_free_streaming_initial_data
export exact_vlasov_1d2v_free_streaming
export vlasov_1d2v_spatial_convergence, vlasov_1d2v_temporal_convergence
export run_vlasov_1d2v_transport_oracle

end # module
