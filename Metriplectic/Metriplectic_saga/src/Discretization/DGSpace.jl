"""
    DGSpace{B<:AbstractBasis1D, Q<:AbstractQuadratureRule1D, M<:Mesh1D}

Discontinuous Galerkin approximation space on a 1D mesh.

Combines a local polynomial basis, quadrature rule, and mesh.
"""
struct DGSpace{B<:AbstractBasis1D, Q<:AbstractQuadratureRule1D, M<:Mesh1D}
    basis::B
    quadrature::Q
    mesh::M
end

basis(space::DGSpace) = space.basis
quadrature(space::DGSpace) = space.quadrature
mesh(space::DGSpace) = space.mesh

ndofs_per_cell(space::DGSpace) = npolys(space.basis)
ncells(space::DGSpace) = ncells(space.mesh)
ndofs_total(space::DGSpace) = ndofs_per_cell(space) * ncells(space)

"""
    element_mass_matrix(space::DGSpace, e::Integer)

Assemble the local mass matrix for element `e`.
"""
function element_mass_matrix(space::DGSpace, e::Integer)
    return assemble_mass_matrix(space.basis, space.quadrature, element(space.mesh, e))
end
