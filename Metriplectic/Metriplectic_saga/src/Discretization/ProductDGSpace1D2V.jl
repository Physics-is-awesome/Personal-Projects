"""
Three-axis tensor-product Legendre DG space on a [`ProductMesh1D2V`](@ref).
The local basis is

    Φ_{ijk}(ξ,η,ζ) = P_i(ξ) P_j(η) P_k(ζ),

with mode ordering `i` fastest, then `j`, then `k`.
"""
struct TensorLegendreBasis3D{T<:AbstractFloat}
    basis1::LegendreBasis{T}
    basis2::LegendreBasis{T}
    basis3::LegendreBasis{T}
end

TensorLegendreBasis3D(p1::Integer, p2::Integer, p3::Integer;
                      T::Type{<:AbstractFloat}=Float64) =
    TensorLegendreBasis3D(LegendreBasis(p1; T=T),
                          LegendreBasis(p2; T=T),
                          LegendreBasis(p3; T=T))

degrees(b::TensorLegendreBasis3D) =
    (degree(b.basis1), degree(b.basis2), degree(b.basis3))
npolys(b::TensorLegendreBasis3D) =
    npolys(b.basis1) * npolys(b.basis2) * npolys(b.basis3)

"""
    TensorQuadratureRule3D{T}

Three-dimensional tensor-product Gauss--Legendre quadrature on
`[-1,1]^3`. Linearization is `(ξ_i,η_j,ζ_k)` with `i` fastest, then `j`,
then `k`.
"""
struct TensorQuadratureRule3D{T<:AbstractFloat}
    nodes1::Vector{T}
    nodes2::Vector{T}
    nodes3::Vector{T}
    weights1::Vector{T}
    weights2::Vector{T}
    weights3::Vector{T}
    points::Vector{Tuple{T,T,T}}
    weights::Vector{T}
end

"""
    tensor_quadrature(rule1, rule2, rule3)

Construct a 3D tensor-product quadrature rule.
"""
function tensor_quadrature(rule1::GaussLegendreRule{T1},
                           rule2::GaussLegendreRule{T2},
                           rule3::GaussLegendreRule{T3}) where {T1,T2,T3}
    T = promote_type(T1, T2, T3)
    n1, n2, n3 = nnodes(rule1), nnodes(rule2), nnodes(rule3)
    nodes1 = Vector{T}(rule1.nodes)
    nodes2 = Vector{T}(rule2.nodes)
    nodes3 = Vector{T}(rule3.nodes)
    w1 = Vector{T}(rule1.weights)
    w2 = Vector{T}(rule2.weights)
    w3 = Vector{T}(rule3.weights)
    points = Vector{Tuple{T,T,T}}(undef, n1 * n2 * n3)
    weights = Vector{T}(undef, n1 * n2 * n3)
    idx = 1
    @inbounds for k in 1:n3, j in 1:n2, i in 1:n1
        points[idx] = (nodes1[i], nodes2[j], nodes3[k])
        weights[idx] = w1[i] * w2[j] * w3[k]
        idx += 1
    end
    return TensorQuadratureRule3D{T}(nodes1, nodes2, nodes3, w1, w2, w3,
                                     points, weights)
end

nnodes(rule::TensorQuadratureRule3D) = length(rule.weights)

function integrate(f, rule::TensorQuadratureRule3D)
    s = zero(promote_type(eltype(rule.weights), typeof(f(rule.points[1]...))))
    @inbounds for q in eachindex(rule.weights)
        ξ, η, ζ = rule.points[q]
        s += rule.weights[q] * f(ξ, η, ζ)
    end
    return s
end

"""
    tensor_vandermonde(basis::TensorLegendreBasis3D, rule::TensorQuadratureRule3D)

Return matrix `V` of size `(nq, npolys(basis))` with
`V[q,m(i,j,k)] = P_i(ξ_q) P_j(η_q) P_k(ζ_q)`.
"""
function tensor_vandermonde(basis::TensorLegendreBasis3D{T},
                            rule::TensorQuadratureRule3D{T}) where {T}
    V1 = vandermonde(basis.basis1, rule.nodes1)
    V2 = vandermonde(basis.basis2, rule.nodes2)
    V3 = vandermonde(basis.basis3, rule.nodes3)
    n1, m1 = size(V1)
    n2, m2 = size(V2)
    n3, m3 = size(V3)
    V = Matrix{T}(undef, n1 * n2 * n3, m1 * m2 * m3)
    q = 0
    @inbounds for q3 in 1:n3, q2 in 1:n2, q1 in 1:n1
        q += 1
        for k in 1:m3, j in 1:m2, i in 1:m1
            col = i + m1 * ((j - 1) + m2 * (k - 1))
            V[q, col] = V1[q1, i] * V2[q2, j] * V3[q3, k]
        end
    end
    return V
end

function _tensor3_derivative_vandermonde(basis::TensorLegendreBasis3D{T},
                                         rule::TensorQuadratureRule3D{T},
                                         axis::Symbol) where {T}
    D1 = axis === :x ? derivative_vandermonde(basis.basis1, rule.nodes1) :
                       vandermonde(basis.basis1, rule.nodes1)
    D2 = axis === :v1 ? derivative_vandermonde(basis.basis2, rule.nodes2) :
                        vandermonde(basis.basis2, rule.nodes2)
    D3 = axis === :v2 ? derivative_vandermonde(basis.basis3, rule.nodes3) :
                        vandermonde(basis.basis3, rule.nodes3)
    n1, m1 = size(D1)
    n2, m2 = size(D2)
    n3, m3 = size(D3)
    out = Matrix{T}(undef, n1 * n2 * n3, m1 * m2 * m3)
    q = 0
    @inbounds for q3 in 1:n3, q2 in 1:n2, q1 in 1:n1
        q += 1
        for k in 1:m3, j in 1:m2, i in 1:m1
            col = i + m1 * ((j - 1) + m2 * (k - 1))
            out[q, col] = D1[q1, i] * D2[q2, j] * D3[q3, k]
        end
    end
    return out
end

tensor_derivative_vandermonde_x(basis::TensorLegendreBasis3D{T},
                                rule::TensorQuadratureRule3D{T}) where {T} =
    _tensor3_derivative_vandermonde(basis, rule, :x)
tensor_derivative_vandermonde_v1(basis::TensorLegendreBasis3D{T},
                                 rule::TensorQuadratureRule3D{T}) where {T} =
    _tensor3_derivative_vandermonde(basis, rule, :v1)
tensor_derivative_vandermonde_v2(basis::TensorLegendreBasis3D{T},
                                 rule::TensorQuadratureRule3D{T}) where {T} =
    _tensor3_derivative_vandermonde(basis, rule, :v2)

"""
    evaluate_tensor(coeffs, basis::TensorLegendreBasis3D, ξ, η, ζ)

Evaluate a 3D tensor Legendre polynomial at a reference point.
"""
function evaluate_tensor(coeffs::AbstractVector, basis::TensorLegendreBasis3D,
                         ξ::Real, η::Real, ζ::Real)
    length(coeffs) == npolys(basis) || throw(ArgumentError("coeff length mismatch"))
    v1 = evaluate(basis.basis1, ξ)
    v2 = evaluate(basis.basis2, η)
    v3 = evaluate(basis.basis3, ζ)
    m1, m2, m3 = length(v1), length(v2), length(v3)
    s = zero(promote_type(eltype(coeffs), eltype(v1), eltype(v2), eltype(v3)))
    @inbounds for k in 1:m3, j in 1:m2, i in 1:m1
        off = i + m1 * ((j - 1) + m2 * (k - 1))
        s += coeffs[off] * v1[i] * v2[j] * v3[k]
    end
    return s
end

"""
    tensor_mass_diagonal(basis::TensorLegendreBasis3D, Jx, Jv1, Jv2)

Exact diagonal of the affine rank-three tensor Legendre mass matrix.
"""
function tensor_mass_diagonal(basis::TensorLegendreBasis3D{T},
                              Jx::Real, Jv1::Real, Jv2::Real) where {T}
    m1 = npolys(basis.basis1)
    m2 = npolys(basis.basis2)
    m3 = npolys(basis.basis3)
    JxT, Jv1T, Jv2T = convert(T, Jx), convert(T, Jv1), convert(T, Jv2)
    d = Vector{T}(undef, m1 * m2 * m3)
    @inbounds for k in 0:(m3 - 1), j in 0:(m2 - 1), i in 0:(m1 - 1)
        m = i + m1 * (j + m2 * k) + 1
        wi = T(2) / (2i + 1)
        wj = T(2) / (2j + 1)
        wk = T(2) / (2k + 1)
        d[m] = JxT * Jv1T * Jv2T * wi * wj * wk
    end
    return d
end

"""
    tensor_mass_matrix(basis::TensorLegendreBasis3D, rule, Jx, Jv1, Jv2)

Reference-quadrature tensor mass matrix on a physical affine cell.
"""
function tensor_mass_matrix(basis::TensorLegendreBasis3D{T},
                            rule::TensorQuadratureRule3D{T},
                            Jx::Real, Jv1::Real, Jv2::Real) where {T}
    V = tensor_vandermonde(basis, rule)
    return (convert(T, Jx) * convert(T, Jv1) * convert(T, Jv2)) .*
           (transpose(V) * (rule.weights .* V))
end

"""
    ProductDGSpace1D2V{T<:AbstractFloat}

Tensor-product Legendre DG approximation space on a genuine 1D2V mesh.
"""
struct ProductDGSpace1D2V{T<:AbstractFloat}
    basis::TensorLegendreBasis3D{T}
    quadrature::TensorQuadratureRule3D{T}
    mesh::ProductMesh1D2V{T}
end

"""
    ProductDGSpace1D2V(px, pv1, pv2, nqx, nqv1, nqv2, mesh::ProductMesh1D2V;
                       T=Float64)

Convenience constructor from polynomial degrees, 1D Gauss--Legendre orders,
and a 1D2V mesh.
"""
function ProductDGSpace1D2V(px::Integer, pv1::Integer, pv2::Integer,
                            nqx::Integer, nqv1::Integer, nqv2::Integer,
                            mesh::ProductMesh1D2V; T::Type{<:AbstractFloat}=Float64)
    Tx = eltype(vertices(xmesh(mesh)))
    Tv1 = eltype(vertices(v1mesh(mesh)))
    Tv2 = eltype(vertices(v2mesh(mesh)))
    Tf = float(promote_type(T, Tx, Tv1, Tv2))
    m = if mesh isa ProductMesh1D2V{Tf}
        mesh
    else
        ProductMesh1D2V(Mesh1D{Tf}(collect(Tf, vertices(xmesh(mesh)))),
                        Mesh1D{Tf}(collect(Tf, vertices(v1mesh(mesh)))),
                        Mesh1D{Tf}(collect(Tf, vertices(v2mesh(mesh)))))
    end
    b = TensorLegendreBasis3D(px, pv1, pv2; T=Tf)
    r = tensor_quadrature(gauss_legendre(nqx; T=Tf),
                          gauss_legendre(nqv1; T=Tf),
                          gauss_legendre(nqv2; T=Tf))
    return ProductDGSpace1D2V{Tf}(b, r, m)
end

basis(space::ProductDGSpace1D2V) = space.basis
quadrature(space::ProductDGSpace1D2V) = space.quadrature
mesh(space::ProductDGSpace1D2V) = space.mesh
ndofs_per_cell(space::ProductDGSpace1D2V) = npolys(space.basis)
ncells(space::ProductDGSpace1D2V) = ncells(space.mesh)
ndofs_total(space::ProductDGSpace1D2V) = ndofs_per_cell(space) * ncells(space)
cell_degrees(space::ProductDGSpace1D2V) = degrees(space.basis)

cell_index(space::ProductDGSpace1D2V, ex::Integer, ev1::Integer,
           ev2::Integer) = cell_index(space.mesh, ex, ev1, ev2)
cell_index(space::ProductDGSpace1D2V, e::Integer) = cell_indices(space.mesh, e)
cell_indices(space::ProductDGSpace1D2V, e::Integer) = cell_indices(space.mesh, e)
phase_element(space::ProductDGSpace1D2V, e::Integer) =
    phase_element(space.mesh, e)
phase_element(space::ProductDGSpace1D2V, ex::Integer, ev1::Integer,
              ev2::Integer) = phase_element(space.mesh, ex, ev1, ev2)

"""
    ProductDGField1D2V{T<:Real}

Modal coefficient field on a [`ProductDGSpace1D2V`](@ref). `coeffs` has size
`(Np, Ne)`, element-major, with local modes ordered `i` fastest, then `j`,
then `k`.
"""
struct ProductDGField1D2V{T<:Real}
    coeffs::Matrix{T}
    basis::TensorLegendreBasis3D
    mesh::ProductMesh1D2V
    function ProductDGField1D2V{T}(coeffs::Matrix{T},
                                   basis::TensorLegendreBasis3D,
                                   mesh::ProductMesh1D2V) where {T<:Real}
        size(coeffs, 1) == npolys(basis) ||
            throw(ArgumentError("coeffs rows must equal npolys(basis)=$(npolys(basis)), got $(size(coeffs, 1))"))
        size(coeffs, 2) == ncells(mesh) ||
            throw(ArgumentError("coeffs cols must equal ncells(mesh)=$(ncells(mesh)), got $(size(coeffs, 2))"))
        return new{T}(coeffs, basis, mesh)
    end
end

function ProductDGField1D2V(coeffs::Matrix{T}, basis::TensorLegendreBasis3D,
                            mesh::ProductMesh1D2V) where {T<:Real}
    return ProductDGField1D2V{T}(coeffs, basis, mesh)
end

function ProductDGField1D2V(space::ProductDGSpace1D2V;
                            T::Type{<:Real}=Float64)
    return ProductDGField1D2V(zeros(T, ndofs_per_cell(space), ncells(space)),
                              space.basis, space.mesh)
end

zero_field(space::ProductDGSpace1D2V; T::Type{<:Real}=Float64) =
    ProductDGField1D2V(space; T=T)

coefficients(field::ProductDGField1D2V) = field.coeffs
basis(field::ProductDGField1D2V) = field.basis
mesh(field::ProductDGField1D2V) = field.mesh
ndofs_per_cell(field::ProductDGField1D2V) = size(field.coeffs, 1)
ncells(field::ProductDGField1D2V) = size(field.coeffs, 2)

function cell_coeffs(field::ProductDGField1D2V, e::Integer)
    1 <= e <= ncells(field) ||
        throw(ArgumentError("cell index e=$e out of range 1:$(ncells(field))"))
    return view(field.coeffs, :, e)
end

function cell_coeffs_copy(field::ProductDGField1D2V{T}, e::Integer) where {T}
    return Vector{T}(cell_coeffs(field, e))
end

function set_cell_coeffs!(field::ProductDGField1D2V, e::Integer,
                          coeffs::AbstractVector)
    length(coeffs) == ndofs_per_cell(field) ||
        throw(ArgumentError("coeff length mismatch"))
    1 <= e <= ncells(field) ||
        throw(BoundsError(field.coeffs, (Colon(), e)))
    @inbounds for i in eachindex(coeffs)
        field.coeffs[i, e] = coeffs[i]
    end
    return field
end

to_global_vector(field::ProductDGField1D2V) = vec(copy(field.coeffs))

function from_global_vector(space::ProductDGSpace1D2V,
                            v::AbstractVector{<:Real})
    N = ndofs_total(space)
    length(v) == N ||
        throw(ArgumentError("global vector has length $(length(v)); expected $N"))
    T = eltype(v)
    Np = ndofs_per_cell(space)
    Ne = ncells(space)
    coeffs = Matrix{T}(undef, Np, Ne)
    @inbounds for e in 1:Ne
        off = (e - 1) * Np
        for a in 1:Np
            coeffs[a, e] = v[off + a]
        end
    end
    return ProductDGField1D2V(coeffs, space.basis, space.mesh)
end

function evaluate_at(field::ProductDGField1D2V, e::Integer,
                     ξ::Real, η::Real, ζ::Real)
    return evaluate_tensor(cell_coeffs(field, e), field.basis, ξ, η, ζ)
end

function evaluate_at(field::ProductDGField1D2V, e::Integer,
                     elem::ProductElement1D2V, x::Real, v1::Real, v2::Real)
    ξ, η, ζ = product_physical_to_reference(elem, x, v1, v2)
    return evaluate_at(field, e, ξ, η, ζ)
end

function evaluate_physical_at(field::ProductDGField1D2V, e::Integer,
                              x::Real, v1::Real, v2::Real)
    1 <= e <= ncells(field) ||
        throw(ArgumentError("cell index e=$e out of range 1:$(ncells(field))"))
    elem = phase_element(field.mesh, e)
    return evaluate_at(field, e, elem, x, v1, v2)
end
