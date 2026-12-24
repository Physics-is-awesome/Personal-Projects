"""
    LandauKernel(dim, eps=0.0)

Regularized Landau collision tensor in `dim` velocity dimensions,

    U_eps(g) = (|g|^2 I - g gᵀ) / (|g|^2 + eps^2)^(3/2),

with `g = v - v'`. `eps = 0` is the physical singular kernel; `eps > 0` is an
explicit regularization assumption and must be recorded in reports.

For `dim == 1` the numerator vanishes identically, so `U_eps(g) == 0` for every
`g`: the physical Landau collision operator is trivial in one velocity
dimension. Use `dim >= 2` for a nontrivial Landau bracket.
"""
struct LandauKernel
    dim::Int
    eps::Float64
    function LandauKernel(dim::Integer, eps::Real=0.0)
        dim >= 1 ||
            throw(ArgumentError("LandauKernel dimension must be >= 1, got $dim"))
        e = Float64(eps)
        (isfinite(e) && e >= 0) ||
            throw(ArgumentError("LandauKernel eps must be finite and nonnegative, got $eps"))
        return new(Int(dim), e)
    end
end

"""
    landau_dimension(kernel::LandauKernel)

Return the velocity-space dimension carried by the kernel.
"""
landau_dimension(kernel::LandauKernel) = kernel.dim

"""
    landau_tensor(kernel::LandauKernel, g)

Evaluate `U_eps(g)` as a symmetric positive-semidefinite `dim × dim` matrix.

A zero separation `g = 0` is rejected explicitly when `eps == 0` because the
physical tensor is singular there; callers must omit same-node pairs. For
`eps > 0`, `g = 0` returns the zero matrix. In one velocity dimension the
result is identically zero for every `g`.
"""
function landau_tensor(kernel::LandauKernel, g::AbstractVector{<:Real})
    d = kernel.dim
    length(g) == d ||
        throw(DimensionMismatch("Landau separation has length $(length(g)); expected $d"))
    T = promote_type(eltype(g), Float64)
    r2 = zero(T)
    @inbounds for i in 1:d
        gi = convert(T, g[i])
        r2 += gi * gi
    end
    if r2 == 0
        kernel.eps == 0 &&
            throw(ArgumentError("Landau tensor U_eps(0) is singular for eps=0; omit same-node pairs"))
        return zeros(T, d, d)
    end
    den = if kernel.eps == 0
        r2 * sqrt(r2)
    else
        e2 = convert(T, kernel.eps)^2
        base = r2 + e2
        base * sqrt(base)
    end
    U = Matrix{T}(undef, d, d)
    @inbounds for j in 1:d
        gj = convert(T, g[j])
        for i in 1:d
            gi = convert(T, g[i])
            num = (i == j ? r2 : zero(T)) - gi * gj
            U[i, j] = num / den
        end
    end
    return U
end

function landau_tensor(kernel::LandauKernel, v::AbstractVector{<:Real},
                       vprime::AbstractVector{<:Real})
    length(v) == length(vprime) ||
        throw(DimensionMismatch("velocity vectors must have the same length"))
    d = kernel.dim
    length(v) == d ||
        throw(DimensionMismatch("velocity vector has length $(length(v)); expected $d"))
    g = [v[i] - vprime[i] for i in 1:d]
    return landau_tensor(kernel, g)
end
