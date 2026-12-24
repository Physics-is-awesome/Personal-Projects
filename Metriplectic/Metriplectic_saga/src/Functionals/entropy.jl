"""
    AbstractEntropyFamily

Abstract supertype for scalar entropy densities `s(f)` used by the
metriplectic functionals and metric-bracket mobilities.

The supported concrete families are [`BoltzmannEntropy`](@ref),
[`QuadraticEntropy`](@ref), and [`FermiDiracEntropy`](@ref). Every evaluation
checks the domain of the family explicitly; invalid arguments throw an
`ArgumentError` rather than producing `NaN` or `Inf`.
"""
abstract type AbstractEntropyFamily end

"""
    BoltzmannEntropy()

Maxwell--Boltzmann entropy density `s(f) = -f log(f)`, defined for finite
`f > 0`, with compatible mobility `M(f) = f`.
"""
struct BoltzmannEntropy <: AbstractEntropyFamily end

"""
    QuadraticEntropy()

Quadratic entropy density `s(f) = -f^2/2`, defined for finite real `f`, with
compatible mobility `M(f) = 1`.
"""
struct QuadraticEntropy <: AbstractEntropyFamily end

"""
    FermiDiracEntropy()

Fermi--Dirac entropy density `s(f) = -f log(f) - (1-f) log(1-f)`, defined for
finite `0 < f < 1`, with compatible mobility `M(f) = f(1-f)`.
"""
struct FermiDiracEntropy <: AbstractEntropyFamily end

function _check_entropy_finite(f::Real)
    isfinite(f) || throw(ArgumentError("entropy argument must be finite, got $f"))
    return nothing
end

function _check_boltzmann_domain(f::Real)
    _check_entropy_finite(f)
    f > 0 || throw(ArgumentError("Boltzmann entropy requires f > 0, got $f"))
    return nothing
end

function _check_fermi_dirac_domain(f::Real)
    _check_entropy_finite(f)
    0 < f < 1 || throw(ArgumentError("Fermi--Dirac entropy requires 0 < f < 1, got $f"))
    return nothing
end

"""
    entropy_density(family::AbstractEntropyFamily, f)

Evaluate the entropy density `s(f)`. Invalid domains are rejected explicitly:
`f > 0` for [`BoltzmannEntropy`](@ref), `0 < f < 1` for
[`FermiDiracEntropy`](@ref), and any finite real `f` for
[`QuadraticEntropy`](@ref).
"""
function entropy_density(::BoltzmannEntropy, f::Real)
    _check_boltzmann_domain(f)
    return -f * log(f)
end

function entropy_density(::QuadraticEntropy, f::Real)
    _check_entropy_finite(f)
    return -f * f / 2
end

function entropy_density(::FermiDiracEntropy, f::Real)
    _check_fermi_dirac_domain(f)
    return -f * log(f) - (1 - f) * log(1 - f)
end

"""
    entropy_prime(family::AbstractEntropyFamily, f)

Evaluate `s'(f)` with the same domain checks as [`entropy_density`](@ref).
"""
function entropy_prime(::BoltzmannEntropy, f::Real)
    _check_boltzmann_domain(f)
    return -(log(f) + 1)
end

function entropy_prime(::QuadraticEntropy, f::Real)
    _check_entropy_finite(f)
    return -f
end

function entropy_prime(::FermiDiracEntropy, f::Real)
    _check_fermi_dirac_domain(f)
    return log((1 - f) / f)
end

"""
    entropy_second(family::AbstractEntropyFamily, f)

Evaluate `s''(f)` with the same domain checks as [`entropy_density`](@ref).
"""
function entropy_second(::BoltzmannEntropy, f::Real)
    _check_boltzmann_domain(f)
    return -1 / f
end

function entropy_second(::QuadraticEntropy, f::Real)
    _check_entropy_finite(f)
    return -one(float(f))
end

function entropy_second(::FermiDiracEntropy, f::Real)
    _check_fermi_dirac_domain(f)
    return -1 / (f * (1 - f))
end

"""
    compatible_mobility(family::AbstractEntropyFamily, f)

Return the mobility `M(f)` tied to `family` by the Morrison condition
`M(f) s''(f) = -1`:

- Boltzmann: `M(f) = f`
- Quadratic: `M(f) = 1`
- Fermi--Dirac: `M(f) = f(1-f)`
"""
function compatible_mobility(::BoltzmannEntropy, f::Real)
    _check_boltzmann_domain(f)
    return f
end

function compatible_mobility(::QuadraticEntropy, f::Real)
    _check_entropy_finite(f)
    return one(float(f))
end

function compatible_mobility(::FermiDiracEntropy, f::Real)
    _check_fermi_dirac_domain(f)
    return f * (1 - f)
end

"""
    morrison_residual(family::AbstractEntropyFamily, f)

Return `M(f) s''(f) + 1` for the compatible mobility. The Morrison condition is
`residual == 0`.
"""
function morrison_residual(family::AbstractEntropyFamily, f::Real)
    M = compatible_mobility(family, f)
    s2 = entropy_second(family, f)
    return M * s2 + one(float(f))
end

"""
    AbstractDiscreteFunctional

Abstract supertype for discrete functionals evaluated on a [`ProductDGSpace`](@ref).
Functionals expose value, coefficient-space gradient `∇_u F`, and variational
derivative coefficients `δ_h F = M^{-1} ∇_u F`.
"""
abstract type AbstractDiscreteFunctional end

entropy_family_name(::BoltzmannEntropy) = "boltzmann"
entropy_family_name(::QuadraticEntropy) = "quadratic"
entropy_family_name(::FermiDiracEntropy) = "fermi_dirac"

"""
    EntropyFunctional(family::AbstractEntropyFamily)

Discrete entropy functional `S(u) = ∫ s(f_h) dx dv` tied to an entropy family.
The actual quadrature evaluation and functional derivatives are implemented in
`Functionals/derivatives.jl`.
"""
struct EntropyFunctional{F<:AbstractEntropyFamily} <: AbstractDiscreteFunctional
    family::F
end
