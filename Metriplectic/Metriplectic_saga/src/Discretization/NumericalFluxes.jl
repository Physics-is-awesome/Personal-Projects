"""
    AbstractNumericalFlux

Abstract supertype for numerical flux approximations at element interfaces.
"""
abstract type AbstractNumericalFlux end

"""
    CentralFlux <: AbstractNumericalFlux

Central numerical flux: `f̂ = (f(u⁻) + f(u⁺)) / 2`.
"""
struct CentralFlux <: AbstractNumericalFlux end

"""
    UpwindFlux{T<:Real} <: AbstractNumericalFlux

Upwind numerical flux for scalar advection with constant speed `speed`.

Selects `f(u⁻)` when `speed >= 0` and `f(u⁺)` otherwise.
"""
struct UpwindFlux{T<:Real} <: AbstractNumericalFlux
    speed::T
end


"""
    RusanovFlux{T<:Real} <: AbstractNumericalFlux

Rusanov/Lax-Friedrichs numerical flux:
`f̂ = (f(u⁻)+f(u⁺))/2 - (λ/2)(u⁺-u⁻)`, where `λ = maxspeed`.
"""
struct RusanovFlux{T<:Real} <: AbstractNumericalFlux
    maxspeed::T
end


"""
    numerical_flux(flux::AbstractNumericalFlux, u_minus, u_plus, f)

Compute numerical flux `f̂(u⁻, u⁺)` for flux function `f`.

`u_minus`/`u_plus` are traces on the left/right side of the interface in the +x
orientation.
"""
function numerical_flux(::CentralFlux, u_minus, u_plus, f)
    return (f(u_minus) + f(u_plus)) / 2
end

function numerical_flux(flux::UpwindFlux, u_minus, u_plus, f)
    return flux.speed >= 0 ? f(u_minus) : f(u_plus)
end

function numerical_flux(flux::RusanovFlux, u_minus, u_plus, f)
    return (f(u_minus) + f(u_plus)) / 2 - (flux.maxspeed / 2) * (u_plus - u_minus)
end

"""
    numerical_flux(flux::UpwindFlux, u_minus, u_plus)

Linear-advection convenience: assumes `f(u)=speed*u`.
"""
function numerical_flux(flux::UpwindFlux, u_minus, u_plus)
    return numerical_flux(flux, u_minus, u_plus, u -> flux.speed * u)
end
