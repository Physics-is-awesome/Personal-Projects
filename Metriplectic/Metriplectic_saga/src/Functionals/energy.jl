"""
    KineticEnergyFunctional(mass=1.0)

Discrete kinetic-energy functional
`H(u) = (mass/2) ∫ v^2 f_h dx dv` on a 1D1V product DG space, evaluated with
the product quadrature. `mass` must be finite and positive.
"""
struct KineticEnergyFunctional <: AbstractDiscreteFunctional
    mass::Float64
    function KineticEnergyFunctional(mass::Real=1.0)
        m = Float64(mass)
        isfinite(m) && m > 0 ||
            throw(ArgumentError("kinetic-energy mass must be finite and positive, got $mass"))
        return new(m)
    end
end

"""
    IsotropicKineticEnergyFunctional(mass=1.0)

Discrete kinetic-energy functional for the spatially homogeneous two-velocity
prototype,
`H(u) = (mass/2) ∫ (v_1^2 + v_2^2) f_h dv_1 dv_2`, where both axes of the
product DG space are interpreted as velocity components. On the standard 1D1V
space, use [`KineticEnergyFunctional`](@ref) instead, which integrates only the
`v`-axis velocity coordinate. `mass` must be finite and positive.
"""
struct IsotropicKineticEnergyFunctional <: AbstractDiscreteFunctional
    mass::Float64
    function IsotropicKineticEnergyFunctional(mass::Real=1.0)
        m = Float64(mass)
        isfinite(m) && m > 0 ||
            throw(ArgumentError("isotropic kinetic-energy mass must be finite and positive, got $mass"))
        return new(m)
    end
end

"""
    FreeEnergyFunctional(energy, entropy)

Generalized free energy `F = H - S` built from an energy functional and an
entropy functional. Its value, coefficient gradient, and variational derivative
are the differences of those of `energy` and `entropy`.
"""
struct FreeEnergyFunctional{E<:AbstractDiscreteFunctional,F<:AbstractDiscreteFunctional} <: AbstractDiscreteFunctional
    energy::E
    entropy::F
end
