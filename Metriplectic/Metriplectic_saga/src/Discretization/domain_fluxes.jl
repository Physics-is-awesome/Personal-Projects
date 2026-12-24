"""
Domain-keyed numerical flux policies and strict flux selection.

This policy layer is intentionally separate from the legacy scalar flux value
types `CentralFlux`, `UpwindFlux`, and `RusanovFlux` in `NumericalFluxes.jl`.
"""

"""
    AbstractFlux

Abstract supertype for domain-selected flux policies.
"""
abstract type AbstractFlux end

"""
    Central <: AbstractFlux

Central advection flux policy: `hat F = (speed / 2) * (u_minus + u_plus)`.
"""
struct Central <: AbstractFlux end

"""
    Upwind <: AbstractFlux

Upwind advection flux policy evaluated nodewise using the sign of `speed`.
"""
struct Upwind <: AbstractFlux end

const FLUX_CLASSES = (:hyperbolic,)

"""
    FluxSelection

Explicit table of numerical flux policies keyed by `(class, domain)`.

The constructor validates keys and rejects duplicates. Lookup never falls back
to a hidden default; missing keys throw an `ArgumentError`.
"""
struct FluxSelection
    table::Dict{Tuple{Symbol,Symbol},AbstractFlux}
    function FluxSelection(table::Dict{Tuple{Symbol,Symbol},AbstractFlux})
        for ((class, domain), policy) in table
            class isa Symbol && domain isa Symbol ||
                throw(ArgumentError("flux selection keys must be (Symbol, Symbol)"))
            class in FLUX_CLASSES ||
                throw(ArgumentError("unknown flux class :$class; allowed classes are $FLUX_CLASSES"))
            isdomain(domain) ||
                throw(ArgumentError("unknown flux domain :$domain; allowed domains are $DOMAIN_TAGS"))
            policy isa AbstractFlux ||
                throw(ArgumentError("flux policy for ($class, $domain) must be an AbstractFlux"))
        end
        return new(table)
    end
end

"""
    FluxSelection(pairs::Pair...)

Construct a flux selection table from `(class, domain) => policy` pairs.
Duplicate keys and malformed entries are rejected.
"""
function FluxSelection(pairs::Pair...)
    table = Dict{Tuple{Symbol,Symbol},AbstractFlux}()
    for p in pairs
        key = p.first
        (key isa Tuple && length(key) == 2) ||
            throw(ArgumentError("flux selection keys must be (class, domain) tuples"))
        class, domain = key
        class isa Symbol && domain isa Symbol ||
            throw(ArgumentError("flux selection key entries must be Symbols"))
        haskey(table, (class, domain)) &&
            throw(ArgumentError("duplicate flux selection key ($class, $domain)"))
        policy = p.second
        policy isa AbstractFlux ||
            throw(ArgumentError("flux policy for ($class, $domain) must be an AbstractFlux"))
        class in FLUX_CLASSES ||
            throw(ArgumentError("unknown flux class :$class; allowed classes are $FLUX_CLASSES"))
        isdomain(domain) ||
            throw(ArgumentError("unknown flux domain :$domain; allowed domains are $DOMAIN_TAGS"))
        table[(class, domain)] = policy
    end
    return FluxSelection(table)
end

function FluxSelection(pairs::AbstractVector{<:Pair})
    return FluxSelection(pairs...)
end

function FluxSelection(dict::AbstractDict)
    pairs = Pair[]
    for (key, value) in dict
        push!(pairs, key => value)
    end
    return FluxSelection(pairs)
end

"""
    has_flux(sel::FluxSelection, class::Symbol, domain::Symbol)

Return whether a policy is explicitly selected for `(class, domain)`.
"""
has_flux(sel::FluxSelection, class::Symbol, domain::Symbol) =
    haskey(sel.table, (class, domain))

"""
    select_flux(sel::FluxSelection, class::Symbol, domain::Symbol)

Return the selected policy or throw an `ArgumentError` naming the missing
`(class, domain)` key. There is no default policy.
"""
function select_flux(sel::FluxSelection, class::Symbol, domain::Symbol)
    haskey(sel.table, (class, domain)) ||
        throw(ArgumentError("no flux policy selected for class :$class and domain :$domain"))
    return sel.table[(class, domain)]
end

"""
    flux_keys(sel::FluxSelection)

Return the selected `(class, domain)` keys in a deterministic order.
"""
function flux_keys(sel::FluxSelection)
    keys_out = collect(keys(sel.table))
    sort!(keys_out; by = x -> (findfirst(==(first(x)), FLUX_CLASSES),
                               findfirst(==(last(x)), ALL_DOMAIN_TAGS)))
    return keys_out
end

"""
    advection_flux(policy, u_minus, u_plus, speed)

Evaluate a scalar linear-advection numerical flux at a face quadrature point,
with normal speed `speed` along the positive coordinate direction.

- `Central`: `(speed/2) * (u_minus + u_plus)`
- `Upwind`: `speed * u_minus` for `speed >= 0`, otherwise `speed * u_plus`
"""
function advection_flux(::Central, u_minus, u_plus, speed)
    return (speed / 2) * (u_minus + u_plus)
end

function advection_flux(::Upwind, u_minus, u_plus, speed)
    return speed >= 0 ? speed * u_minus : speed * u_plus
end

"""
    AssemblyContext

Explicit assembly context carrying flux selections, boundary closures, and the
current time.
"""
struct AssemblyContext
    fluxes::FluxSelection
    closures::BoundaryClosureSet
    t::Float64
    function AssemblyContext(fluxes::FluxSelection, closures::BoundaryClosureSet,
                             t::Real)
        return new(fluxes, closures, Float64(t))
    end
end

AssemblyContext(fluxes::FluxSelection) =
    AssemblyContext(fluxes, BoundaryClosureSet(), 0.0)
AssemblyContext(fluxes::FluxSelection, closures::BoundaryClosureSet) =
    AssemblyContext(fluxes, closures, 0.0)
