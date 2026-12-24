"""
    DOMAIN_TAGS

Canonical phase-space domain tags for the 1D1V discontinuous Galerkin layer.

- `:K`       phase-space cell `K_{e_x,e_v}`
- `:Fx`      interior or periodic `x`-face
- `:Fv`      interior or periodic `v`-face
- `:dOmegaX` physical low/high `x` boundary
- `:dOmegaV` physical low/high `v` boundary

The tags are deliberately kept distinct: a term must not silently collapse
the spatial and velocity domain families.
"""
const DOMAIN_TAGS = (:K, :Fx, :Fv, :dOmegaX, :dOmegaV)

"""
    DOMAIN_TAGS_1D2V

Canonical phase-space domain tags for the 1D2V three-axis product DG layer.
The legacy 1D1V tags remain in [`DOMAIN_TAGS`](@ref); the new distinct
velocity-axis tags are `:Fv1`, `:Fv2`, `:dOmegaV1`, and `:dOmegaV2`.
"""
const DOMAIN_TAGS_1D2V = (:K, :Fx, :Fv1, :Fv2, :dOmegaX, :dOmegaV1, :dOmegaV2)

const ALL_DOMAIN_TAGS = (:K, :Fx, :Fv, :Fv1, :Fv2, :dOmegaX, :dOmegaV, :dOmegaV1, :dOmegaV2)

"""
    isdomain(tag::Symbol)

Return `true` when `tag` belongs to the accepted 1D1V or 1D2V domain-tag
vocabulary.
"""
isdomain(tag::Symbol) = tag in ALL_DOMAIN_TAGS

function _check_domain(tag::Symbol)
    isdomain(tag) ||
        throw(ArgumentError("unknown domain tag :$tag; allowed tags are $ALL_DOMAIN_TAGS"))
    return tag
end

"""
    domain_axis(tag::Symbol)

Return the coordinate axis associated with a face or boundary domain tag:
`:Fx`/`:dOmegaX -> :x` and `:Fv`/`:dOmegaV -> :v`. The phase-space cell tag
`:K` has no single axis and throws an `ArgumentError`.
"""
function domain_axis(tag::Symbol)
    _check_domain(tag)
    tag === :Fx && return :x
    tag === :Fv && return :v
    tag === :Fv1 && return :v1
    tag === :Fv2 && return :v2
    tag === :dOmegaX && return :x
    tag === :dOmegaV && return :v
    tag === :dOmegaV1 && return :v1
    tag === :dOmegaV2 && return :v2
    throw(ArgumentError("domain tag :$tag spans all phase-space axes and has no single axis"))
end

"""
    IntegralTerm{F}

Domain-tagged weak-form integral term with mandatory provenance text.

# Fields
- `domain::Symbol`: one of [`DOMAIN_TAGS`](@ref)
- `integrand::F`: coefficient integrand/assembly callback supplied by a model
- `tag::String`: nonempty provenance tag (e.g. `"vlasov-volume"`, `"x-flux"`)
"""
struct IntegralTerm{F}
    domain::Symbol
    integrand::F
    tag::String
    function IntegralTerm(domain::Symbol, integrand::F,
                          tag::AbstractString) where {F}
        _check_domain(domain)
        isempty(strip(tag)) &&
            throw(ArgumentError("integral term provenance tag must be nonempty"))
        return new{F}(domain, integrand, String(tag))
    end
end

"""
    domain_groups(terms)

Group a vector of [`IntegralTerm`](@ref)s by their domain tag, preserving the
relative order within each domain. Returns a `Dict{Symbol,Vector}`.
"""
function domain_groups(terms::AbstractVector)
    groups = Dict{Symbol,Vector{IntegralTerm}}()
    for term in terms
        term isa IntegralTerm ||
            throw(ArgumentError("domain_groups expects IntegralTerm entries"))
        v = get!(groups, term.domain, IntegralTerm[])
        push!(v, term)
    end
    return groups
end

"""
    BoundaryClosure{F}

Boundary-closure contract for a 1D1V boundary domain.

Supported closure kinds in this slice are `:inflow`, `:outflow`, and
`:periodic`. `:reflect` is reserved and explicitly open: constructing it
throws an `ArgumentError` rather than silently mapping it to another closure.

# Fields
- `kind::Symbol`: `:inflow`, `:outflow`, or `:periodic`
- `domain::Symbol`: `:dOmegaX` or `:dOmegaV`
- `data::F`: inflow data callable `(x,v,t) -> Real`, or `nothing`
"""
struct BoundaryClosure{F}
    kind::Symbol
    domain::Symbol
    data::F
    function BoundaryClosure(kind::Symbol, domain::Symbol, data::F) where {F}
        domain in (:dOmegaX, :dOmegaV, :dOmegaV1, :dOmegaV2) ||
            throw(ArgumentError("boundary closure domain must be :dOmegaX, :dOmegaV, :dOmegaV1, or :dOmegaV2, got :$domain"))
        if kind === :reflect
            throw(ArgumentError("boundary closure kind :reflect is open and not implemented in this slice"))
        end
        kind in (:inflow, :outflow, :periodic) ||
            throw(ArgumentError("unknown boundary closure kind :$kind; expected :inflow, :outflow, or :periodic (:reflect is open)"))
        if kind === :inflow
            data === nothing &&
                throw(ArgumentError(":inflow boundary closure requires non-nothing boundary data"))
        end
        return new{F}(kind, domain, data)
    end
end

BoundaryClosure(kind::Symbol, domain::Symbol) = BoundaryClosure(kind, domain, nothing)

"""
    BoundaryClosureSet

Collection of [`BoundaryClosure`](@ref)s keyed by `(domain, side)` with
`domain in (:dOmegaX, :dOmegaV)` and `side in (:low, :high)`.

The set does not provide implicit defaults. Coverage is validated explicitly
against the mesh boundary conditions when boundary domains are assembled.
"""
struct BoundaryClosureSet
    closures::Dict{Tuple{Symbol,Symbol},BoundaryClosure}
    function BoundaryClosureSet(closures::Dict{Tuple{Symbol,Symbol},BoundaryClosure})
        for ((domain, side), closure) in closures
            domain in (:dOmegaX, :dOmegaV, :dOmegaV1, :dOmegaV2) ||
                throw(ArgumentError("boundary closure domain must be :dOmegaX, :dOmegaV, :dOmegaV1, or :dOmegaV2, got :$domain"))
            side in (:low, :high) ||
                throw(ArgumentError("boundary closure side must be :low or :high, got :$side"))
            closure isa BoundaryClosure ||
                throw(ArgumentError("boundary closure set values must be BoundaryClosure"))
            closure.domain === domain ||
                throw(ArgumentError("boundary closure domain :$(closure.domain) does not match key :$domain"))
        end
        return new(closures)
    end
end

"""
    BoundaryClosureSet(pairs::Pair...)

Construct a closure set from `(domain, side) => closure` pairs, rejecting
duplicate keys and malformed entries.
"""
function BoundaryClosureSet(pairs::Pair...)
    d = Dict{Tuple{Symbol,Symbol},BoundaryClosure}()
    for p in pairs
        key = p.first
        (key isa Tuple && length(key) == 2) ||
            throw(ArgumentError("closure keys must be (domain, side) tuples"))
        domain, side = key
        domain isa Symbol && side isa Symbol ||
            throw(ArgumentError("closure key entries must be Symbols"))
        haskey(d, (domain, side)) &&
            throw(ArgumentError("duplicate boundary closure key ($domain, $side)"))
        closure = p.second
        closure isa BoundaryClosure ||
            throw(ArgumentError("closure values must be BoundaryClosure objects"))
        d[(domain, side)] = closure
    end
    return BoundaryClosureSet(d)
end

function BoundaryClosureSet(closures::AbstractDict)
    d = Dict{Tuple{Symbol,Symbol},BoundaryClosure}()
    for (key, value) in closures
        (key isa Tuple && length(key) == 2) ||
            throw(ArgumentError("closure keys must be (domain, side) tuples"))
        domain, side = key
        haskey(d, (domain, side)) &&
            throw(ArgumentError("duplicate boundary closure key ($domain, $side)"))
        value isa BoundaryClosure ||
            throw(ArgumentError("closure values must be BoundaryClosure objects"))
        d[(domain, side)] = value
    end
    return BoundaryClosureSet(d)
end

"""
    has_closure(closures::BoundaryClosureSet, domain::Symbol, side::Symbol)

Return whether a closure is present for `(domain, side)`.
"""
has_closure(closures::BoundaryClosureSet, domain::Symbol, side::Symbol) =
    haskey(closures.closures, (domain, side))

"""
    closure(closures::BoundaryClosureSet, domain::Symbol, side::Symbol)

Return the closure for `(domain, side)` or throw an `ArgumentError` naming
the missing domain and side. There is no hidden default closure.
"""
function closure(closures::BoundaryClosureSet, domain::Symbol, side::Symbol)
    has_closure(closures, domain, side) ||
        throw(ArgumentError("missing boundary closure for domain :$domain side :$side"))
    return closures.closures[(domain, side)]
end

"""
    boundary_closure_value(closure::BoundaryClosure, interior_value, x, v, t)

Evaluate the boundary ghost/trace contract for a closure:
- `:inflow` returns `closure.data(x, v, t)`;
- `:outflow` returns the interior trace value;
- `:periodic` returns the interior trace value (a wrap-around identity).

`:reflect` is rejected at closure construction and remains open.
"""
function boundary_closure_value(closure::BoundaryClosure, interior_value, x::Real, v::Real, t::Real)
    closure.kind === :inflow && return closure.data(x, v, t)
    closure.kind === :outflow && return interior_value
    closure.kind === :periodic && return interior_value
    throw(ArgumentError("unsupported boundary closure kind :$(closure.kind)"))
end
