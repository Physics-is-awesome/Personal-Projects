"""
    Verdict

A recorded status for a claim about a discretization, a structure property, or a
numerical observation.

The status vocabulary is fixed:

- `:identity`: an algebraic identity established from the definitions;
- `:conditional`: an identity that holds under the listed assumptions;
- `:numerical`: a numerical observation that met the supplied tolerance;
- `:literature`: a claim taken from the literature, not verified here;
- `:violated`: a check failed or a claimed property was disproved;
- `:open`: the mathematical or numerical question has not been decided.

A numerical check never upgrades itself to `:identity` or `:conditional`; those
statuses must be justified separately. A verdict records its assumptions, its
measured value, its tolerance, and an optional diagnostic string.

# Fields
- `claim::String`: the statement being reported
- `status::Symbol`: one of the statuses in [`VERDICT_STATUSES`](@ref)
- `assumptions::Vector{String}`: assumptions under which the claim is made
- `tolerance::Union{Nothing,Float64}`: nonnegative tolerance, if applicable
- `measured::Union{Nothing,Float64}`: measured value, if applicable
- `detail::String`: optional diagnostic text
"""
struct Verdict
    claim::String
    status::Symbol
    assumptions::Vector{String}
    tolerance::Union{Nothing,Float64}
    measured::Union{Nothing,Float64}
    detail::String
end

"""
    VERDICT_STATUSES

Tuple of the allowed `Verdict.status` symbols.
"""
const VERDICT_STATUSES = (:identity, :conditional, :numerical, :literature, :violated, :open)

"""
    Verdict(claim, status; assumptions=String[], tolerance=nothing,
            measured=nothing, detail="")

Construct a validated [`Verdict`](@ref). `status` must be one of
[`VERDICT_STATUSES`](@ref). A supplied `tolerance` must be finite and
nonnegative.
"""
function Verdict(claim::AbstractString, status::Symbol;
                 assumptions=String[],
                 tolerance::Union{Nothing,Real}=nothing,
                 measured::Union{Nothing,Real}=nothing,
                 detail::AbstractString="")
    status in VERDICT_STATUSES ||
        throw(ArgumentError("invalid verdict status :$status; expected one of $VERDICT_STATUSES"))
    isempty(strip(claim)) && throw(ArgumentError("claim must not be empty"))

    if tolerance === nothing
        tol = nothing
    else
        tol = Float64(tolerance)
        (isfinite(tol) && tol >= 0) ||
            throw(ArgumentError("tolerance must be finite and nonnegative, got $tolerance"))
    end
    meas = measured === nothing ? nothing : Float64(measured)
    assum = String[String(a) for a in assumptions]

    return Verdict(String(claim), status, assum, tol, meas, String(detail))
end

function Base.show(io::IO, verdict::Verdict)
    print(io, "Verdict(", repr(verdict.claim), ", :", verdict.status)
    if verdict.measured !== nothing || verdict.tolerance !== nothing
        print(io, ", measured=", verdict.measured, ", tolerance=", verdict.tolerance)
    end
    if !isempty(verdict.assumptions)
        print(io, ", assumptions=", verdict.assumptions)
    end
    if !isempty(verdict.detail)
        print(io, ", detail=", repr(verdict.detail))
    end
    print(io, ")")
    return nothing
end
