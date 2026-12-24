"""
    numerical_verdict(claim, measured, tolerance; assumptions=String[], detail="")

Report a numerical check as a [`Verdict`](@ref).

The status is `:numerical` when `measured` is finite and
`measured <= tolerance`, and `:violated` otherwise. This constructor never
produces `:identity` or `:conditional`: a passing finite-precision check is
always labeled as a numerical observation.
"""
function numerical_verdict(claim::AbstractString, measured::Real, tolerance::Real;
                           assumptions=String[],
                           detail::AbstractString="")
    tol = Float64(tolerance)
    (isfinite(tol) && tol >= 0) ||
        throw(ArgumentError("tolerance must be finite and nonnegative, got $tolerance"))
    m = Float64(measured)
    ok = isfinite(m) && m <= tol
    status = ok ? :numerical : :violated
    diagnostics = if isempty(detail)
        ok ? "measured <= tolerance" : "measured > tolerance or measured is nonfinite"
    else
        String(detail)
    end
    return Verdict(String(claim), status; assumptions=assumptions,
                   tolerance=tol, measured=m, detail=diagnostics)
end

"""
    report_symmetry(A; claim="matrix is symmetric", atol=1e-12,
                    assumptions=String[])

Measure the symmetry violation `maximum(abs, A - transpose(A))` and return a
numerical [`Verdict`](@ref). `A` must be square.
"""
function report_symmetry(A::AbstractMatrix;
                         claim::AbstractString="matrix is symmetric",
                         atol::Real=1e-12,
                         assumptions=String[])
    size(A, 1) == size(A, 2) || throw(ArgumentError("matrix must be square"))
    measured = isempty(A) ? 0.0 : Float64(maximum(abs, A - transpose(A)))
    return numerical_verdict(claim, measured, atol; assumptions=assumptions,
                             detail="maximum absolute asymmetry")
end

"""
    report_psd(A; claim="matrix is positive semidefinite", atol=1e-12,
               assumptions=String[])

Measure positive-semidefiniteness of the real square matrix `A`.

The reported violation is the maximum of the asymmetry
`maximum(abs, A - transpose(A))` and the negative part of the smallest
eigenvalue of the symmetric part represented by `Symmetric(Matrix(A))`.
The numerical verdict compares this nonnegative violation with `atol`.
"""
function report_psd(A::AbstractMatrix;
                    claim::AbstractString="matrix is positive semidefinite",
                    atol::Real=1e-12,
                    assumptions=String[])
    size(A, 1) == size(A, 2) || throw(ArgumentError("matrix must be square"))
    if isempty(A)
        asym = 0.0
        λmin = 0.0
    else
        asym = Float64(maximum(abs, A - transpose(A)))
        T = float(eltype(A))
        λmin = Float64(minimum(eigvals(Symmetric(Matrix{T}(A)))))
    end
    asymmetry_violation = asym
    eigenvalue_violation = max(0.0, -λmin)
    violation = max(asymmetry_violation, eigenvalue_violation)
    return numerical_verdict(claim, violation, atol; assumptions=assumptions,
                             detail="minimum eigenvalue = $λmin, maximum asymmetry = $asym")
end

"""
    report_nullspace(A, V; claim="A*V is zero", atol=1e-12,
                     assumptions=String[])

Measure `maximum(abs, A*V)` for a matrix `V` whose columns are candidate null
vectors of `A`, and return a numerical [`Verdict`](@ref). `V` may also be a
single vector.
"""
function report_nullspace(A::AbstractMatrix, V::AbstractMatrix;
                          claim::AbstractString="A*V is zero",
                          atol::Real=1e-12,
                          assumptions=String[])
    size(A, 2) == size(V, 1) ||
        throw(DimensionMismatch("A has $(size(A, 2)) columns but V has $(size(V, 1)) rows"))
    residual = (isempty(A) || isempty(V)) ? 0.0 : Float64(maximum(abs, A * V))
    return numerical_verdict(claim, residual, atol; assumptions=assumptions,
                             detail="maximum absolute residual")
end

function report_nullspace(A::AbstractMatrix, v::AbstractVector;
                          claim::AbstractString="A*v is zero",
                          atol::Real=1e-12,
                          assumptions=String[])
    return report_nullspace(A, reshape(v, length(v), 1);
                            claim=claim, atol=atol, assumptions=assumptions)
end

"""
    StructureReport

A titled collection of [`Verdict`](@ref)s for one verification run.

# Fields
- `title::String`: short description of the report
- `entries::Vector{Verdict}`: recorded verdicts in insertion order
"""
struct StructureReport
    title::String
    entries::Vector{Verdict}
end

"""
    StructureReport(title="structure report")

Create an empty [`StructureReport`](@ref).
"""
StructureReport(title::AbstractString="structure report") =
    StructureReport(String(title), Verdict[])

"""
    add_verdict!(report::StructureReport, verdict::Verdict)

Append `verdict` to `report.entries` and return `report`.
"""
function add_verdict!(report::StructureReport, verdict::Verdict)
    push!(report.entries, verdict)
    return report
end

"""
    verdicts(report::StructureReport)

Return the vector of verdicts stored in `report`.
"""
verdicts(report::StructureReport) = report.entries

"""
    has_violation(report::StructureReport)

Return `true` when any recorded verdict has status `:violated`.
"""
has_violation(report::StructureReport) = any(v -> v.status === :violated, report.entries)

function Base.show(io::IO, report::StructureReport)
    print(io, "StructureReport(", repr(report.title), ", ", length(report.entries), " verdicts)")
    for verdict in report.entries
        print(io, "\n  ")
        show(io, verdict)
    end
    return nothing
end

function Base.show(io::IO, ::MIME"text/plain", report::StructureReport)
    return show(io, report)
end
