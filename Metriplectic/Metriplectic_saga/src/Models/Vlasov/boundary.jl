"""
Boundary-closure dispatch for the 1D1V Vlasov advection slice.

Only the periodic torus and closure-tag validation are in scope here.
Specular reflection is explicitly open; nonperiodic physical boundary physics
is rejected rather than silently dropped.
"""

"""
    _validate_vlasov_boundaries(model::VlasovAdvection1D1V)

Reject a model whose product connectivity contains physical boundary faces.
The periodic 1D1V oracle only supports interior and periodic faces; boundary
closure physics is outside this slice.
"""
function _validate_vlasov_boundaries(model::VlasovAdvection1D1V)
    conn = model.connectivity
    if !isempty(conn.xboundary) || !isempty(conn.vboundary)
        throw(ArgumentError("Vlasov 1D1V assembly encountered nonperiodic boundary faces; physical boundary-closure physics is outside the periodic 1D1V slice (xboundary=$(length(conn.xboundary)), vboundary=$(length(conn.vboundary)))"))
    end
    return true
end

"""
    validate_vlasov_closures(model::VlasovAdvection1D1V, closures::BoundaryClosureSet)

Validate explicit closure coverage against the model's axis boundary
conditions. Periodic axes accept no closure or consistent `:periodic` closures;
nonperiodic axes require explicit `:low`/`:high` closures. `:reflect` remains
open and is rejected by its constructor.
"""
function validate_vlasov_closures(model::VlasovAdvection1D1V,
                                  closures::BoundaryClosureSet)
    return validate_closures(closures, model.bc)
end
