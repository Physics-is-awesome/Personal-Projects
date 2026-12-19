"""metridg: symbolic DG formulation generator (prototype, Phase II/III)."""
from .symbolic_core import (  # noqa: F401
    Expr, Field, Coeff, Const, Normal, Coord, NeedsUserInput, RankError,
    grad, div, curl, cross, dt, dot, inner, pair, jump, avg, absval, transpose, trace,
    components, pretty,
)
from .dg_transform import System, DGResult  # noqa: F401
from .fluxes import (  # noqa: F401
    Central, Upwind, LocalLaxFriedrichs, Rusanov, Alternating, InteriorPenalty,
    LDG, BR1, CurlCentral, CurlAlternating, UserFlux,
)
__version__ = "0.1.0"
