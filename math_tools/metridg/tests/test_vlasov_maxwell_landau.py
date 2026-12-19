"""Metriplectic Vlasov-Maxwell-Landau (VML) structure test.

Reference structure: Morrison, "A paradigm for joined Hamiltonian and
dissipative systems", Physica D 18 (1986) 410-419 (Sec. 6: Vlasov-Poisson with a
Landau-type symmetric bracket), and its Vlasov-Maxwell extension written out in
Hirvijoki, Burby, Kraus et al., arXiv:1707.01801, Sec. 2.2-2.4 (Eqs. 1, 44-48, 56).

What this file does and does NOT establish
------------------------------------------
Every check is labelled with the framework's Verdict status:
  IDENTITY   - exact symbolic identity (SymPy), valid pointwise in phase space
               or up to boundary terms where stated;
  NUMERICAL  - Monte-Carlo observation for one fixed distribution and seed;
  CITED      - literature theorem that this test does not re-derive.
Not covered: the Jacobi identity of the *full* Vlasov-Maxwell bracket (CITED),
well-posedness/positivity of f, and any DG discretisation (the Landau bracket is
nonlocal and is outside ``metriplectic.Bracket``; see kinetic.py).
Normalisation: single species, kappa/T made explicit; the paper's exact printed
constants were not verified (the retrieved text was machine-extracted and, for
Morrison's Eqs. 44-46, partly garbled) - the structure, not the constants, is tested.
"""
import numpy as np
import pytest
import sympy as sp

from metridg.kinetic import (difference_gradient, landau_tensor,
                             lie_poisson_density, metric_integrand, vec,
                             vm_poisson_integrand)
from metridg.metriplectic import (CITED, FAILED, IDENTITY, NUMERICAL, Bracket,
                                  Verdict)
from metridg.variational import functional_derivative, is_total_divergence

VERDICTS: list = []


def record(claim, status, assumptions=(), detail=""):
    v = Verdict(claim, status, list(assumptions), detail)
    VERDICTS.append(v)
    return v


def zero_vec(M):
    return all(sp.simplify(e) == 0 for e in M)


# --------------------------------------------------------------------------
# A. Landau tensor
# --------------------------------------------------------------------------
@pytest.fixture(scope="module")
def landau():
    g = vec("g", 3)
    r = sp.sqrt((g.T * g)[0, 0])
    return g, r, landau_tensor(g)


def test_landau_tensor_symmetry_nullvector_spectrum(landau):
    g, r, U = landau
    assert zero_vec(U - U.T)                               # symmetric
    assert zero_vec(U * g)                                 # (v-v')_i U_ij = 0  (Morrison's w^ij property)
    assert zero_vec(landau_tensor(-g) - U)                 # even in g => symmetric under v <-> v'
    assert sp.simplify(U.trace() - 2 / r) == 0             # tr U = 2/|g|
    assert zero_vec(U * U - U / r)                         # U^2 = U/|g|  => spec(U) = {0, 1/|g|, 1/|g|}
    record("Landau tensor: symmetric, even, U g = 0, spectrum {0,1/|g|,1/|g|}",
           IDENTITY, ["g != 0"])


def test_landau_tensor_positive_semidefinite_via_lagrange_identity(landau):
    g, r, U = landau
    a = vec("a", 3)
    quad = (a.T * U * a)[0, 0]
    lagrange = (g.cross(a).T * g.cross(a))[0, 0] / r ** 3   # |g x a|^2 / |g|^3
    assert sp.simplify(quad - lagrange) == 0
    record("a.U.a = |g x a|^2/|g|^3 >= 0 (Lagrange identity)", IDENTITY, ["g != 0"],
           "proves the symmetric bracket is semi-definite once M(f)M(f') >= 0")


def test_landau_tensor_negative_control():
    """A wrong tensor (missing the projector subtraction) must NOT annihilate g."""
    g = vec("g", 3)
    bad = (g.T * g)[0, 0] * sp.eye(3) / (g.T * g)[0, 0] ** sp.Rational(3, 2)
    assert not zero_vec(bad * g)


# --------------------------------------------------------------------------
# B. Metric bracket: pointwise algebra, symmetry, semi-definiteness
# --------------------------------------------------------------------------
@pytest.fixture(scope="module")
def pointwise():
    """Generic pointwise data: gradients at v and v', f(v), f(v'), kappa."""
    d = dict(pA=vec("pA", 3), pAp=vec("pAp", 3), pB=vec("pB", 3), pBp=vec("pBp", 3),
             f=sp.Symbol("f", positive=True), fp=sp.Symbol("fp", positive=True),
             kappa=sp.Symbol("kappa", positive=True))
    d["g"] = vec("g", 3)
    d["U"] = landau_tensor(d["g"])
    d["M"] = sp.Function("M")
    return d


def _I(d, pA, pAp, pB, pBp, f, fp, g):
    U = landau_tensor(g)
    return metric_integrand(difference_gradient(pA, pAp), difference_gradient(pB, pBp),
                            d["M"](f), d["M"](fp), U, d["kappa"])


def test_metric_bracket_symmetric_and_exchange_invariant(pointwise):
    d = pointwise
    IAB = _I(d, d["pA"], d["pAp"], d["pB"], d["pBp"], d["f"], d["fp"], d["g"])
    IBA = _I(d, d["pB"], d["pBp"], d["pA"], d["pAp"], d["f"], d["fp"], d["g"])
    assert sp.simplify(IAB - IBA) == 0                     # (A,B) = (B,A)
    # relabelling v <-> v': gradients, f, and g -> -g all swap; integrand is unchanged
    Iswap = _I(d, d["pAp"], d["pA"], d["pBp"], d["pB"], d["fp"], d["f"], -d["g"])
    assert sp.simplify(IAB - Iswap) == 0
    record("metric bracket symmetric and invariant under v<->v' relabelling",
           IDENTITY, ["pointwise integrand; integral symmetry follows"])


def test_metric_bracket_semidefinite_sign(pointwise):
    """-(A,A) integrand = (kappa/2) M M' |g x X_A|^2 / |g|^3 >= 0  => (A,A) <= 0."""
    d = pointwise
    g, r = d["g"], sp.sqrt((d["g"].T * d["g"])[0, 0])
    XA = difference_gradient(d["pA"], d["pAp"])
    IAA = _I(d, d["pA"], d["pAp"], d["pA"], d["pAp"], d["f"], d["fp"], g)
    target = -d["kappa"] / 2 * d["M"](d["f"]) * d["M"](d["fp"]) * \
        (g.cross(XA).T * g.cross(XA))[0, 0] / r ** 3
    assert sp.simplify(IAA - target) == 0
    record("(A,A) <= 0 (metric bracket negative semi-definite in this sign convention)",
           IDENTITY, ["kappa > 0", "M(f) M(f') >= 0 (true for M=f, f>=0)"],
           "consequence: dS/dt = -(S,S) >= 0")


def _grad(expr, vs):
    return sp.Matrix([sp.diff(expr, v) for v in vs])


def test_degeneracy_energy_momentum_mass_from_functional_derivatives():
    """(H,.) = (P,.) = (N,.) = 0 from the actual functional derivatives of the VM invariants."""
    xs, vs, vps = sp.symbols("x1:4", real=True), sp.symbols("v1:4", real=True), sp.symbols("w1:4", real=True)
    m, eps0, mu0 = sp.symbols("m eps0 mu0", positive=True)
    coords = list(xs) + list(vs)
    f = sp.Function("f")(*coords)
    E = [sp.Function(f"E{i}")(*xs) for i in range(1, 4)]
    B = [sp.Function(f"B{i}")(*xs) for i in range(1, 4)]
    v2 = sum(v ** 2 for v in vs)
    dens = {
        "H": m * v2 / 2 * f + eps0 * sum(e ** 2 for e in E) / 2 + sum(b ** 2 for b in B) / (2 * mu0),
        "N": f,
        "Px": m * vs[0] * f + eps0 * (E[1] * B[2] - E[2] * B[1]),
        "Py": m * vs[1] * f + eps0 * (E[2] * B[0] - E[0] * B[2]),
        "Pz": m * vs[2] * f + eps0 * (E[0] * B[1] - E[1] * B[0]),
    }
    g = sp.Matrix(vs) - sp.Matrix(vps)
    U = landau_tensor(g)
    XB = vec("XB", 3)
    for name, rho in dens.items():
        a = functional_derivative(rho, [f], coords)[0]        # delta A / delta f
        grad_v = _grad(a, vs) / m                       # (1/m) grad_v  as in Eq. 23 / 50
        grad_vp = grad_v.subs(dict(zip(vs, vps)))
        X = difference_gradient(grad_v, grad_vp)
        # X_H must be g = v - v' (in ker U); X_P = X_N = 0 identically.
        if name == "H":
            assert zero_vec(X - g)
        else:
            assert zero_vec(X)
        assert sp.simplify((X.T * U * XB)[0, 0]) == 0           # (A, anything) integrand == 0
    record("degeneracy (H,.)=(P,.)=(N,.)=0 from delta/delta f of VM energy, momentum, mass",
           IDENTITY, ["delta H/delta f = m|v|^2/2 (fields E,B carry no f-dependence)"])


def test_degeneracy_two_species_mass_weighting():
    """Multi-species convention X = (1/m_s) grad_v a_s - (1/m_s') grad_v' a_s' (arXiv:1707.01801 Eq. 23)."""
    v, vp = vec("v", 3), vec("w", 3)
    m1, m2 = sp.symbols("m1 m2", positive=True)
    # delta H/delta f_s = m_s |v|^2/2 ;  delta P_k/delta f_s = m_s v_k
    gradH_s1 = _grad(m1 * (v.T * v)[0, 0] / 2, list(v)) / m1
    gradH_s2 = _grad(m2 * (vp.T * vp)[0, 0] / 2, list(vp)) / m2
    assert zero_vec(gradH_s1 - gradH_s2 - (v - vp))
    for k in range(3):
        gP1 = _grad(m1 * v[k], list(v)) / m1
        gP2 = _grad(m2 * vp[k], list(vp)) / m2
        assert zero_vec(gP1 - gP2)
    U = landau_tensor(v - vp)
    assert zero_vec(U * (gradH_s1 - gradH_s2))
    record("two-species degeneracy: mass-weighted gradients give v-v' (energy), 0 (momentum)",
           IDENTITY)


# --------------------------------------------------------------------------
# C. Entropy gradient -> Landau operator, Maxwellian null space, Morrison's M
# --------------------------------------------------------------------------
@pytest.fixture(scope="module")
def homogeneous():
    vs, vps = sp.symbols("v1:4", real=True), sp.symbols("w1:4", real=True)
    f = sp.Function("f")
    return dict(vs=vs, vps=vps, f=f(*vs), fp=f(*vps),
                T=sp.Symbol("T", positive=True), kappa=sp.Symbol("kappa", positive=True))


def test_entropy_gradient_and_collision_operator_weak_form(homogeneous):
    """(A,F) = -(A,S) reproduces the Landau operator  d_t f = kappa T d_v . int U.(f' d f - f d' f') dv'."""
    h = homogeneous
    vs, vps, T, kappa, f, fp = h["vs"], h["vps"], h["T"], h["kappa"], h["f"], h["fp"]
    # S = -T int f ln f  -> delta S/delta f = -T (ln f + 1)
    s_dens = -T * f * sp.log(f)
    dS = functional_derivative(s_dens, [f], vs)[0]
    gradS = _grad(dS, vs)
    assert zero_vec(gradS + T * _grad(f, vs) / f)                    # grad_v dS/df = -T grad f / f
    gradSp = -T * _grad(fp, vps) / fp                                # same functional derivative evaluated at v'
    XS = difference_gradient(gradS, gradSp)
    g = sp.Matrix(vs) - sp.Matrix(vps)
    U = landau_tensor(g)
    gradf, gradfp = _grad(f, vs), _grad(fp, vps)
    J = fp * gradf - f * gradfp                                      # Landau flux  f' d f - f d' f'
    assert zero_vec(f * fp * XS + T * J)                             # M M' X_S = -T J   (M = f)

    # Weak form with an arbitrary test functional A = int psi f  (a = psi).
    psi = sp.Function("psi")
    gpsi = _grad(psi(*vs), vs)
    gpsip = _grad(psi(*vps), vps)
    X_psi = difference_gradient(gpsi, gpsip)
    # dA/dt|coll = (A,F) = (A,H) - (A,S) = -(A,S)   [(A,H)=0 by degeneracy]
    rate_bracket = -metric_integrand(X_psi, XS, f, fp, U, kappa)
    # Strong form: int psi d_t f = -C int int grad psi(v) . U(v-v') . J(v,v') dv dv'.
    # Relabelling v <-> v' gives the same integral with the roles exchanged explicitly:
    C = kappa * T

    def strong(grad_psi, fa, grad_fa, fb, grad_fb, gvec):
        Jab = fb * grad_fa - fa * grad_fb
        return -C * (grad_psi.T * landau_tensor(gvec) * Jab)[0, 0]

    unsym = strong(gpsi, f, gradf, fp, gradfp, g)
    swapped = strong(gpsip, fp, gradfp, f, gradf, -g)               # v <-> v' relabelled
    assert sp.simplify((unsym + swapped) / 2 - rate_bracket) == 0
    record("bracket (A,F) with S=-T int f ln f gives Landau operator, prefactor kappa*T",
           IDENTITY, ["spatially homogeneous", "M(f)=f", "(A,H)=0 (degeneracy)"],
           "weak form identity is pointwise after v<->v' symmetrisation")


def test_maxwellian_is_annihilated(homogeneous):
    h = homogeneous
    vs, vps, T = h["vs"], h["vps"], h["T"]
    n = sp.Symbol("n", positive=True)
    u = vec("u", 3)
    v, vp = sp.Matrix(vs), sp.Matrix(vps)
    dens = lambda w: n / (2 * sp.pi * T) ** sp.Rational(3, 2) * sp.exp(-((w - u).T * (w - u))[0, 0] / (2 * T))
    fM, fMp = dens(v), dens(vp)
    J = fMp * _grad(fM, vs) - fM * _grad(fMp, vps)
    g = v - vp
    assert zero_vec(J + fM * fMp * g / T)                          # J = -f f' g / T
    assert zero_vec(landau_tensor(g) * J)                          # U g = 0 => collision integrand vanishes
    record("drifting Maxwellian is annihilated by the Landau operator (integrand = 0)",
           IDENTITY, ["any n, T>0, drift u"])


def test_morrison_generalised_entropy_condition():
    """Morrison (1986) allows S = int s(f), weights M(f)M(f').  Derived condition: M s'' = -1."""
    F, Fp = sp.symbols("F Fp", positive=True)
    gF = vec("gf", 3)            # grad f at v
    gFp = vec("gfp", 3)          # grad f' at v'
    sigma = sp.Function("sigma")             # sigma = s''
    M = lambda y: -1 / sigma(y)               # imposes M s'' = -1
    # grad_v s'(f) = s''(f) grad f
    XS_weighted = M(F) * M(Fp) * (sigma(F) * gF - sigma(Fp) * gFp)
    target = -(M(Fp) * gF - M(F) * gFp)                       # -(M(f') d f - M(f) d' f')
    assert zero_vec(XS_weighted - target)
    # The two special cases quoted by Morrison:
    y = sp.Symbol("y", positive=True)
    s_boltz = -y * sp.log(y)
    assert sp.simplify(y * sp.diff(s_boltz, y, 2) + 1) == 0                      # M = f
    s_fd = -(y * sp.log(y) + (1 - y) * sp.log(1 - y))
    assert sp.simplify((y * (1 - y)) * sp.diff(s_fd, y, 2) + 1) == 0              # M = f(1-f)
    eps = sp.Symbol("epsilon", real=True)
    f_fd = 1 / (sp.exp(eps) + 1)
    assert sp.simplify(sp.diff(s_fd, y).subs(y, f_fd) - eps) == 0               # s'(f_FD) = epsilon
    record("generalised M(f), s(f): M s'' = -1 reproduces Landau (M=f) and Fermi-Dirac (M=f(1-f))",
           IDENTITY, ["condition derived here; Morrison's printed form was garbled in extraction"])


# --------------------------------------------------------------------------
# D. Poisson-bracket side
# --------------------------------------------------------------------------
@pytest.mark.parametrize("dim", [1, 2])
def test_vlasov_lie_poisson_antisymmetry_via_framework_bracket(dim):
    """{A,B} = int f [a,b] = int a J[b],  J[b] = d_v(f b_x) - d_x(f b_v), with f frozen."""
    xs = sp.symbols(f"x1:{dim + 1}", real=True)
    vs = sp.symbols(f"v1:{dim + 1}", real=True)
    coords = list(xs) + list(vs)
    fbg = sp.Function("fbg")(*coords)

    def J(b):
        return sum(sp.diff(fbg * sp.diff(b, x), v) - sp.diff(fbg * sp.diff(b, v), x)
                   for x, v in zip(xs, vs))

    br = Bracket([[J]], coords, name="Vlasov Lie-Poisson (frozen f)")
    verdict = br.check("antisymmetric")
    assert verdict.status == IDENTITY, verdict
    # J really is the adjoint form of f[a,b]: a J[b] - f [a,b] is a total divergence.
    a, b = sp.Function("a")(*coords), sp.Function("b")(*coords)
    diff_density = sp.expand(a * J(b) - lie_poisson_density(fbg, a, b, xs, vs, 1))   # fbg stands for f/m (normalised units)
    assert is_total_divergence(diff_density, [a, b], coords)
    record(f"Vlasov Lie-Poisson bracket antisymmetric ({dim}D{dim}V)", verdict.status,
           verdict.assumptions)


def test_vlasov_lie_poisson_negative_control():
    x, v = sp.symbols("x v", real=True)
    fbg = sp.Function("fbg")(x, v)
    bad = lambda b: sp.diff(fbg * sp.diff(b, x), v) + sp.diff(fbg * sp.diff(b, v), x)   # sign error
    assert Bracket([[bad]], [x, v], name="bad").check("antisymmetric").status == FAILED


@pytest.mark.parametrize("dim", [1, 2])
def test_canonical_bracket_jacobi(dim):
    """Jacobi of [ , ]_c (the Lie-Poisson Jacobi for Vlasov reduces to this by the standard argument)."""
    xs = sp.symbols(f"x1:{dim + 1}", real=True)
    vs = sp.symbols(f"v1:{dim + 1}", real=True)
    coords = list(xs) + list(vs)
    a, b, c = [sp.Function(n)(*coords) for n in "abc"]

    def br(p, q):
        return sum(sp.diff(p, x) * sp.diff(q, v) - sp.diff(q, x) * sp.diff(p, v)
                   for x, v in zip(xs, vs))

    jac = br(a, br(b, c)) + br(b, br(c, a)) + br(c, br(a, b))
    assert sp.expand(jac) == 0
    record(f"canonical bracket Jacobi identity ({dim}D{dim}V)", IDENTITY,
           [], "Lie-Poisson Jacobi for Vlasov follows from this (standard argument, not re-derived)")


ENTROPIES = {
    "boltzmann": lambda y: -y * sp.log(y),
    "quadratic": lambda y: -y ** 2 / 2,
    "fermi-dirac": lambda y: -(y * sp.log(y) + (1 - y) * sp.log(1 - y)),
}


@pytest.mark.parametrize("name", list(ENTROPIES))
def test_entropy_is_casimir_of_vlasov_maxwell_bracket(name):
    """{A,S}=0 for S=int s(f): each coupling term reduces to a total divergence."""
    y = sp.Symbol("y", positive=True)
    s = ENTROPIES[name](y)
    sp_ = sp.diff(s, y)                                       # s'(f)
    # 1) Vlasov term:  f [a, s'(f)]  -- 1D1V
    x, v = sp.symbols("x v", real=True)
    f, a = sp.Function("f")(x, v), sp.Function("a")(x, v)
    sprime = sp_.subs(y, f)
    d1 = sp.expand(f * (sp.diff(a, x) * sp.diff(sprime, v) - sp.diff(sprime, x) * sp.diff(a, v)))
    assert is_total_divergence(d1, [f, a], [x, v])
    # 2) E-coupling:  f grad_v s'(f) . dA/dE   (dA/dE constant in v) -- 3V
    vs = sp.symbols("v1:4", real=True)
    f3, a3 = sp.Function("f")(*vs), sp.Function("a")(*vs)
    dAE = vec("dAE", 3)
    s3 = sp_.subs(y, f3)
    d2 = sp.expand(f3 * (_grad(s3, vs).T * dAE)[0, 0])
    assert is_total_divergence(d2, [f3], list(vs))
    # 3) B-coupling:  f B . (grad a x grad s'(f))
    B = vec("B", 3)
    d3 = sp.expand(f3 * (B.T * _grad(a3, vs).cross(_grad(s3, vs)))[0, 0])
    assert is_total_divergence(d3, [f3, a3], list(vs))
    # 4) delta S/delta E = delta S/delta B = 0 kills the remaining terms (S has no field dependence).
    record(f"S=int s(f) ({name}) is a Casimir of the Vlasov-Maxwell bracket", IDENTITY,
           ["boundary terms vanish", "dS/dE = dS/dB = 0", "dA/dE, B independent of v"])


def test_casimir_negative_control():
    """If the E-coupling vector depended on v, the term is f grad s' . c(v) = -grad f . v, which leaves 3 f."""
    vs = sp.symbols("v1:4", real=True)
    f = sp.Function("f")(*vs)
    wrong = sp.expand(f * (_grad(-sp.log(f) - 1, vs).T * sp.Matrix(vs))[0, 0])
    assert not is_total_divergence(wrong, [f], list(vs))


def test_vm_poisson_integrand_antisymmetric_pointwise():
    f = sp.Symbol("f", positive=True)
    c1, c2, c3, c4 = sp.symbols("c1 c2 c3 c4", real=True)
    B = vec("B", 3)
    data = {k: vec(k, 3) for k in ["Af", "Bf", "AE", "BE", "AB", "BB", "cAE", "cBE"]}
    aX, bX = vec("aX", 3), vec("bX", 3)

    def lie(pa_x, pa_v, pb_x, pb_v):
        return f * ((pa_x.T * pb_v)[0, 0] - (pb_x.T * pa_v)[0, 0])

    def integrand(A, Bd, lie_val):
        return vm_poisson_integrand(f, c1, c2, B, lie_val, A["f"], Bd["f"], A["E"], Bd["E"],
                                    A["B"], Bd["B"], A["cE"], Bd["cE"], c3)

    A = dict(f=data["Af"], E=data["AE"], B=data["AB"], cE=data["cAE"])
    Bd = dict(f=data["Bf"], E=data["BE"], B=data["BB"], cE=data["cBE"])
    lAB = lie(aX, data["Af"], bX, data["Bf"])
    lBA = lie(bX, data["Bf"], aX, data["Af"])
    total = integrand(A, Bd, lAB) + integrand(Bd, A, lBA)
    assert sp.expand(total) == 0
    record("Vlasov-Maxwell Poisson integrand antisymmetric pointwise (4 terms)", IDENTITY,
           [], "Jacobi of the full bracket is NOT checked here")


def test_bracket_reproduces_vlasov_maxwell_equations_of_motion():
    """dF/dt = {F,H} with H = int m|v|^2 f/2 + eps0|E|^2/2 + |B|^2/(2 mu0) must give
    d_t f = -v.grad_x f - (q/m)(E + v x B).grad_v f ,  d_t E = c^2 curl B - j/eps0 ,  d_t B = -curl E
    (arXiv:1707.01801 Eq. 41a-c).  This pins the relative signs/constants of terms 2-4, which
    antisymmetry cannot."""
    xs, vs = sp.symbols("x1:4", real=True), sp.symbols("v1:4", real=True)
    coords = list(xs) + list(vs)
    q, m, eps0, mu0 = sp.symbols("q m eps0 mu0", positive=True)
    f, a = sp.Function("f")(*coords), sp.Function("a")(*coords)
    E = sp.Matrix([sp.Function(f"E{i}")(*xs) for i in range(1, 4)])
    B = sp.Matrix([sp.Function(f"B{i}")(*xs) for i in range(1, 4)])
    v = sp.Matrix(vs)
    zero = sp.zeros(3, 1)

    def curl(F):
        return sp.Matrix([sp.diff(F[2], xs[1]) - sp.diff(F[1], xs[2]),
                          sp.diff(F[0], xs[2]) - sp.diff(F[2], xs[0]),
                          sp.diff(F[1], xs[0]) - sp.diff(F[0], xs[1])])

    hf = m * (v.T * v)[0, 0] / 2                    # delta H/delta f
    dHf, dHE, dHB = _grad(hf, vs), eps0 * E, B / mu0

    def bracket(lie, dAf, dAE, dAB, cAE, qm2=q / m ** 2):
        return vm_poisson_integrand(f, q / (eps0 * m), qm2, B, lie, dAf, dHf, dAE, dHE,
                                    dAB, dHB, cAE, eps0 * curl(E), 1 / eps0)

    # --- Vlasov equation: F = int a f
    lie = lie_poisson_density(f, a, hf, xs, vs, m)
    rhs_f = -sum(v[i] * sp.diff(f, xs[i]) for i in range(3)) \
        - (q / m) * ((E + v.cross(B)).T * _grad(f, vs))[0, 0]

    def vlasov_residual(qm2):
        return sp.expand(bracket(lie, _grad(a, vs), zero, zero, zero, qm2) - a * rhs_f)

    assert is_total_divergence(vlasov_residual(q / m ** 2), [f, a], coords)
    # negative control: flipping the sign of the B-coupling term must break it
    assert not is_total_divergence(vlasov_residual(-q / m ** 2), [f, a], coords)

    # --- Ampere: F = int e . E  (e a generic vector field of x)
    e = sp.Matrix([sp.Function(f"e{i}")(*xs) for i in range(1, 4)])
    densE = bracket(0, zero, e, zero, curl(e))
    t2 = sp.expand(densE - (curl(e).T * B)[0, 0] / (eps0 * mu0))
    assert sp.simplify(t2 + q / eps0 * f * (v.T * e)[0, 0]) == 0           # -> -(j/eps0).e after int dv (j = q int v f)
    ampere_div = sp.expand((curl(e).T * B)[0, 0] - (e.T * curl(B))[0, 0])   # curl e.B - e.curl B = div(e x B)
    assert is_total_divergence(ampere_div, list(e) + list(B), list(xs))
    # --- Faraday: F = int beta . B
    beta = sp.Matrix([sp.Function(f"beta{i}")(*xs) for i in range(1, 4)])
    densB = bracket(0, zero, zero, beta, zero)
    assert sp.simplify(densB + (beta.T * curl(E))[0, 0]) == 0              # d_t B = -curl E
    record("{F,H} reproduces Vlasov-Maxwell equations of motion (Eq. 41a-c), incl. signs/constants "
           "of the E- and B-coupling terms", IDENTITY,
           ["boundary terms vanish", "int dv f v = j/q for the Ampere current"],
           "flipping the B-coupling sign is detected")


def test_full_vm_jacobi_is_cited_not_verified():
    record("Jacobi identity of the full Vlasov-Maxwell bracket", CITED, [],
           "standard result in the plasma Hamiltonian literature (Morrison-Greene, Marsden-Weinstein); "
           "this test does not verify it")


# --------------------------------------------------------------------------
# E. Monte-Carlo numerical observations (Landau double integral, 6D)
# --------------------------------------------------------------------------
class Mixture:
    """Normalised (mass 1) mixture of isotropic Gaussians in 3V, with analytic grad ln f."""

    def __init__(self, w, u, T):
        self.w, self.u, self.T = np.asarray(w, float), np.asarray(u, float), np.asarray(T, float)
        assert self.u.shape == (len(self.w), 3) and np.isclose(self.w.sum(), 1.0)

    def sample(self, rng, n):
        k = rng.choice(len(self.w), size=n, p=self.w)
        return self.u[k] + rng.standard_normal((n, 3)) * np.sqrt(self.T[k])[:, None]

    def grad_ln_f(self, v):
        dens = np.zeros(len(v))
        grad = np.zeros_like(v)
        for w, u, T in zip(self.w, self.u, self.T):
            d = v - u
            nk = w * (2 * np.pi * T) ** -1.5 * np.exp(-(d ** 2).sum(1) / (2 * T))
            dens += nk
            grad += nk[:, None] * (-d / T)
        return grad / dens[:, None]


def U_dot(g, y):
    """U(g) y = (|g|^2 y - g (g.y)) / |g|^3, row-wise."""
    g2 = (g ** 2).sum(1)
    return (g2[:, None] * y - g * (g * y).sum(1)[:, None]) / g2[:, None] ** 1.5


def _mc_data(mix, n, seed):
    rng = np.random.default_rng(seed)
    v, vp = mix.sample(rng, n), mix.sample(rng, n)
    dL = mix.grad_ln_f(v) - mix.grad_ln_f(vp)          # grad ln f - grad' ln f'
    g = v - vp
    return v, vp, g, dL, U_dot(g, dL)


KAPPA, TEMP, SEED, NS = 1.0, 1.0, 20261218, 1_000_000   # explicit experiment parameters


def test_mc_h_theorem_and_conservation_bimodal():
    mix = Mixture(w=[0.6, 0.4], u=[[1.5, 0, 0], [-1.0, 0.5, 0]], T=[0.5, 1.2])
    v, vp, g, dL, UdL = _mc_data(mix, NS, SEED)
    # dS/dt = (kappa T^2/2) N^2 E[dL.U.dL]   (N = 1 by normalisation)
    q = (dL * UdL).sum(1)
    dSdt = 0.5 * KAPPA * TEMP ** 2 * q.mean()
    se = 0.5 * KAPPA * TEMP ** 2 * q.std(ddof=1) / np.sqrt(NS)
    # independent route: dS/dt = -T int ln f d_t f = kappa T^2 N^2 E[grad ln f(v) . U . dL]  (strong form)
    strong = KAPPA * TEMP ** 2 * (mix.grad_ln_f(v) * UdL).sum(1)
    dd = strong - 0.5 * KAPPA * TEMP ** 2 * q
    assert abs(dd.mean()) < 4 * dd.std(ddof=1) / np.sqrt(NS)
    assert q.min() >= -1e-9 * q.max()                       # pointwise nonnegativity
    assert dSdt > 10 * se > 0                               # strictly positive, many sigma
    # energy and momentum: X_psi . U . dL vanishes pointwise (X = 2g, 0)
    for X in (2 * g, np.zeros_like(g)):
        rate = (X * UdL).sum(1)
        assert np.abs(rate).max() < 1e-9 * np.abs(UdL).sum(1).max() * max(1.0, np.abs(g).max())
    record("bimodal f: dS/dt > 0; energy & momentum rates vanish pointwise", NUMERICAL,
           [f"seed={SEED}", f"N={NS}", "mixture w=(.6,.4)"],
           f"dS/dt = {dSdt:.4f} +/- {se:.4f}")


def test_mc_weak_form_symmetrisation_matches_strong_form():
    """psi = |v|^4: unsymmetrised strong-form estimator vs bracket (symmetrised) estimator."""
    mix = Mixture(w=[0.6, 0.4], u=[[1.5, 0, 0], [-1.0, 0.5, 0]], T=[0.5, 1.2])
    v, vp, g, dL, UdL = _mc_data(mix, NS, SEED + 1)
    gpsi = lambda w: 4 * (w ** 2).sum(1)[:, None] * w
    C = KAPPA * TEMP
    strong = -C * (gpsi(v) * UdL).sum(1)                    # -C grad psi . U . J / (f f')
    bracket = -0.5 * C * ((gpsi(v) - gpsi(vp)) * UdL).sum(1)
    diff = strong - bracket
    se_diff = diff.std(ddof=1) / np.sqrt(NS)
    se_b = bracket.std(ddof=1) / np.sqrt(NS)
    assert abs(diff.mean()) < 4 * se_diff                   # same expectation
    assert abs(bracket.mean()) > 5 * se_b                   # and not the trivial 0 = 0
    record("bimodal f: strong-form and bracket-form rate of int |v|^4 f agree", NUMERICAL,
           [f"seed={SEED + 1}", f"N={NS}"],
           f"rate = {bracket.mean():.4f} +/- {se_b:.4f}")


def test_mc_maxwellian_is_stationary_and_zero_entropy_production():
    mix = Mixture(w=[1.0], u=[[0.7, -0.2, 0.1]], T=[0.8])
    v, vp, g, dL, UdL = _mc_data(mix, 200_000, SEED + 2)
    assert np.abs(UdL).max() < 1e-9 * np.abs(dL).max()
    record("single Maxwellian: U.dL = 0 to roundoff (equilibrium)", NUMERICAL,
           [f"seed={SEED + 2}", "N=200000"])


def test_mc_negative_control_wrong_tensor_not_degenerate():
    """Using delta_ij/|g| (no projector) must break energy conservation -- the test is sensitive."""
    mix = Mixture(w=[0.6, 0.4], u=[[1.5, 0, 0], [-1.0, 0.5, 0]], T=[0.5, 1.2])
    v, vp, g, dL, _ = _mc_data(mix, 50_000, SEED + 3)
    bad = dL / np.linalg.norm(g, axis=1)[:, None]
    assert np.abs((2 * g * bad).sum(1)).mean() > 1e-2


# --------------------------------------------------------------------------
def test_zz_print_report(capsys):
    """Run with ``pytest -s tests/test_vlasov_maxwell_landau.py`` to see the ledger."""
    with capsys.disabled():
        print("\n--- VML verification ledger ---")
        for v in VERDICTS:
            print(v)
    assert not any(v.status == FAILED for v in VERDICTS)
