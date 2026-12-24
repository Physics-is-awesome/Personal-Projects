"""
Bracket-first verification report for the 1D1V metriplectic layer.

All quantitative claims are returned as [`Verdict`](@ref)s in a
[`StructureReport`](@ref) with explicit assumptions and tolerances. The report
does not claim a discrete Jacobi identity or exact discrete entropy Casimir:
those remain explicitly open and record measured diagnostics where available.
"""

"""
    bracket_test_initial_data(x, v)

Smooth positive doubly periodic test state used by the bracket oracle:
`1.2 + 0.2 sin(x) + 0.1 cos(v) + 0.05 cos(x-v)`.
"""
bracket_test_initial_data(x, v) =
    1.2 + 0.2 * sin(x) + 0.1 * cos(v) + 0.05 * cos(x - v)

function _maxabs(values)
    return isempty(values) ? 0.0 : Float64(maximum(abs, values))
end

function _stack_node_gradient(values_by_node, dim::Int)
    out = Float64[]
    for p in eachindex(values_by_node)
        node = values_by_node[p]
        length(node) == dim ||
            throw(DimensionMismatch("expected node gradient of length $dim"))
        for a in 1:dim
            push!(out, Float64(node[a]))
        end
    end
    return out
end

"""
    bracket_structure_report(; Nx=2, Nv=2, px=2, pv=2, ...)

Run the bracket-first verification suite and return a `StructureReport` of
numeric and open verdicts covering entropy identities, functional gradients,
Poisson antisymmetry, the 1D1V Landau-zero identity, d>=2 nodal Landau kernel
and bracket structure, and bracket-model checks.
"""
function bracket_structure_report(; Nx::Integer=2, Nv::Integer=2,
                                  px::Integer=2, pv::Integer=2,
                                  nqx::Integer=px + 2,
                                  nqv::Integer=pv + 2,
                                  eps::Real=0.1,
                                  kappa::Real=1.0,
                                  mass::Real=1.0,
                                  xbounds::Tuple{<:Real,<:Real}=(-pi, pi),
                                  vbounds::Tuple{<:Real,<:Real}=(-pi, pi))
    report = StructureReport("MetriplecticDG 1D1V bracket report")
    mesh = uniform_product_mesh(xbounds[1], xbounds[2], Nx,
                                vbounds[1], vbounds[2], Nv)
    space = ProductDGSpace(px, pv, nqx, nqv, mesh)
    bc = ProductBoundaryConditions(xperiodic=true, vperiodic=true)
    conn = build_connectivity(space.mesh, bc)
    poisson = PoissonStructure1D1V(space, conn)
    family = BoltzmannEntropy()
    metric = LandauMetricStructure(space, family; kappa=kappa, eps=0.0)
    model = MetriplecticBracketModel(space, poisson, metric, family; mass=mass)
    data = poisson.nodal.quadrature
    N = ndofs_total(space)
    u = to_global_vector(project_field(bracket_test_initial_data, space))
    base_assumptions = model_assumptions(model)
    push!(base_assumptions,
          "uniform affine periodic 1D1V mesh x=[$(xbounds[1]),$(xbounds[2])], v=[$(vbounds[1]),$(vbounds[2])]",
          "Float64 arithmetic")

    # ------------------------------------------------------------------
    # Entropy families and functional derivatives
    # ------------------------------------------------------------------
    f_probe = 0.4
    morrison_violation = max(_maxabs([morrison_residual(fam, f_probe)
                                      for fam in (BoltzmannEntropy(),
                                                  QuadraticEntropy(),
                                                  FermiDiracEntropy())]), 0.0)
    add_verdict!(report, numerical_verdict(
        "Morrison residual M(f) s''(f) + 1 vanishes for all entropy families",
        morrison_violation, 1e-12;
        assumptions=["analytic identity evaluated at f=0.4 in Float64",
                     "Boltzmann, quadratic, and Fermi-Dirac families"],
        detail="maximum absolute Morrison residual over three families"))

    dfd = 1e-6
    deriv_violation = 0.0
    for fam in (BoltzmannEntropy(), QuadraticEntropy(), FermiDiracEntropy())
        fd = (entropy_density(fam, f_probe + dfd) -
              entropy_density(fam, f_probe - dfd)) / (2 * dfd)
        deriv_violation = max(deriv_violation,
                              abs(fd - entropy_prime(fam, f_probe)))
    end
    add_verdict!(report, numerical_verdict(
        "finite-difference entropy density derivative matches s'(f)",
        deriv_violation, 1e-8;
        assumptions=["central difference step 1e-6 at f=0.4",
                     "Boltzmann, quadratic, and Fermi-Dirac families"],
        detail="maximum |central-difference derivative - entropy_prime|"))

    u_fd = to_global_vector(project_field((x, v) -> 0.4, space))
    du = sin.(1:N)
    def_fd = 1e-6
    gradient_violation = 0.0
    gradient_relation_violation = 0.0
    for (F, state) in (
            (EntropyFunctional(BoltzmannEntropy()), u),
            (EntropyFunctional(QuadraticEntropy()), u),
            (EntropyFunctional(FermiDiracEntropy()), u_fd),
            (KineticEnergyFunctional(mass), u),
            (FreeEnergyFunctional(KineticEnergyFunctional(mass),
                                  EntropyFunctional(BoltzmannEntropy())), u),
        )
        valp = functional_value(F, space, state .+ def_fd .* du, data)
        valm = functional_value(F, space, state .- def_fd .* du, data)
        fd = (valp - valm) / (2 * def_fd)
        g = functional_gradient(F, space, state, data)
        d = functional_variational_derivative(F, space, state, data)
        gradient_violation = max(gradient_violation,
                                 abs(fd - sum(g .* du)))
        gradient_relation_violation = max(
            gradient_relation_violation,
            _maxabs(global_mass_apply(space, d) .- g))
    end
    add_verdict!(report, numerical_verdict(
        "functional gradients agree with central differences of quadrature functionals",
        gradient_violation, 1e-6;
        assumptions=vcat(base_assumptions,
                         ["central difference step 1e-6 along deterministic direction sin(i)"],
                         ["positive test state for Boltzmann/quadratic/Fermi-Dirac entropy",
                          "kinetic energy and generalized free energy included"]),
        detail="maximum |directional difference - gradF dot du|"))
    add_verdict!(report, numerical_verdict(
        "variational derivative satisfies M delta_h F = grad_u F",
        gradient_relation_violation, 1e-12;
        assumptions=vcat(base_assumptions,
                         ["diagonal product DG mass matrix and exact mass solve"]),
        detail="maximum |M delta_h F - grad_u F| over test functionals"))

    # ------------------------------------------------------------------
    # Poisson structure and bracket model
    # ------------------------------------------------------------------
    J = poisson_operator_matrix(poisson, u)
    skew_violation = _maxabs(J .+ transpose(J))
    add_verdict!(report, numerical_verdict(
        "discrete Poisson matrix J(u) is skew-symmetric by construction",
        skew_violation, 1e-12;
        assumptions=vcat(base_assumptions,
                         ["J(u) = Ux' diag(w f) Uv - Uv' diag(w f) Ux"]),
        detail="maximum absolute entry of J + J^T"))

    GA = sin.(1:N);
    GB = cos.(1:N);
    antisym_violation = abs(
        poisson_bracket_gradients(poisson, u, GA, GB) +
        poisson_bracket_gradients(poisson, u, GB, GA))
    add_verdict!(report, numerical_verdict(
        "discrete Poisson bracket is antisymmetric on test gradients",
        antisym_violation, 1e-12;
        assumptions=vcat(base_assumptions,
                         ["deterministic gradient vectors GA=sin(i), GB=cos(i)"]),
        detail="|{A,B}_h + {B,A}_h|"))

    rhs = metriplectic_rhs(model, u, 0.0)
    gradH = functional_gradient(model.energy, space, u, data)
    gradS = functional_gradient(model.entropy, space, u, data)
    gradF = gradH .- gradS
    poisson_only = poisson_apply(poisson, u, gradF)
    rhs_split_violation = _maxabs(rhs .- poisson_only)
    add_verdict!(report, numerical_verdict(
        "bracket RHS du/dt = J gradF + G gradF equals Poisson-only term on 1D1V",
        rhs_split_violation, 1e-13;
        assumptions=vcat(base_assumptions,
                         ["physical Landau metric operator G is identically zero in d=1"]),
        detail="maximum |rhs - J gradF|"))

    mass_rate = abs(mass_functional(space, rhs))
    add_verdict!(report, numerical_verdict(
        "bracket-generated RHS has zero phase-space mass rate",
        mass_rate, 1e-12;
        assumptions=vcat(base_assumptions,
                         ["mass gradient lies in kernel of discrete Poisson and zero metric operator"]),
        detail="|mass_functional(space, rhs)|"))

    # Coordinate-function Jacobi diagnostic (reported as open, not a guarantee).
    Js = Vector{Matrix{Float64}}(undef, N)
    for l in 1:N
        el = zeros(Float64, N)
        el[l] = 1.0
        Js[l] = poisson_operator_matrix(poisson, el)
    end
    jacobi_max = 0.0
    jacobi_scale = 0.0
    for i in 1:N, j in 1:N, k in 1:N
        val = 0.0
        for l in 1:N
            val += Js[l][j, k] * J[l, i] +
                   Js[l][k, i] * J[l, j] +
                   Js[l][i, j] * J[l, k]
        end
        jacobi_max = max(jacobi_max, abs(val))
        jacobi_scale = max(jacobi_scale, abs(J[i, j]) * norm(J))
    end
    jacobi_rel = jacobi_scale == 0 ? 0.0 : jacobi_max / jacobi_scale
    add_verdict!(report, Verdict(
        "discrete Poisson Jacobi identity is not established analytically",
        :open;
        assumptions=vcat(base_assumptions,
                         ["no analytic Jacobi proof for product DG Poisson structure"]),
        detail="coordinate-function cyclic residual relative diagnostic = $jacobi_rel; no Jacobi guarantee is claimed"))

    casimir_rel = norm(J * gradS) / norm(gradS)
    add_verdict!(report, Verdict(
        "discrete local-entropy Casimir {A,S}=0 is not established analytically",
        :open;
        assumptions=vcat(base_assumptions,
                         ["local entropy functional evaluated at quadrature nodes",
                          "no analytic discrete Casimir identity claimed"]),
        detail="observed relative ||J gradS|| = $casimir_rel on test state"))

    # ------------------------------------------------------------------
    # Landau kernel and metric bracket
    # ------------------------------------------------------------------
    k1 = LandauKernel(1, 0.0)
    U1 = landau_tensor(k1, [0.37])
    add_verdict!(report, Verdict(
        "Landau tensor U_eps vanishes identically in one velocity dimension",
        :identity;
        assumptions=String["d=1 velocity dimension",
                           "U_eps(g) = (|g|^2 I - g g^T)/(|g|^2 + eps^2)^(3/2)",
                           "same-node pairs omitted"],
        detail="U_11 = (1 - g_1^2/|g|^2)/|g| = 0; sample numerical norm = $(_maxabs(U1))"))

    Gmat = metric_operator_matrix(metric, u)
    metric_zero_violation = _maxabs(Gmat)
    add_verdict!(report, numerical_verdict(
        "physical Landau metric operator G vanishes on the 1D1V mesh (d=1)",
        metric_zero_violation, 0.0;
        assumptions=vcat(base_assumptions,
                         ["d=1 velocity dimension implies U_eps=0",
                          "kernel dimension 1, eps=$(metric.kernel.eps), kappa=$(metric.kappa)"]),
        detail="maximum absolute entry of G"))

    g2 = [0.3, -0.4]
    for eps_test in (0.0, Float64(eps))
        k2 = LandauKernel(2, eps_test)
        U2 = landau_tensor(k2, g2)
        eps_assumptions = String[
            "d=2 velocity dimension",
            eps_test == 0 ? "physical kernel eps=0 (explicit singular regularization choice)" :
                            "regularized kernel eps=$eps_test assumption",
            "sample separation g=(0.3,-0.4)",
        ]
        add_verdict!(report, report_symmetry(
            U2; claim="Landau tensor U_eps is symmetric",
            atol=1e-12, assumptions=eps_assumptions))
        add_verdict!(report, report_psd(
            U2; claim="Landau tensor U_eps is positive semidefinite",
            atol=1e-12, assumptions=eps_assumptions))
        add_verdict!(report, numerical_verdict(
            "Landau tensor U_eps is tangent to the relative velocity",
            norm(U2 * g2), 1e-12;
            assumptions=eps_assumptions,
            detail="|U_eps(g) g|"))
    end

    nodes = [[1.0, 0.0], [-1.0, 0.0], [0.0, 1.0], [0.0, -1.0]]
    weights = fill(0.25, 4)
    bracket = NodalLandauBracket(nodes, weights, kappa,
                                 LandauKernel(2, Float64(eps)), family)
    fvals = [1.2, 1.1, 1.15, 1.05]
    L = assemble_landau_psd_matrix(bracket, fvals)
    nodal_assumptions = String[
        "d=2 velocity dimension, 4 velocity nodes",
        "weights=(0.25,0.25,0.25,0.25), kappa=$kappa",
        "regularized kernel eps=$eps (explicit assumption)",
        "Boltzmann entropy mobility M(f)=f at positive nodal f values",
        "same-node pairs omitted",
    ]
    add_verdict!(report, report_symmetry(
        L; claim="nodal Landau matrix L_PSD is symmetric",
        atol=1e-12, assumptions=nodal_assumptions))
    add_verdict!(report, report_psd(
        L; claim="nodal Landau matrix L_PSD is positive semidefinite",
        atol=1e-12, assumptions=nodal_assumptions))

    G_mass = zeros(8)
    G_px = _stack_node_gradient([[1.0, 0.0] for _ in 1:4], 2)
    G_py = _stack_node_gradient([[0.0, 1.0] for _ in 1:4], 2)
    G_energy = _stack_node_gradient(nodes, 2)
    null_matrix = hcat(G_mass, G_px, G_py, G_energy)
    add_verdict!(report, report_nullspace(
        L, null_matrix;
        claim="nodal Landau matrix annihilates mass, momentum, and energy gradients (d=2)",
        atol=1e-12, assumptions=nodal_assumptions))

    GA8 = sin.(1:8)
    GB8 = cos.(1:8)
    b_direct = landau_bracket(bracket, fvals, GA8, GB8)
    b_matrix = -0.5 * sum(GA8 .* (L * GB8))
    add_verdict!(report, numerical_verdict(
        "nodal Landau bracket equals -1/2 G_A' L_PSD G_B",
        abs(b_direct - b_matrix), 1e-12;
        assumptions=nodal_assumptions,
        detail="|direct bracket - matrix quadratic form|"))

    metric_sym_violation = abs(
        landau_bracket(bracket, fvals, GA8, GB8) -
        landau_bracket(bracket, fvals, GB8, GA8))
    metric_sign_violation = max(
        0.0, landau_bracket(bracket, fvals, GA8, GA8))
    add_verdict!(report, numerical_verdict(
        "nodal Landau bracket is symmetric and negative semidefinite",
        max(metric_sym_violation, metric_sign_violation), 1e-12;
        assumptions=nodal_assumptions,
        detail="max symmetry violation and positive part of quadratic form"))

    return report
end

"""
    run_bracket_oracle(; kwargs...)

Alias for [`bracket_structure_report`](@ref).
"""
run_bracket_oracle(; kwargs...) = bracket_structure_report(; kwargs...)
