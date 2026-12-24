@testset "Domain tags, strict flux selection, and boundary closures" begin
    @testset "domain vocabulary and tagged terms" begin
        @test DOMAIN_TAGS == (:K, :Fx, :Fv, :dOmegaX, :dOmegaV)
        for tag in DOMAIN_TAGS
            @test isdomain(tag)
        end
        @test !isdomain(:K2)
        @test !isdomain(:dOmega)
        @test domain_axis(:Fx) === :x
        @test domain_axis(:dOmegaX) === :x
        @test domain_axis(:Fv) === :v
        @test domain_axis(:dOmegaV) === :v
        @test_throws ArgumentError domain_axis(:K)
        @test_throws ArgumentError domain_axis(:bad)

        t1 = IntegralTerm(:K, (x, v, t) -> x + v + t, "vlasov-volume")
        t2 = IntegralTerm(:Fx, (x, v, t) -> 1.0, "x-flux")
        @test t1.domain === :K
        @test t1.tag == "vlasov-volume"
        @test t1.integrand(1.0, 2.0, 3.0) == 6.0
        @test t2.domain === :Fx
        @test t2.tag == "x-flux"
        @test_throws ArgumentError IntegralTerm(:bad, x -> x, "tag")
        @test_throws ArgumentError IntegralTerm(:K, x -> x, "")
        @test_throws ArgumentError IntegralTerm(:K, x -> x, "   ")

        groups = domain_groups([t1, t2, IntegralTerm(:K, x -> 1, "second")])
        @test Set(keys(groups)) == Set((:K, :Fx))
        @test length(groups[:K]) == 2
        @test groups[:K][1].tag == "vlasov-volume"
        @test groups[:K][2].tag == "second"
        @test groups[:Fx][1].tag == "x-flux"
        @test_throws ArgumentError domain_groups([t1, "not a term"])
    end

    @testset "FluxSelection and strict lookup" begin
        sel = FluxSelection((:hyperbolic, :Fx) => Central(),
                            (:hyperbolic, :Fv) => Upwind())
        @test has_flux(sel, :hyperbolic, :Fx)
        @test has_flux(sel, :hyperbolic, :Fv)
        @test !has_flux(sel, :hyperbolic, :dOmegaX)
        @test select_flux(sel, :hyperbolic, :Fx) isa Central
        @test select_flux(sel, :hyperbolic, :Fv) isa Upwind
        @test flux_keys(sel) == [(:hyperbolic, :Fx), (:hyperbolic, :Fv)]
        @test_throws ArgumentError select_flux(sel, :hyperbolic, :dOmegaX)
        @test_throws ArgumentError select_flux(sel, :elliptic, :Fx)
        err = try
            select_flux(sel, :hyperbolic, :K)
            nothing
        catch e
            e
        end
        @test err isa ArgumentError
        @test occursin(":hyperbolic", sprint(showerror, err))
        @test occursin(":K", sprint(showerror, err))

        @test_throws ArgumentError FluxSelection((:hyperbolic, :Fx) => Central(),
                                                 (:hyperbolic, :Fx) => Upwind())
        @test_throws ArgumentError FluxSelection((:elliptic, :Fx) => Central())
        @test_throws ArgumentError FluxSelection((:hyperbolic, :bad) => Central())
        @test_throws ArgumentError FluxSelection((:hyperbolic, :Fx) => 42)
        @test_throws ArgumentError FluxSelection(:hyperbolic => Central())
        @test_throws ArgumentError FluxSelection((:hyperbolic,) => Central())

        d = FluxSelection(Dict((:hyperbolic, :Fx) => Central()))
        @test has_flux(d, :hyperbolic, :Fx)
        @test !has_flux(d, :hyperbolic, :Fv)
        @test_throws ArgumentError select_flux(d, :hyperbolic, :Fv)

        # Any valid domain tag is allowed in the table; unsupported combinations
        # are not silently aliased to something else.
        extra = FluxSelection((:hyperbolic, :K) => Central())
        @test select_flux(extra, :hyperbolic, :K) isa Central
    end

    @testset "advection policy values and legacy compatibility" begin
        for policy in (Central(), Upwind())
            for speed in (3.0, -2.0, 0.0)
                u_minus, u_plus = 2.0, 4.0
                got = advection_flux(policy, u_minus, u_plus, speed)
                if policy isa Central
                    @test got ≈ (speed / 2) * (u_minus + u_plus)
                else
                    expected = speed >= 0 ? speed * u_minus : speed * u_plus
                    @test got ≈ expected
                end
            end
        end
        @test advection_flux(Central(), 2.0, 4.0, 0.0) == 0.0
        @test advection_flux(Upwind(), 2.0, 4.0, 0.0) == 0.0

        u_minus, u_plus = 1.3, -0.4
        for speed in (2.5, -1.7, 0.0)
            fluxfun = u -> speed * u
            legacy_central = numerical_flux(CentralFlux(), u_minus, u_plus, fluxfun)
            @test legacy_central ≈ advection_flux(Central(), u_minus, u_plus, speed)
            legacy_upwind = numerical_flux(UpwindFlux(speed), u_minus, u_plus)
            @test legacy_upwind ≈ advection_flux(Upwind(), u_minus, u_plus, speed)
            if speed != 0.0
                legacy_rusanov = numerical_flux(RusanovFlux(abs(speed)),
                                                u_minus, u_plus, fluxfun)
                @test legacy_rusanov ≈ advection_flux(Upwind(), u_minus, u_plus, speed)
            end
        end
    end

    @testset "boundary closure contracts" begin
        inflow_data = (x, v, t) -> x + 2v - t
        cin = BoundaryClosure(:inflow, :dOmegaX, inflow_data)
        @test cin.kind === :inflow
        @test cin.domain === :dOmegaX
        @test cin.data === inflow_data
        @test boundary_closure_value(cin, 99.0, 1.0, 2.0, 3.0) ≈ 1.0 + 4.0 - 3.0

        cout = BoundaryClosure(:outflow, :dOmegaV, nothing)
        @test cout.kind === :outflow
        @test cout.domain === :dOmegaV
        @test boundary_closure_value(cout, 7.5, 0.0, 0.0, 0.0) == 7.5
        cout_data = BoundaryClosure(:outflow, :dOmegaV, (x, v, t) -> 0.0)
        @test boundary_closure_value(cout_data, 7.5, 0.0, 0.0, 0.0) == 7.5

        cper = BoundaryClosure(:periodic, :dOmegaX, nothing)
        @test boundary_closure_value(cper, 4.25, 0.0, 0.0, 0.0) == 4.25

        @test_throws ArgumentError BoundaryClosure(:inflow, :dOmegaX, nothing)
        @test_throws ArgumentError BoundaryClosure(:inflow, :dOmegaX)
        @test_throws ArgumentError BoundaryClosure(:unknown, :dOmegaX, nothing)
        @test_throws ArgumentError BoundaryClosure(:outflow, :bad, nothing)
        reflect_err = try
            BoundaryClosure(:reflect, :dOmegaX, nothing)
            nothing
        catch e
            e
        end
        @test reflect_err isa ArgumentError
        @test occursin("reflect", lowercase(sprint(showerror, reflect_err)))
        @test occursin("open", lowercase(sprint(showerror, reflect_err)))

        cs = BoundaryClosureSet(
            (:dOmegaX, :low) => cin,
            (:dOmegaX, :high) => BoundaryClosure(:outflow, :dOmegaX, nothing))
        @test has_closure(cs, :dOmegaX, :low)
        @test has_closure(cs, :dOmegaX, :high)
        @test !has_closure(cs, :dOmegaV, :low)
        @test closure(cs, :dOmegaX, :low).kind === :inflow
        @test_throws ArgumentError closure(cs, :dOmegaV, :low)
        @test_throws ArgumentError BoundaryClosureSet(
            (:dOmegaX, :low) => cin,
            (:dOmegaX, :low) => cin)
        @test_throws ArgumentError BoundaryClosureSet(
            (:dOmegaV, :low) => BoundaryClosure(:outflow, :dOmegaX, nothing))
        @test_throws ArgumentError BoundaryClosureSet(:dOmegaX => cin)
        @test_throws ArgumentError BoundaryClosureSet((:dOmegaX, :low) => 1)

        cs_dict = BoundaryClosureSet(Dict((:dOmegaX, :low) => cin))
        @test closure(cs_dict, :dOmegaX, :low) === cin
    end

    @testset "mock domain dispatch and two-cell face orientation" begin
        mesh = uniform_product_mesh(0.0, 4.0, 2, 0.0, 3.0, 1)
        space = ProductDGSpace(0, 0, 1, 1, mesh)
        periodic_conn = build_connectivity(mesh,
            ProductBoundaryConditions(xperiodic=true, vperiodic=true))
        open_conn = build_connectivity(mesh, ProductBoundaryConditions())

        function mock_dispatch(term::IntegralTerm, conn::ProductConnectivity,
                               fluxes::FluxSelection, closures::BoundaryClosureSet,
                               mesh)
            term.domain === :K && return :volume
            if term.domain in (:Fx, :Fv)
                policy = select_flux(fluxes, :hyperbolic, term.domain)
                return policy
            elseif term.domain === :dOmegaX
                isempty(conn.xboundary) &&
                    throw(ArgumentError("unexpected :dOmegaX term on x-periodic mesh"))
                validate_closures(closures, ProductBoundaryConditions(
                    xperiodic=isempty(conn.xboundary),
                    vperiodic=isempty(conn.vboundary)))
                return :boundary_x
            elseif term.domain === :dOmegaV
                isempty(conn.vboundary) &&
                    throw(ArgumentError("unexpected :dOmegaV term on v-periodic mesh"))
                validate_closures(closures, ProductBoundaryConditions(
                    xperiodic=isempty(conn.xboundary),
                    vperiodic=isempty(conn.vboundary)))
                return :boundary_v
            end
            throw(ArgumentError("unknown domain tag :$(term.domain)"))
        end

        selected = FluxSelection((:hyperbolic, :Fx) => Central(),
                                 (:hyperbolic, :Fv) => Upwind())
        vol_term = IntegralTerm(:K, (x, v, t) -> 1.0, "volume")
        fx_term = IntegralTerm(:Fx, (x, v, t) -> 1.0, "x-face")
        fv_term = IntegralTerm(:Fv, (x, v, t) -> 1.0, "v-face")
        @test mock_dispatch(vol_term, periodic_conn, selected, BoundaryClosureSet(), mesh) === :volume
        @test mock_dispatch(fx_term, periodic_conn, selected, BoundaryClosureSet(), mesh) isa Central
        @test mock_dispatch(fv_term, periodic_conn, selected, BoundaryClosureSet(), mesh) isa Upwind

        only_fx = FluxSelection((:hyperbolic, :Fx) => Central())
        @test_throws ArgumentError mock_dispatch(fv_term, periodic_conn, only_fx,
                                                 BoundaryClosureSet(), mesh)
        @test_throws ArgumentError mock_dispatch(
            IntegralTerm(:dOmegaX, (x, v, t) -> 0.0, "boundary"),
            periodic_conn, selected, BoundaryClosureSet(), mesh)

        nonperiodic_closures = BoundaryClosureSet(
            (:dOmegaX, :low) => BoundaryClosure(:inflow, :dOmegaX, (x, v, t) -> 1.0),
            (:dOmegaX, :high) => BoundaryClosure(:outflow, :dOmegaX, nothing),
            (:dOmegaV, :low) => BoundaryClosure(:inflow, :dOmegaV, (x, v, t) -> 1.0),
            (:dOmegaV, :high) => BoundaryClosure(:outflow, :dOmegaV, nothing))
        @test mock_dispatch(
            IntegralTerm(:dOmegaX, (x, v, t) -> 0.0, "boundary"),
            open_conn, selected, nonperiodic_closures, mesh) === :boundary_x
        @test_throws ArgumentError mock_dispatch(
            IntegralTerm(:dOmegaV, (x, v, t) -> 0.0, "boundary"),
            open_conn, selected, BoundaryClosureSet(), mesh)

        # Face orientation on two adjacent x cells with the tangential Jacobian.
        face = periodic_conn.xinterior[1]
        @test (face.minus, face.plus) == (1, 2)
        el = phase_element(space, face.minus)
        Tplus, Tminus = x_face_trace_matrices(space.basis, space.quadrature)
        wface = x_face_weights(space.quadrature, el)
        @test wface ≈ jacobian_v(el) .* space.quadrature.weights2
        @test wface[1] ≈ element_length_v(el)
        @test wface[1] != element_volume(el)
        cminus = [2.0]
        cplus = [5.0]
        fminus = Tplus * cminus
        fplus = Tminus * cplus
        speed = 3.0
        flux_hat = advection_flux(Central(), fminus[1], fplus[1], speed)
        @test flux_hat ≈ (speed / 2) * (2.0 + 5.0)
        residual = zeros(2)
        residual[face.minus] -= wface[1] * flux_hat
        residual[face.plus] += wface[1] * flux_hat
        @test residual ≈ [-wface[1] * flux_hat, wface[1] * flux_hat]
        @test sum(residual) ≈ 0.0 atol=1e-14
    end
end
