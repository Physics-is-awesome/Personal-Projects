@testset "Periodic 1D2V free-streaming oracle" begin
    f0 = vlasov_1d2v_free_streaming_initial_data
    exact = exact_vlasov_1d2v_free_streaming
    xbounds = (-pi, pi)

    @test exact(f0, 0.0, xbounds, 0.4, -0.7, 0.2) ≈
          f0(0.4, -0.7, 0.2)
    @test exact(f0, 0.3, xbounds, 0.2, 1.1, -0.4) ≈
          f0(0.2 - 1.1 * 0.3, 1.1, -0.4)
    @test exact(f0, 1.0, xbounds, -pi, 1.0, 0.0) ≈
          exact(f0, 1.0, xbounds, pi, 1.0, 0.0)
    @test_throws ArgumentError exact(f0, 0.1, (1.0, 1.0), 0.0, 0.0, 0.0)

    spatial = vlasov_1d2v_spatial_convergence(
        Nx_values=(2, 4, 8), Nv1=2, Nv2=2, px=2, pv1=2, pv2=2,
        T=0.1, dt=0.005)
    @test length(spatial) == 3
    @test all(spatial[i + 1].error < spatial[i].error for i in 1:2)
    @test spatial[end].observed_order > 2.5
    @test maximum(abs(row.mass_drift) for row in spatial) < 1e-9

    temporal = vlasov_1d2v_temporal_convergence(
        dts=(0.05, 0.025, 0.0125), dt_ref=0.0015625,
        Nx=2, Nv1=2, Nv2=2, px=2, pv1=2, pv2=2, T=0.1)
    @test length(temporal) == 3
    @test all(temporal[i + 1].error < temporal[i].error for i in 1:2)
    @test temporal[end].observed_order > 3.0
    @test_throws ArgumentError vlasov_1d2v_spatial_convergence(
        Nx_values=(4, 2))
    @test_throws ArgumentError vlasov_1d2v_temporal_convergence(
        dts=(0.01, 0.02))

    result = run_vlasov_1d2v_transport_oracle(
        Nx_values=(2, 4), dts=(0.05, 0.025), dt_ref=0.0015625, T=0.05)
    @test !has_violation(result.report)
    @test length(verdicts(result.report)) == 3
end
