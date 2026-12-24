@testset "Verdict and structure reports" begin
    @testset "Verdict construction and validation" begin
        v = Verdict("two plus two is four", :identity;
                    assumptions=["arithmetic"], detail="exact")
        @test v.claim == "two plus two is four"
        @test v.status === :identity
        @test v.assumptions == ["arithmetic"]
        @test v.tolerance === nothing
        @test v.measured === nothing
        @test v.detail == "exact"
        @test VERDICT_STATUSES ==
              (:identity, :conditional, :numerical, :literature, :violated, :open)

        text = sprint(show, v)
        @test occursin("two plus two is four", text)
        @test occursin(":identity", text)
        @test occursin("arithmetic", text)

        v2 = Verdict("numerical claim", :numerical;
                     assumptions=("Float64", "Legendre basis"),
                     tolerance=1e-6, measured=0.5, detail="measured residual")
        @test v2.assumptions == ["Float64", "Legendre basis"]
        @test v2.tolerance == 1e-6
        @test v2.measured == 0.5

        @test_throws ArgumentError Verdict("claim", :unknown)
        @test_throws ArgumentError Verdict("", :identity)
        @test_throws ArgumentError Verdict("claim", :numerical; tolerance=-1.0)
        @test_throws ArgumentError Verdict("claim", :numerical; tolerance=NaN)
    end

    @testset "numerical_verdict" begin
        pass = numerical_verdict("residual is small", 1e-13, 1e-12;
                                 assumptions=["Float64"])
        @test pass.status === :numerical
        @test pass.measured == 1e-13
        @test pass.tolerance == 1e-12
        @test pass.assumptions == ["Float64"]
        @test occursin("measured <= tolerance", pass.detail)

        fail = numerical_verdict("residual is small", 1e-9, 1e-12)
        @test fail.status === :violated
        @test occursin("measured > tolerance", fail.detail)

        @test numerical_verdict("nonfinite", NaN, 1.0).status === :violated
        @test numerical_verdict("nonfinite", Inf, 1.0).status === :violated
        @test numerical_verdict("boundary", 0.0, 0.0).status === :numerical
        @test_throws ArgumentError numerical_verdict("bad tolerance", 1.0, -1.0)
    end

    @testset "symmetry, positive semidefiniteness, and nullspace reports" begin
        S = [2.0 1.0; 1.0 3.0]
        sym = report_symmetry(S)
        @test sym.status === :numerical
        @test sym.measured <= 1e-15
        @test sym.tolerance == 1e-12

        A = [1.0 2.0; 0.0 1.0]
        asym = report_symmetry(A; atol=1e-12)
        @test asym.status === :violated
        @test asym.measured ≈ 2.0
        @test report_symmetry(S; claim="custom symmetry claim").claim ==
              "custom symmetry claim"
        @test_throws ArgumentError report_symmetry(ones(2, 3))

        @test report_psd([1.0 0.0; 0.0 2.0]).status === :numerical
        indefinite = report_psd([1.0 2.0; 2.0 1.0])
        @test indefinite.status === :violated
        @test indefinite.measured ≈ 1.0
        # A non-symmetric matrix is not positive semidefinite under this check.
        @test report_psd(A).status === :violated
        @test_throws ArgumentError report_psd(ones(2, 3))

        A2 = [1.0 1.0; 2.0 2.0]
        @test report_nullspace(A2, [1.0, -1.0]).status === :numerical
        @test report_nullspace(A2, [1.0, 1.0]; atol=1e-12).status === :violated
        V = reshape([1.0, -1.0], 2, 1)
        @test report_nullspace(A2, V).status === :numerical
        @test_throws DimensionMismatch report_nullspace(A2, ones(3, 1))
    end

    @testset "StructureReport" begin
        report = StructureReport("unit test report")
        @test report.title == "unit test report"
        @test isempty(verdicts(report))
        @test !has_violation(report)

        add_verdict!(report, numerical_verdict("check 1", 0.0, 1e-12))
        @test length(verdicts(report)) == 1
        @test !has_violation(report)
        add_verdict!(report, numerical_verdict("check 2", 1.0, 1e-12))
        @test length(verdicts(report)) == 2
        @test has_violation(report)

        text = sprint(show, report)
        @test occursin("unit test report", text)
        @test occursin("check 1", text)
        @test occursin("check 2", text)

        default_report = StructureReport()
        @test default_report.title == "structure report"
        @test !has_violation(default_report)
    end
end
