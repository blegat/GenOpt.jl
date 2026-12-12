# Copyright (c) 2024: Benoît Legat and contributors
#
# Use of this source code is governed by an MIT-style license that can be found
# in the LICENSE.md file or at https://opensource.org/licenses/MIT.

module TestDifferentiationInterface

using Test
using JuMP
import DifferentiationInterface as DI
import ForwardDiff
import GenOpt
import Ipopt
import NLopt
import PGLib
import ReverseDiff

function _dense(coords, values, n, m; symmetric = false)
    A = zeros(n, m)
    for ((i, j), v) in zip(coords, values)
        A[i, j] += v
        if symmetric && i != j
            A[j, i] += v
        end
    end
    return A
end

function test_derivatives(ad)
    source = Model()
    @variable(source, x[1:3])
    dest = [1, 3, 2]
    group = @constraint(
        source,
        [i in 1:3],
        i * x[i] * x[dest[i]] +
        sin(x[i]) +
        GenOpt.lazy_sum(x[j]^2 for j in 1:3 if dest[j] == i) <= 0,
        container = GenOpt.ConstraintGroup
    )
    @objective(source, Max, GenOpt.lazy_sum(i * x[i]^2 for i in 1:3))
    mode = GenOpt.DifferentiationBackend(ad)
    m = MOI.Nonlinear.model(mode)
    vars = MOI.add_variables(m, 3)
    MOI.set(m, MOI.ObjectiveSense(), MOI.MAX_SENSE)
    src = backend(source)
    obj = MOI.ObjectiveFunction{MOI.get(src, MOI.ObjectiveFunctionType())}()
    MOI.set(m, obj, MOI.get(src, obj))
    gi = index(group.constraint)
    f = MOI.get(src, MOI.ConstraintFunction(), gi)
    c = MOI.add_constraint(m, f, MOI.Nonpositives(3))
    @test MOI.Utilities.rows(m, c) == 1:3
    @test MOI.get(m, MOI.NumberOfConstraints{typeof(f),MOI.Nonpositives}()) == 1
    @test MOI.get(m, MOI.ConstraintFunction(), c) === f
    @test MOI.get(m, MOI.ConstraintSet(), c) == MOI.Nonpositives(3)
    @test (typeof(f), MOI.Nonpositives) in
          MOI.get(m, MOI.ListOfConstraintTypesPresent())
    @test MOI.get(
        m,
        MOI.ListOfConstraintIndices{typeof(f),MOI.Nonpositives}(),
    ) == [c]
    @test_throws DimensionMismatch MOI.add_constraint(m, f, MOI.Zeros(1))
    e = MOI.Nonlinear.Evaluator(m, mode, reverse(vars))
    MOI.initialize(e, [:Grad, :Jac, :Hess])
    JC = MOI.jacobian_structure(e)
    HC = MOI.hessian_lagrangian_structure(e)
    H0 = fill(NaN, length(HC))
    MOI.eval_hessian_lagrangian(e, H0, zeros(3), 0.0, zeros(3))
    @test all(iszero, H0)
    @test all(k -> isnothing(k.hessian_prep), e.inner.inner.constraints)
    expanded = MOI.Nonlinear.Model()
    GenOpt.add_constraints(expanded, f, MOI.LessThan(0.0))
    ref = MOI.Nonlinear.Evaluator(
        expanded,
        MOI.Nonlinear.SparseReverseMode(),
        reverse(vars),
    )
    MOI.initialize(ref, [:Jac, :Hess])
    ref_J = MOI.jacobian_structure(ref)
    ref_H = MOI.hessian_lagrangian_structure(ref)
    function objective(z)
        v = reverse(z)
        return -sum(i * v[i]^2 for i in eachindex(v))
    end
    function residual(z)
        v = reverse(z)
        return [
            i * v[i] * v[dest[i]] +
            sin(v[i]) +
            sum(v[j]^2 for j in 1:3 if dest[j] == i) for i in 1:3
        ]
    end
    for z in ([0.0, 0.0, 0.0], [-0.4, 1.3, 2.1])
        @test MOI.eval_objective(e, z) ≈ objective(z)
        g = fill(NaN, 3)
        MOI.eval_objective_gradient(e, g, z)
        @test g ≈ ForwardDiff.gradient(objective, z)
        MOI.eval_constraint(e, g, z)
        @test g ≈ residual(z)
        @test MOI.Utilities.eval_variables(v -> z[4-v.value], m, f) ≈ g
        J = fill(NaN, length(JC))
        MOI.eval_constraint_jacobian(e, J, z)
        @test _dense(JC, J, 3, 3) ≈ ForwardDiff.jacobian(residual, z)
        ref_values = zeros(length(ref_J))
        MOI.eval_constraint_jacobian(ref, ref_values, z)
        @test _dense(JC, J, 3, 3) ≈ _dense(ref_J, ref_values, 3, 3)
        μ = [1.2, 0.3, -2.0]
        H, reference = zeros(length(HC)), zeros(length(ref_H))
        MOI.eval_hessian_lagrangian(e, H, z, 0.0, μ)
        MOI.eval_hessian_lagrangian(ref, reference, z, 0.0, μ)
        @test _dense(HC, H, 3, 3; symmetric = true) ≈
              _dense(ref_H, reference, 3, 3; symmetric = true)
        for (σ, μ) in ((0.0, zeros(3)), (0.7, [1.0, -2.0, 0.5]))
            H = fill(NaN, length(HC))
            MOI.eval_hessian_lagrangian(e, H, z, σ, μ)
            L(v) = σ * objective(v) + sum(μ .* residual(v))
            @test _dense(HC, H, 3, 3; symmetric = true) ≈
                  ForwardDiff.hessian(L, z)
        end
    end
    MOI.set(m, MOI.ObjectiveSense(), MOI.MIN_SENSE)
    z = [0.1, 0.3, 0.6]
    @test MOI.eval_objective(e, z) ≈ -objective(z)
    g = zeros(3)
    MOI.eval_objective_gradient(e, g, z)
    @test g ≈ -ForwardDiff.gradient(objective, z)
    MOI.initialize(e, [:Jac])
    @test all(k -> isempty(k.curvature), e.inner.inner.constraints)
    MOI.empty!(m)
    @test MOI.is_empty(m)
    return
end

@testset "Grouped derivatives" begin
    test_derivatives(DI.AutoForwardDiff())
    test_derivatives(DI.AutoReverseDiff())
end

@testset "Empty families, empty filtered sums and nonlinear compositions" begin
    source = Model()
    @variable(source, x[1:2])
    ids = [1, 1]
    group = @constraint(
        source,
        [i in 1:2],
        cos(GenOpt.lazy_sum(x[j] for j in 1:2 if ids[j] == i)) + x[i] >= 0,
        container = GenOpt.ConstraintGroup
    )
    mode = GenOpt.DifferentiationBackend(DI.AutoForwardDiff())
    m = MOI.Nonlinear.model(mode)
    vars = MOI.add_variables(m, 2)
    src = backend(source)
    f = MOI.get(src, MOI.ConstraintFunction(), index(group.constraint))
    empty = typeof(f)(f.func, [GenOpt.Iterator(Tuple{Int}[])])
    c = MOI.add_constraint(m, empty, MOI.Zeros(0))
    next = MOI.add_constraint(m, f, MOI.Nonnegatives(2))
    @test MOI.is_valid(m, c)
    @test MOI.Utilities.rows(m, c) == 1:0
    @test MOI.Utilities.rows(m, next) == 1:2
    bounds = MOI.Utilities.constraint_bounds(m)
    @test bounds.lower == zeros(2)
    @test bounds.upper == fill(Inf, 2)
    e = MOI.Nonlinear.Evaluator(m, mode, vars)
    MOI.initialize(e, [:Jac, :Hess])
    z = [0.2, 0.3]
    g = zeros(2)
    MOI.eval_constraint(e, g, z)
    @test g ≈ [cos(sum(z)) + z[1], 1 + z[2]]
    HC = MOI.hessian_lagrangian_structure(e)
    H = zeros(length(HC))
    MOI.eval_hessian_lagrangian(e, H, z, 0.0, [2.0, 3.0])
    @test _dense(HC, H, 2, 2; symmetric = true) ≈ fill(-2cos(sum(z)), 2, 2)
end

@testset "Scaled filtered objective" begin
    src = Model()
    @variable(src, x[1:3])
    labels = [1, 0, 1]
    @objective(
        src,
        Min,
        -2 * GenOpt.lazy_sum(x[i]^2 for i in 1:3 if labels[i] == 1)
    )
    mode = GenOpt.DifferentiationBackend(DI.AutoForwardDiff())
    m = MOI.Nonlinear.model(mode)
    vars = MOI.add_variables(m, 3)
    MOI.set(m, MOI.ObjectiveSense(), MOI.MIN_SENSE)
    attr = MOI.ObjectiveFunction{
        MOI.get(backend(src), MOI.ObjectiveFunctionType()),
    }()
    MOI.set(m, attr, MOI.get(backend(src), attr))
    @test :sin in MOI.get(m, MOI.ListOfSupportedNonlinearOperators())
    e = MOI.Nonlinear.Evaluator(m, mode, vars)
    MOI.initialize(e, [:Grad, :Hess])
    z = [2.0, 3.0, 4.0]
    @test MOI.eval_objective(e, z) == -40
    g = zeros(3)
    MOI.eval_objective_gradient(e, g, z)
    @test g == [-8, 0, -16]
end

@testset "Heterogeneous numeric coefficients and changing branches" begin
    mode = GenOpt.DifferentiationBackend(DI.AutoForwardDiff())
    m = MOI.Nonlinear.model(mode)
    x = MOI.add_variable(m)
    it = GenOpt.Iterator(Tuple{Real}[(1,), (2.5,)])
    nl(op, args...) = MOI.ScalarNonlinearFunction(op, Any[args...])
    p = nl(:getindex, GenOpt.IteratorIndex(1), 1)
    f = GenOpt.FunctionGenerator{MOI.ScalarNonlinearFunction}(
        nl(:ifelse, nl(:>, x, 0), nl(:*, p, x), nl(:^, x, 2)),
        [it],
    )
    set = MOI.HyperRectangle([-1.0, -2.0], [1.0, 3.0])
    MOI.add_constraint(m, f, set)
    bounds = MOI.Utilities.constraint_bounds(m)
    @test (bounds.lower, bounds.upper) == (set.lower, set.upper)
    e = MOI.Nonlinear.Evaluator(m, mode, [x])
    MOI.initialize(e, [:Jac, :Hess])
    J, H = zeros(2), zeros(1)
    for (v, jac, hess) in ((1.0, [1.0, 2.5], 0.0), (-1.0, [-2.0, -2.0], 4.0))
        MOI.eval_constraint_jacobian(e, J, [v])
        MOI.eval_hessian_lagrangian(e, H, [v], 0.0, [1.0, 1.0])
        @test J ≈ jac
        @test only(H) ≈ hess
    end
end

@testset "Scalar nonlinear rows alongside the QP block" begin
    mode = GenOpt.DifferentiationBackend(
        DI.AutoForwardDiff();
        hessian_backend = nothing,
    )
    m = MOI.Nonlinear.model(mode)
    x, y = MOI.add_variables(m, 2)
    MOI.set(m, MOI.ObjectiveSense(), MOI.MIN_SENSE)
    MOI.add_constraint(m, 1.0 * x, MOI.LessThan(4.0))
    f = MOI.ScalarNonlinearFunction(
        :+,
        Any[2.0*x, MOI.ScalarNonlinearFunction(:sin, Any[y])],
    )
    c = MOI.add_constraint(m, f, MOI.Interval(-3.0, 3.0))
    @test MOI.Utilities.rows(m, c) == 2
    b = MOI.Utilities.constraint_bounds(m)
    @test b.lower == [-Inf, -3.0]
    @test b.upper == [4.0, 3.0]
    e = MOI.Nonlinear.Evaluator(m, mode, [x, y])
    @test MOI.features_available(e) == [:Grad, :Jac]
    @test_throws ArgumentError MOI.initialize(e, [:Hess])
    MOI.initialize(e, [:Jac])
    g = zeros(2)
    MOI.eval_constraint(e, g, [0.5, 0.2])
    @test g ≈ [0.5, 1.0 + sin(0.2)]
    inner = e.inner.inner
    @test MOI.constraint_gradient_structure(inner, 1) == [1, 2]
    MOI.eval_constraint_gradient(inner, g, [0.5, 0.2], 1)
    @test g ≈ [2.0, cos(0.2)]
    bad = MOI.ScalarNonlinearFunction(:unknown_op, Any[x])
    MOI.add_constraint(m, bad, MOI.EqualTo(0.0))
    bad_evaluator = MOI.Nonlinear.Evaluator(m, mode, [x, y])
    @test_throws MOI.UnsupportedNonlinearOperator MOI.initialize(
        bad_evaluator,
        [:Jac],
    )
end

@testset "JuMP solver callbacks" begin
    for opt in (Ipopt.Optimizer, NLopt.Optimizer)
        m = Model(opt)
        ad = DI.AutoForwardDiff()
        h = opt == Ipopt.Optimizer ? ad : nothing
        set_attribute(
            m,
            MOI.AutomaticDifferentiationBackend(),
            GenOpt.DifferentiationBackend(ad; hessian_backend = h),
        )
        if opt == NLopt.Optimizer
            set_attribute(m, "algorithm", :LD_SLSQP)
        else
            set_silent(m)
        end
        @variable(m, x[1:2] >= 0, start = 0.5)
        group = @constraint(
            m,
            [i in 1:2],
            x[i]^2 <= 9,
            container = GenOpt.ConstraintGroup
        )
        if opt == Ipopt.Optimizer
            @objective(m, Min, GenOpt.lazy_sum((x[i]-i)^2 for i in 1:2))
        else
            @objective(m, Min, sum((x[i]-i)^2 for i in 1:2))
        end
        optimize!(m)
        ci = index(group.constraint)
        F, S = typeof(ci).parameters
        @test MOI.get(unsafe_backend(m), MOI.NumberOfConstraints{F,S}()) == 1
        @test is_solved_and_feasible(m)
        @test value.(x) ≈ [1, 2] atol = 1e-5
    end
end

include(joinpath(@__DIR__, "..", "examples", "opf", "benchmark_di.jl"))

@testset "Grouped and expanded ACOPF" begin
    costs = map(("grouped", "expanded")) do name
        ad = OPFDerivativeBenchmark.backend_for(name)
        return OPFDerivativeBenchmark.benchmark(PGLib.pglib("case3_lmbd"), ad).objective
    end
    @test costs[1] ≈ costs[2] rtol = 1e-7
end

end
