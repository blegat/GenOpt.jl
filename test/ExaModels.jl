# Copyright (c) 2024: Benoît Legat and contributors
#
# Use of this source code is governed by an MIT-style license that can be found
# in the LICENSE.md file or at https://opensource.org/licenses/MIT.

# Scope: the `GenOptExaModelsExt` extension, end to end with
# `ExaModels.Optimizer`.

module TestExaModels

using Test
using JuMP
import ExaModels
import GenOpt
import MadNLP

function runtests()
    for name in names(@__MODULE__; all = true)
        if startswith("$(name)", "test_")
            @testset "$(name)" begin
                getfield(@__MODULE__, name)()
            end
        end
    end
    return
end

# Simplified quadrotor of the ExaModels tutorial. If `parameters` is true, MOI
# parameters are created before the variables so the MOI variable indices of
# the JuMP model differ from the ones of `ExaModels.Optimizer`.
function _quadrotor(; parameters::Bool = false)
    N, n, p, dt, g = 3, 9, 4, 0.1, 9.81
    xf = [1.0, 0, 0, 1, 0, 0, 0, 0, 0]
    Q = zeros(n)
    Q[1] = Q[4] = 1.0
    Qf = ones(n)
    R = ones(p)
    itr1 = [(i, j, xf[j]) for i in 1:N for j in 1:n if Q[j] != 0]
    itr2 = [(j, xf[j]) for j in 1:n]
    model = Model()
    if parameters
        @variable(model, par1 in MOI.Parameter(2.0))
        @variable(model, par2 in MOI.Parameter(3.0))
    end
    @variable(model, x[1:(N+1), 1:n])
    @variable(model, u[1:N, 1:p])
    c = GenOpt.ConstraintGroup
    @constraint(model, [i in 1:n], x[1, i] == 0, container = c)
    @constraint(
        model,
        [i in 1:N],
        x[i+1, 1] == x[i, 1] + x[i, 2] * dt,
        container = c
    )
    @constraint(
        model,
        [i in 1:N],
        x[i+1, 2] == x[i, 2] + u[i, 1] * dt,
        container = c
    )
    @constraint(
        model,
        [i in 1:N],
        x[i+1, 3] == x[i, 3] + x[i, 4] * dt,
        container = c
    )
    @constraint(
        model,
        [i in 1:N],
        x[i+1, 4] == x[i, 4] + u[i, 2] * dt,
        container = c
    )
    @constraint(
        model,
        [i in 1:N],
        x[i+1, 5] == x[i, 5] + x[i, 6] * dt,
        container = c
    )
    @constraint(
        model,
        [i in 1:N],
        x[i+1, 6] == x[i, 6] + (u[i, 3] - g) * dt,
        container = c,
    )
    @constraint(
        model,
        [i in 1:N],
        x[i+1, 7] == x[i, 7] + u[i, 1] * dt,
        container = c
    )
    @constraint(
        model,
        [i in 1:N],
        x[i+1, 8] == x[i, 8] + u[i, 2] * dt,
        container = c
    )
    @constraint(
        model,
        [i in 1:N],
        x[i+1, 9] == x[i, 9] + u[i, 4] * dt,
        container = c
    )
    @objective(
        model,
        Min,
        GenOpt.lazy_sum(0.5 * R[j] * (u[i, j]^2) for i in 1:N, j in 1:p) +
        GenOpt.lazy_sum(
            0.5 * Q[it[2]] * (x[it[1], it[2]] - it[3])^2 for it in itr1
        ) +
        GenOpt.lazy_sum(
            0.5 * Qf[it[1]] * (x[N+1, it[1]] - it[2])^2 for it in itr2
        ),
    )
    return model
end

function _optimize!(model)
    set_optimizer(model, () -> ExaModels.Optimizer(MadNLP.madnlp))
    set_attribute(model, "print_level", MadNLP.ERROR)
    optimize!(model)
    return
end

function test_quadrotor()
    model = _quadrotor()
    _optimize!(model)
    @test objective_value(model) ≈ 8.1797 atol = 1e-3
    return
end

function test_quadrotor_structure()
    # The 10 `@constraint` with `container = GenOpt.ConstraintGroup` are 1
    # initial condition over `n = 9` and 9 dynamics over `N = 3`. They should
    # not be scalarized: each one should be a block augmenting the 36 rows.
    m = ExaModels.ExaModel(_quadrotor())
    @test m.meta.ncon == 36
    @test sort([length(c.itr) for c in m.cons]) == [fill(3, 9); 9; 36]
    return
end

function test_quadrotor_parameters()
    model = _quadrotor(; parameters = true)
    _optimize!(model)
    @test objective_value(model) ≈ 8.1797 atol = 1e-3
    return
end

function test_single_sum_objective()
    N = 4
    model = Model()
    @variable(model, x[1:N])
    c = GenOpt.ConstraintGroup
    @constraint(model, [i in 1:N], x[i] >= 2, container = c)
    @constraint(model, [i in 1:N], x[i] <= 3, container = c)
    @objective(model, Min, GenOpt.lazy_sum((x[i] - i)^2 for i in 1:N))
    _optimize!(model)
    @test objective_value(model) ≈ 2 atol = 1e-6
    @test value.(x) ≈ [2, 2, 3, 3] atol = 1e-3
    return
end

function test_typed_sum_structure()
    for mixed in (false, true)
        model = Model()
        @variable(model, x[1:4])
        linear = GenOpt.lazy_sum(i * x[i] for i in 1:4)
        quadratic = GenOpt.lazy_sum(x[i]^2 for i in 1:4)
        expression = mixed ? linear + quadratic : quadratic
        @objective(model, Min, expression)
        func = MOI.get(
            backend(model),
            MOI.ObjectiveFunction{JuMP.moi_function_type(typeof(expression))}(),
        )
        @test func isa GenOpt.PolynomialFunction
        optimizer = ExaModels.Optimizer(nothing)
        set_optimizer(model, () -> optimizer)
        MOI.Utilities.attach_optimizer(backend(model))
        @test length(optimizer.objs) == (mixed ? 2 : 1)
        @test all(bin -> length(bin.data) == 4, optimizer.objs)
    end
    return
end

function test_polynomial_leaf_unwrapping()
    extension = Base.get_extension(GenOpt, :GenOptExaModelsExt)
    F = MOI.ScalarAffineFunction{Float64}
    lookup = MOI.ScalarNonlinearFunction(
        :getindex,
        Any[GenOpt.ContiguousArrayOfVariables(0, (1,)), 1],
    )
    template = MOI.ScalarNonlinearFunction(:+, Any[lookup, 2.0])
    wrapped = GenOpt.PolynomialFunction{F}(template)
    @test typeof(extension.exagen(wrapped, nothing)) ==
          typeof(extension.exagen(template, nothing))
    func = MOI.ScalarNonlinearFunction(:+, Any[MOI.VariableIndex(1), 2.0])
    wrapped = GenOpt.PolynomialFunction{F}(func)
    head, data = extension.ExaModelsMOI._exafy(wrapped, (), nothing)
    expected_head, expected_data =
        extension.ExaModelsMOI._exafy(func, (), nothing)
    @test typeof(head) == typeof(expected_head)
    @test data == expected_data
    @test wrapped.func === func
    return
end

function test_filtered_constraint_sum()
    model = Model()
    @variable(model, x[1:4])
    @variable(model, y[1:3])
    group = [2, 1, 2, 2]
    @constraint(
        model,
        [i in 1:3],
        y[i] - GenOpt.lazy_sum(2x[j] for j in 1:4 if group[j] == i) == i,
        container = GenOpt.ConstraintGroup,
    )
    m = ExaModels.ExaModel(model)
    @test m.meta.ncon == 3
    @test sort([length(c.itr) for c in m.cons]) == [3, 3, 4]
    g = zeros(3)
    ExaModels.cons!(m, [1.0, 3.0, 5.0, 7.0, 10.0, 20.0, 30.0], g)
    @test g == [3.0, -8.0, 27.0]
    return
end

function test_generator_hyperrectangle_bounds()
    model = Model()
    @variable(model, x[1:2])
    lower, upper = [-1.0, -2.0], [3.0, 4.0]
    @constraint(
        model,
        [i in 1:2],
        lower[i] <= 2.0 * x[i] <= upper[i],
        container = GenOpt.ConstraintGroup,
    )
    optimizer = ExaModels.Optimizer(nothing)
    set_optimizer(model, () -> optimizer)
    MOI.Utilities.attach_optimizer(backend(model))
    @test optimizer.lcon == lower
    @test optimizer.ucon == upper
    @test length(optimizer.cons) == 1
    return
end

function _grouped_balance(domain, filter; rows = 1:3, transform = identity)
    model = Model()
    @variable(model, x[1:4])
    @variable(model, y[1:3])
    c = @constraint(
        model,
        [i in rows],
        y[i] -
        transform(GenOpt.lazy_sum(x[j] for j in domain if filter(j, i))) ==
        0,
        container = GenOpt.ConstraintGroup,
    )
    return model, index(c.constraint)
end

function test_filtered_constraint_sum_reversed_symbol_keys()
    groups, rows = [:b, :a, :b, :b], [:a, :b, :c]
    function reversed_filter(j, i)
        filter = groups[j] == rows[i]
        reverse!(filter.args)
        return filter
    end
    model, _ = _grouped_balance(1:4, reversed_filter)
    g = zeros(3)
    ExaModels.cons!(
        ExaModels.ExaModel(model),
        [1.0, 3.0, 5.0, 7.0, 10.0, 20.0, 30.0],
        g,
    )
    @test g == [7.0, 7.0, 30.0]
    return
end

function test_filtered_constraint_sum_numeric_keys()
    keys = [-0.0, 0.0, 1.0, NaN]
    rows = [0.0, 1.0, NaN]
    model, _ = _grouped_balance(1:4, (j, i) -> keys[j] == rows[i])
    g = zeros(3)
    ExaModels.cons!(
        ExaModels.ExaModel(model),
        [1.0, 3.0, 5.0, 7.0, 10.0, 20.0, 30.0],
        g,
    )
    @test g == [6.0, 15.0, 30.0]
    return
end

function test_filtered_constraint_sum_empty_domain()
    group = [2, 1, 2, 2]
    model, _ = _grouped_balance(Int[], (j, i) -> group[j] == i)
    g = zeros(3)
    ExaModels.cons!(
        ExaModels.ExaModel(model),
        [1.0, 3.0, 5.0, 7.0, 10.0, 20.0, 30.0],
        g,
    )
    @test g == [10.0, 20.0, 30.0]
    model, _ = _grouped_balance(1:4, (j, i) -> group[j] == i; rows = Int[])
    @test ExaModels.ExaModel(model).meta.ncon == 0
    return
end

function test_filtered_constraint_sum_rejected_inputs()
    group = [2, 1, 2, 2]
    err = ArgumentError(
        "ExaModels requires an equality between inner and outer iterator " *
        "values in an additive filtered sum",
    )
    model, _ = _grouped_balance(1:4, (j, _) -> group[j] == 2)
    @test_throws err ExaModels.ExaModel(model)

    k = GenOpt.iterator(1:3)
    model, ci = _grouped_balance(1:4, (j, _) -> group[j] == k)
    backend_model = backend(model)
    f = MOI.get(backend_model, MOI.ConstraintFunction(), ci)
    s = MOI.get(backend_model, MOI.ConstraintSet(), ci)
    optimizer = ExaModels.Optimizer(nothing)
    @test_throws err MOI.add_constraint(optimizer, f, s)
    @test isempty(optimizer.cons)
    @test isempty(optimizer.lcon)
    @test isempty(optimizer.ucon)

    model, ci = _grouped_balance(1:4, (j, i) -> group[j] == i)
    f = MOI.get(backend(model), MOI.ConstraintFunction(), ci)
    @test_throws(
        DimensionMismatch("generator and constraint set dimensions differ"),
        MOI.add_constraint(optimizer, f, MOI.Zeros(2)),
    )

    model, _ =
        _grouped_balance(1:4, (j, i) -> group[j] == i; transform = x -> x^2)
    @test_throws(
        ArgumentError(
            "ExaModels supports sums in constraints only as additive terms",
        ),
        ExaModels.ExaModel(model),
    )
    return
end

function test_unfiltered_constraint_sum()
    model = Model()
    @variable(model, x[1:4])
    @variable(model, y[1:3])
    @constraint(
        model,
        [i in 1:3],
        y[i] - GenOpt.lazy_sum(x[j] for j in 1:4) == 0,
        container = GenOpt.ConstraintGroup,
    )
    m = ExaModels.ExaModel(model)
    @test m.meta.ncon == 3
    # Each of the 3 rows gets the 4 terms of the sum.
    @test sort([length(c.itr) for c in m.cons]) == [3, 3, 12]
    g = zeros(3)
    ExaModels.cons!(m, [1.0, 3.0, 5.0, 7.0, 10.0, 20.0, 30.0], g)
    @test g == [-6.0, 4.0, 14.0]
    return
end

function test_non_additive_constraint_sum()
    model = Model()
    @variable(model, x[1:4])
    @variable(model, y[1:3])
    @constraint(
        model,
        [i in 1:3],
        y[i] * GenOpt.lazy_sum(x[j] for j in 1:4) == 0,
        container = GenOpt.ConstraintGroup,
    )
    @test_throws(
        ArgumentError(
            "ExaModels supports sums in constraints only as additive terms",
        ),
        ExaModels.ExaModel(model),
    )
    return
end

function test_hyperrectangle_bridge_selection()
    F = GenOpt.FunctionGenerator{MOI.ScalarAffineFunction{Float64}}
    S = MOI.HyperRectangle{Float64}
    inner = ExaModels.Optimizer(nothing)
    optimizer = MOI.Bridges.full_bridge_optimizer(inner, Float64)
    MOI.Bridges.add_bridge(optimizer, GenOpt.FunctionGeneratorBridge{Float64})
    if MOI.supports_constraint(inner, F, S)
        @test MOI.Bridges.bridging_cost(optimizer, F, S) == 0.0
    else
        # The split path can end at a native generator-in-Nonnegatives, so
        # the GenOpt bridge must have priority even on this backend.
        @test MOI.Bridges.bridge_type(optimizer, F, S) <:
              GenOpt.FunctionGeneratorBridge
    end
    return
end

function test_scaled_filtered_constraint_sum()
    group = [2, 1, 2, 2]
    s(x, i) = GenOpt.lazy_sum(x[j] for j in 1:4 if group[j] == i)
    for (build, expected) in [
        # `-s` is stored as `-1.0 * s`.
        ((x, y, i) -> y[i] + (-s(x, i))) => [7.0, 7.0, 30.0],
        ((x, y, i) -> y[i] - 2 * s(x, i)) => [4.0, -6.0, 30.0],
        # The factor also scales the other terms of the product.
        ((x, y, i) -> 2 * (y[i] - s(x, i))) => [14.0, 14.0, 60.0],
    ]
        model = Model()
        @variable(model, x[1:4])
        @variable(model, y[1:3])
        @constraint(
            model,
            [i in 1:3],
            build(x, y, i) == 0,
            container = GenOpt.ConstraintGroup,
        )
        m = ExaModels.ExaModel(model)
        g = zeros(3)
        ExaModels.cons!(m, [1.0, 3.0, 5.0, 7.0, 10.0, 20.0, 30.0], g)
        @test g == expected
    end
    return
end

function test_filtered_constraint_sum_swapped()
    model = Model()
    @variable(model, x[1:4])
    @variable(model, y[1:3])
    group = [2, 1, 2, 2]
    @constraint(
        model,
        [i in 1:3],
        y[i] - GenOpt.lazy_sum(2x[j] for j in 1:4 if i == group[j]) == i,
        container = GenOpt.ConstraintGroup,
    )
    m = ExaModels.ExaModel(model)
    g = zeros(3)
    ExaModels.cons!(m, [1.0, 3.0, 5.0, 7.0, 10.0, 20.0, 30.0], g)
    @test g == [3.0, -8.0, 27.0]
    return
end

function test_deferred_getindex()
    # `d[i + j]` involves two iterators so it is kept as a `getindex` of the
    # data which is not supported by the extension
    d = [1.0, 2.0, 3.0]
    model = Model()
    @variable(model, x[1:2])
    @objective(
        model,
        Min,
        GenOpt.lazy_sum(d[i+j] * x[i]^2 for i in 1:2, j in 1:1),
    )
    @test_throws ErrorException _optimize!(model)
    return
end

end  # module

TestExaModels.runtests()
