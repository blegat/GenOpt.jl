# Copyright (c) 2024: Benoît Legat and contributors
#
# Use of this source code is governed by an MIT-style license that can be found
# in the LICENSE.md file or at https://opensource.org/licenses/MIT.

# Scope: the MOI bridge, end to end with a solver (HiGHS). Add new tests that need an
# actual `optimize!` of a bridged model here rather than in a new file.

module TestBridge

using Test
import MathOptInterface as MOI
import GenOpt
import HiGHS
import JuMP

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

function _create_optimizer()
    inner = HiGHS.Optimizer()
    MOI.set(inner, MOI.RawOptimizerAttribute("output_flag"), false)
    optimizer = MOI.Bridges.full_bridge_optimizer(inner, Float64)
    MOI.Bridges.add_bridge(optimizer, GenOpt.FunctionGeneratorBridge{Float64})
    return optimizer
end

function _affine_sum(vars)
    return MOI.ScalarAffineFunction(
        [MOI.ScalarAffineTerm(1.0, xi) for xi in vars],
        0.0,
    )
end

function _minimize!(optimizer, obj)
    MOI.set(optimizer, MOI.ObjectiveSense(), MOI.MIN_SENSE)
    return MOI.set(optimizer, MOI.ObjectiveFunction{typeof(obj)}(), obj)
end

function test_add_constraints_without_bridges()
    model = MOI.Utilities.Model{Float64}()
    variables = MOI.add_variables(model, 2)
    MOI.add_constraint(model, variables[1], MOI.GreaterThan(0.0))
    template = MOI.ScalarNonlinearFunction(
        :getindex,
        Any[
            GenOpt.ContiguousArrayOfVariables(0, (2,)),
            GenOpt.IteratorIndex(1),
        ],
    )
    iterators = GenOpt.Iterator[GenOpt.Iterator([1, 2])]
    affine = GenOpt.FunctionGenerator{MOI.ScalarAffineFunction{Float64}}(
        template,
        iterators,
    )
    indices =
        @inferred GenOpt.add_constraints(model, affine, MOI.GreaterThan(1.0))
    @test length(indices) == 2
    for (index, variable) in zip(indices, variables)
        @test index isa MOI.ConstraintIndex{
            MOI.ScalarAffineFunction{Float64},
            MOI.GreaterThan{Float64},
        }
        @test MOI.get(model, MOI.ConstraintFunction(), index) ≈ 1.0 * variable
    end
    @test MOI.get(
        model,
        MOI.NumberOfConstraints{MOI.VariableIndex,MOI.GreaterThan{Float64}}(),
    ) == 1
    quadratic = GenOpt.FunctionGenerator{MOI.ScalarQuadraticFunction{Float64}}(
        MOI.ScalarNonlinearFunction(:*, Any[template, template]),
        iterators,
    )
    indices =
        @inferred GenOpt.add_constraints(model, quadratic, MOI.LessThan(9.0))
    @test length(indices) == 2
    for (index, variable) in zip(indices, variables)
        @test index isa MOI.ConstraintIndex{
            MOI.ScalarQuadraticFunction{Float64},
            MOI.LessThan{Float64},
        }
        @test MOI.get(model, MOI.ConstraintFunction(), index) ≈
              1.0 * variable * variable
    end
    return
end

function test_add_constraints_column_backed()
    model = JuMP.Model()
    JuMP.@variable(model, x[1:2])
    i = GenOpt.iterator(1:2)
    expr = 2.0 * x[[2, 1][i]]
    F = MOI.ScalarAffineFunction{Float64}
    # Build the MOI function directly from the template's column-backed
    # iterators so the scalar bridge fallback must read from them.
    f = GenOpt.FunctionGenerator{F}(
        JuMP.moi_function(expr.expr),
        expr.iterators,
    )
    inner = JuMP.backend(model)
    indices = GenOpt.add_constraints(inner, f, MOI.GreaterThan(1.0))
    @test length(indices) == 2
    for (ci, xj) in zip(indices, reverse(x))
        @test MOI.get(inner, MOI.ConstraintFunction(), ci) ≈
              2.0 * JuMP.index(xj)
    end
    return
end

function test_runtests_simple()
    # x[i] - 1 >= 0 for i in 1..3
    # normalize_and_add moves constant to set: 1.0*x[i] + 0.0 >= 1.0
    return MOI.Bridges.runtests(
        GenOpt.FunctionGeneratorBridge,
        model -> begin
            x = MOI.add_variables(model, 3)
            x_block = GenOpt.ContiguousArrayOfVariables(0, (3,))
            template = MOI.ScalarNonlinearFunction(
                :-,
                Any[
                    MOI.ScalarNonlinearFunction(
                        :getindex,
                        Any[x_block, GenOpt.IteratorIndex(1)],
                    ),
                    1.0,
                ],
            )
            iterators = [GenOpt.Iterator([1, 2, 3])]
            func_gen =
                GenOpt.FunctionGenerator{MOI.ScalarAffineFunction{Float64}}(
                    template,
                    iterators,
                )
            MOI.add_constraint(model, func_gen, MOI.Nonnegatives(3))
        end,
        model -> begin
            x = MOI.add_variables(model, 3)
            for xi in x
                MOI.add_constraint(
                    model,
                    MOI.ScalarAffineFunction(
                        [MOI.ScalarAffineTerm(1.0, xi)],
                        0.0,
                    ),
                    MOI.GreaterThan(1.0),
                )
            end
        end,
        cannot_unbridge = true,
    )
end

function test_runtests_equality()
    # x[i] - 5 == 0 for i in 1..2
    # normalize_and_add moves constant to set: 1.0*x[i] + 0.0 == 5.0
    return MOI.Bridges.runtests(
        GenOpt.FunctionGeneratorBridge,
        model -> begin
            x = MOI.add_variables(model, 2)
            x_block = GenOpt.ContiguousArrayOfVariables(0, (2,))
            template = MOI.ScalarNonlinearFunction(
                :-,
                Any[
                    MOI.ScalarNonlinearFunction(
                        :getindex,
                        Any[x_block, GenOpt.IteratorIndex(1)],
                    ),
                    5.0,
                ],
            )
            iterators = [GenOpt.Iterator([1, 2])]
            func_gen =
                GenOpt.FunctionGenerator{MOI.ScalarAffineFunction{Float64}}(
                    template,
                    iterators,
                )
            MOI.add_constraint(model, func_gen, MOI.Zeros(2))
        end,
        model -> begin
            x = MOI.add_variables(model, 2)
            for xi in x
                MOI.add_constraint(
                    model,
                    MOI.ScalarAffineFunction(
                        [MOI.ScalarAffineTerm(1.0, xi)],
                        0.0,
                    ),
                    MOI.EqualTo(5.0),
                )
            end
        end,
        cannot_unbridge = true,
    )
end

function test_runtests_consecutive()
    # x[i] + x[i+1] - 2 >= 0 for i in 1..2 (3 variables)
    # normalize_and_add: 1.0*x[i] + 1.0*x[i+1] + 0.0 >= 2.0
    return MOI.Bridges.runtests(
        GenOpt.FunctionGeneratorBridge,
        model -> begin
            x = MOI.add_variables(model, 3)
            x_block = GenOpt.ContiguousArrayOfVariables(0, (3,))
            idx = GenOpt.IteratorIndex(1)
            idx_plus_1 = MOI.ScalarNonlinearFunction(:+, Any[idx, 1])
            template = MOI.ScalarNonlinearFunction(
                :-,
                Any[
                    MOI.ScalarNonlinearFunction(
                        :+,
                        Any[
                            MOI.ScalarNonlinearFunction(
                                :getindex,
                                Any[x_block, idx],
                            ),
                            MOI.ScalarNonlinearFunction(
                                :getindex,
                                Any[x_block, idx_plus_1],
                            ),
                        ],
                    ),
                    2.0,
                ],
            )
            iterators = [GenOpt.Iterator([1, 2])]
            func_gen =
                GenOpt.FunctionGenerator{MOI.ScalarAffineFunction{Float64}}(
                    template,
                    iterators,
                )
            MOI.add_constraint(model, func_gen, MOI.Nonnegatives(2))
        end,
        model -> begin
            x = MOI.add_variables(model, 3)
            MOI.add_constraint(
                model,
                MOI.ScalarAffineFunction(
                    [
                        MOI.ScalarAffineTerm(1.0, x[1]),
                        MOI.ScalarAffineTerm(1.0, x[2]),
                    ],
                    0.0,
                ),
                MOI.GreaterThan(2.0),
            )
            MOI.add_constraint(
                model,
                MOI.ScalarAffineFunction(
                    [
                        MOI.ScalarAffineTerm(1.0, x[2]),
                        MOI.ScalarAffineTerm(1.0, x[3]),
                    ],
                    0.0,
                ),
                MOI.GreaterThan(2.0),
            )
        end,
        cannot_unbridge = true,
    )
end

function test_expand_constant()
    func = MOI.ScalarNonlinearFunction(:+, Any[GenOpt.IteratorIndex(1), 1.0])
    result = GenOpt._expand(func, [5.0])
    @test result == 6.0
    for (head, expected) in ((:+, 0.0), (:*, 1.0))
        empty = MOI.ScalarNonlinearFunction(head, Any[])
        @test GenOpt._expand(empty, Any[]) === expected
    end
end

function test_expand_variable()
    x = GenOpt.ContiguousArrayOfVariables(0, (3,))
    index_expr =
        MOI.ScalarNonlinearFunction(:+, Any[GenOpt.IteratorIndex(1), 1])
    func = MOI.ScalarNonlinearFunction(:getindex, Any[x, index_expr])
    result = GenOpt._expand(func, [1])
    @test result == MOI.VariableIndex(2)
end

function test_build_nested_quadratic()
    for T in (Float32, Float64)
        model = MOI.Utilities.Model{T}()
        variables = MOI.add_variables(model, 3)
        block = GenOpt.ContiguousArrayOfVariables(0, (3,))
        indexed = MOI.ScalarNonlinearFunction(
            :getindex,
            Any[block, GenOpt.IteratorIndex(1)],
        )
        template = MOI.ScalarNonlinearFunction(
            :-,
            Any[
                MOI.ScalarNonlinearFunction(
                    :*,
                    Any[
                        MOI.ScalarNonlinearFunction(:+, Any[indexed, 1]),
                        MOI.ScalarNonlinearFunction(:-, Any[indexed, 2]),
                    ],
                ),
                9,
            ],
        )
        F, S = MOI.ScalarQuadraticFunction{T}, MOI.LessThan{T}
        expanded = GenOpt._build_function(F, template, Any[2])
        @test expanded isa F
        MOI.Utilities.canonicalize!(expanded)
        @test expanded.quadratic_terms ==
              [MOI.ScalarQuadraticTerm(T(2), variables[2], variables[2])]
        @test expanded.affine_terms ==
              [MOI.ScalarAffineTerm(-one(T), variables[2])]
        @test expanded.constant === T(-11)
        func = GenOpt.FunctionGenerator{F}(
            template,
            GenOpt.Iterator[GenOpt.Iterator([1, 2, 3])],
        )
        bridge = MOI.Bridges.Constraint.bridge_constraint(
            GenOpt.FunctionGeneratorBridge{T,F,S},
            model,
            func,
            MOI.Nonpositives(3),
        )
        @test length(bridge.constraints) == 3
        for (index, variable) in zip(bridge.constraints, variables)
            expanded = MOI.get(model, MOI.ConstraintFunction(), index)
            MOI.Utilities.canonicalize!(expanded)
            @test expanded.quadratic_terms ==
                  [MOI.ScalarQuadraticTerm(T(2), variable, variable)]
            @test expanded.affine_terms ==
                  [MOI.ScalarAffineTerm(-one(T), variable)]
            @test expanded.constant === zero(T)
            @test MOI.get(model, MOI.ConstraintSet(), index) ==
                  MOI.LessThan(T(11))
        end
    end
    return
end

function _test_build_function_and_bridge(
    ::Type{T},
    template,
    values,
    expected::Vector{F},
) where {T,F}
    for (value, func) in zip(values, expected)
        expanded = GenOpt._build_function(F, template, Any[value])
        @test expanded isa F
        @test expanded ≈ func
    end
    model = MOI.Utilities.Model{T}()
    reference = MOI.Utilities.Model{T}()
    MOI.add_variables(model, 3)
    MOI.add_variables(reference, 3)
    generator = GenOpt.FunctionGenerator{F}(
        template,
        GenOpt.Iterator[GenOpt.Iterator(values)],
    )
    bridge = MOI.Bridges.Constraint.bridge_constraint(
        GenOpt.FunctionGeneratorBridge{T,F,MOI.LessThan{T}},
        model,
        generator,
        MOI.Nonpositives(length(values)),
    )
    @test length(bridge.constraints) == length(expected)
    for (index, func) in zip(bridge.constraints, expected)
        reference_index = MOI.Utilities.normalize_and_add_constraint(
            reference,
            func,
            MOI.LessThan(zero(T)),
        )
        @test MOI.get(model, MOI.ConstraintFunction(), index) ≈
              MOI.get(reference, MOI.ConstraintFunction(), reference_index)
        @test MOI.get(model, MOI.ConstraintSet(), index) ==
              MOI.get(reference, MOI.ConstraintSet(), reference_index)
    end
    return
end

function test_build_variable_function()
    template = MOI.ScalarNonlinearFunction(
        :getindex,
        Any[
            GenOpt.ContiguousArrayOfVariables(0, (3,)),
            GenOpt.IteratorIndex(1),
        ],
    )
    for T in (Float32, Float64)
        _test_build_function_and_bridge(
            T,
            template,
            [1, 2, 3],
            MOI.VariableIndex.(1:3),
        )
    end
    return
end

function test_build_computed_constants()
    index = GenOpt.IteratorIndex(1)
    x = MOI.VariableIndex(1)
    for T in (Float32, Float64)
        coefficient = MOI.ScalarNonlinearFunction(:+, Any[index, one(T)])
        product = MOI.ScalarNonlinearFunction(:*, Any[coefficient, x])
        _test_build_function_and_bridge(
            T,
            product,
            [1, 2],
            [
                MOI.ScalarAffineFunction(
                    [MOI.ScalarAffineTerm(T(i + 1), x)],
                    zero(T),
                ) for i in 1:2
            ],
        )
        sine = MOI.ScalarNonlinearFunction(:sin, Any[index])
        sum = MOI.ScalarNonlinearFunction(:+, Any[x, sine])
        _test_build_function_and_bridge(
            T,
            sum,
            [1, 2],
            [
                MOI.ScalarAffineFunction(
                    [MOI.ScalarAffineTerm(one(T), x)],
                    T(sin(i)),
                ) for i in 1:2
            ],
        )
    end
    return
end

function test_build_computed_constants_precision()
    index = GenOpt.IteratorIndex(1)
    x = MOI.VariableIndex(1)
    for T in (Float32, Float64, BigFloat)
        value = nextfloat(one(T))
        for (head, args, expected) in
            ((:exp, Any[index], exp(value)), (:-, Any[index, 1], value - 1))
            coefficient = MOI.ScalarNonlinearFunction(head, args)
            folded = GenOpt._expand(coefficient, Any[value])
            @test folded isa T
            @test folded == expected
            product = MOI.ScalarNonlinearFunction(:*, Any[coefficient, x])
            for F in
                (MOI.ScalarAffineFunction{T}, MOI.ScalarQuadraticFunction{T})
                expanded = GenOpt._build_function(F, product, Any[value])
                # Approximate equality could miss the Float64 round-trip.
                terms =
                    expanded isa MOI.ScalarAffineFunction ? expanded.terms :
                    expanded.affine_terms
                @test only(terms).coefficient == expected
                reference = convert(
                    F,
                    MOI.ScalarAffineFunction(
                        [MOI.ScalarAffineTerm(expected, x)],
                        zero(T),
                    ),
                )
                _test_build_function_and_bridge(
                    T,
                    product,
                    [value],
                    [reference],
                )
            end
        end
    end
    return
end

function test_build_nary_quadratic_product()
    x = MOI.VariableIndex(1)
    for T in (Float32, Float64)
        # MOI's nonlinear representation of a quadratic term has three args.
        for args in (Any[T(2), x, x], Any[x, T(2), x], Any[x, x, T(2)])
            _test_build_function_and_bridge(
                T,
                MOI.ScalarNonlinearFunction(:*, args),
                [1],
                [
                    MOI.ScalarQuadraticFunction(
                        [MOI.ScalarQuadraticTerm(T(4), x, x)],
                        MOI.ScalarAffineTerm{T}[],
                        zero(T),
                    ),
                ],
            )
        end
    end
    return
end

function test_build_mixed_coefficient_types()
    x = MOI.VariableIndex(1)
    index = GenOpt.IteratorIndex(1)
    for T in (Float32, Float64), coefficient in (Int32(2), 2.0f0, 1 // 2)
        for (arg, values) in (
            (coefficient, [1]),
            (index, [coefficient]),
            (
                MOI.ScalarNonlinearFunction(
                    :getindex,
                    Any[[coefficient], index],
                ),
                [1],
            ),
        )
            expected = MOI.ScalarAffineFunction(
                [MOI.ScalarAffineTerm(T(coefficient), x)],
                zero(T),
            )
            for F in
                (MOI.ScalarAffineFunction{T}, MOI.ScalarQuadraticFunction{T})
                _test_build_function_and_bridge(
                    T,
                    MOI.ScalarNonlinearFunction(:*, Any[arg, x]),
                    values,
                    [convert(F, expected)],
                )
            end
        end
    end
    return
end

function test_build_zero_dimensional_array_indices()
    for T in (Float32, Float64),
        F in (MOI.ScalarAffineFunction{T}, MOI.ScalarQuadraticFunction{T})

        variable = GenOpt.ContiguousArrayOfVariables(0, ())
        for collection in (variable, fill(T(2)))
            template = MOI.ScalarNonlinearFunction(:getindex, Any[collection])
            expected = convert(F, collection[])
            _test_build_function_and_bridge(T, template, [1], [expected])
        end
    end
    return
end

function test_build_multidimensional_array_indices()
    index = GenOpt.IteratorIndex(1)
    for T in (Float32, Float64),
        F in (MOI.ScalarAffineFunction{T}, MOI.ScalarQuadraticFunction{T}),
        dimensions in ((1, 3), (1, 1, 3), (1, 1, 1, 3))

        variables = GenOpt.ContiguousArrayOfVariables(0, dimensions)
        data = reshape(T[2, 3, 4], dimensions)
        for collection in (variables, data), cartesian in (false, true)
            # A one-dimensional CartesianIndex followed by ordinary indices
            # selects the same element but exercises general index expansion.
            indices = Any[ones(Int, length(dimensions)-1)..., index]
            if cartesian
                indices[1] = CartesianIndex(1)
            end
            template = MOI.ScalarNonlinearFunction(
                :getindex,
                Any[collection, indices...],
            )
            expected = [convert(F, collection[i]) for i in 2:3]
            _test_build_function_and_bridge(T, template, [2, 3], expected)
        end
    end
    return
end

function test_build_index_number_types()
    index = GenOpt.IteratorIndex(1)
    variables = GenOpt.ContiguousArrayOfVariables(0, (3,))
    template = MOI.ScalarNonlinearFunction(:getindex, Any[variables, index])
    for value in (Int32(2), 2.0f0)
        @test @inferred(GenOpt._to_int(value, Any[])) === 2
        @test @inferred(GenOpt._eval_index(value, Any[])) === 2.0
        for T in (Float32, Float64),
            F in (MOI.ScalarAffineFunction{T}, MOI.ScalarQuadraticFunction{T})

            expected = convert(F, MOI.VariableIndex(2))
            _test_build_function_and_bridge(T, template, [value], [expected])
        end
    end
    return
end

function test_build_general_array_indices()
    index = GenOpt.IteratorIndex(1)
    x = MOI.VariableIndex(1)
    for T in (Float32, Float64)
        for collection in (
            T[2, 3, 4],
            T[2 3 4],
            GenOpt.ContiguousArrayOfVariables(0, (3,)),
            GenOpt.ContiguousArrayOfVariables(0, (1, 3)),
        )
            cartesian =
                ndims(collection) == 1 ? CartesianIndex(2) :
                CartesianIndex(1, 2)
            for (arg, values, resolved) in (
                (MOI.ScalarNonlinearFunction(:abs, Any[index]), [-1], 1),
                (MOI.ScalarNonlinearFunction(:+, Any[index, 1, 1]), [1], 3),
                (index, [2], 2),
                (cartesian, [1], 2),
                (index, [cartesian], 2),
                (
                    MOI.ScalarNonlinearFunction(
                        :getindex,
                        Any[Dict(:a => 2), :a],
                    ),
                    [1],
                    2,
                ),
                (
                    MOI.ScalarNonlinearFunction(
                        :getindex,
                        Any[[2], CartesianIndex(1)],
                    ),
                    [1],
                    2,
                ),
                (
                    MOI.ScalarNonlinearFunction(:getindex, Any[index, 1]),
                    [(first(CartesianIndices(collection)),)],
                    1,
                ),
            )
                lookup =
                    MOI.ScalarNonlinearFunction(:getindex, Any[collection, arg])
                value = collection[resolved]
                for F in (
                    MOI.ScalarAffineFunction{T},
                    MOI.ScalarQuadraticFunction{T},
                )
                    _test_build_function_and_bridge(
                        T,
                        lookup,
                        values,
                        [convert(F, value)],
                    )
                    if value isa Number
                        _test_build_function_and_bridge(
                            T,
                            MOI.ScalarNonlinearFunction(:*, Any[lookup, x]),
                            values,
                            [
                                convert(
                                    F,
                                    MOI.ScalarAffineFunction(
                                        [MOI.ScalarAffineTerm(value, x)],
                                        zero(T),
                                    ),
                                ),
                            ],
                        )
                    end
                end
            end
        end
        invalid = MOI.ScalarNonlinearFunction(:getindex, Any[T[2], index, 2])
        for F in (MOI.ScalarAffineFunction{T}, MOI.ScalarQuadraticFunction{T})
            @test_throws BoundsError GenOpt._build_function(F, invalid, Any[1])
        end
    end
    return
end

function test_build_dictionary_symbolic_key()
    x, y = MOI.VariableIndex(1), MOI.VariableIndex(2)
    dict = Dict(:a => x, :b => y)
    for T in (Float32, Float64),
        F in (MOI.ScalarAffineFunction{T}, MOI.ScalarQuadraticFunction{T})

        for (arg, values, expected) in
            ((:a, [1], [x]), (GenOpt.IteratorIndex(1), [:a, :b], [x, y]))
            _test_build_function_and_bridge(
                T,
                MOI.ScalarNonlinearFunction(:getindex, Any[dict, arg]),
                values,
                [convert(F, variable) for variable in expected],
            )
        end
    end
    return
end

function test_build_embedded_polynomial()
    x, y = MOI.VariableIndex(1), MOI.VariableIndex(2)
    for T in (Float32, Float64)
        affine =
            MOI.ScalarAffineFunction([MOI.ScalarAffineTerm(T(2), x)], one(T))
        affine_copy = copy(affine)
        template = MOI.ScalarNonlinearFunction(:+, Any[y, affine])
        expected = MOI.ScalarAffineFunction(
            [MOI.ScalarAffineTerm(T(2), x), MOI.ScalarAffineTerm(one(T), y)],
            one(T),
        )
        _test_build_function_and_bridge(T, template, [1], [expected])
        _test_build_function_and_bridge(
            T,
            template,
            [1],
            [convert(MOI.ScalarQuadraticFunction{T}, expected)],
        )
        quadratic = MOI.ScalarQuadraticFunction(
            [MOI.ScalarQuadraticTerm(T(2), x, x)],
            [MOI.ScalarAffineTerm(T(3), x)],
            T(4),
        )
        quadratic_copy = copy(quadratic)
        _test_build_function_and_bridge(
            T,
            MOI.ScalarNonlinearFunction(:+, Any[y, quadratic]),
            [1],
            [
                MOI.ScalarQuadraticFunction(
                    [MOI.ScalarQuadraticTerm(T(2), x, x)],
                    [
                        MOI.ScalarAffineTerm(T(3), x),
                        MOI.ScalarAffineTerm(one(T), y),
                    ],
                    T(4),
                ),
            ],
        )
        @test affine ≈ affine_copy
        @test quadratic ≈ quadratic_copy
    end
    return
end

function test_build_constant_nonlinear_function()
    template = MOI.ScalarNonlinearFunction(:+, Any[GenOpt.IteratorIndex(1), 1])
    for T in (Float32, Float64)
        _test_build_function_and_bridge(
            T,
            template,
            [1, 2],
            [MOI.ScalarNonlinearFunction(:+, Any[T(i + 1)]) for i in 1:2],
        )
    end
    return
end

function test_build_rejects_nonpolynomial_functions()
    x = MOI.VariableIndex(1)
    for T in (Float32, Float64)
        for (F, template) in (
            (
                MOI.ScalarAffineFunction{T},
                MOI.ScalarNonlinearFunction(:*, Any[x, x]),
            ),
            (
                MOI.ScalarAffineFunction{T},
                MOI.ScalarNonlinearFunction(:sin, Any[x]),
            ),
            (
                MOI.ScalarQuadraticFunction{T},
                MOI.ScalarNonlinearFunction(:*, Any[x, x, x]),
            ),
            (
                MOI.ScalarQuadraticFunction{T},
                MOI.ScalarNonlinearFunction(:sin, Any[x]),
            ),
        )
            @test_throws InexactError GenOpt._build_function(F, template, Any[])
        end
    end
    return
end

function test_affine_jump_wrapped_iterator_index()
    # The JuMP wrapper's `prepare(it::IteratorValues)` produces SNFs of the form
    # `SNF(:getindex, [IteratorIndex(k), value_index])` because iterator values
    # are stored as tuples (so the value is `values[k][value_index]`). A
    # constraint like `x[k+1] + x[k] == c` produces the index expression
    # `SNF(:+, [SNF(:getindex, [IteratorIndex(1), 1]), 1])` inside a `:getindex`
    # on `x`. Exercise that path so `_eval_index` resolves it correctly.
    x_block = GenOpt.ContiguousArrayOfVariables(0, (5,))
    k_idx =
        MOI.ScalarNonlinearFunction(:getindex, Any[GenOpt.IteratorIndex(1), 1])
    k_plus_1 = MOI.ScalarNonlinearFunction(:+, Any[k_idx, 1])
    template = MOI.ScalarNonlinearFunction(
        :+,
        Any[
            MOI.ScalarNonlinearFunction(:getindex, Any[x_block, k_idx]),
            MOI.ScalarNonlinearFunction(:getindex, Any[x_block, k_plus_1]),
        ],
    )
    out = MOI.ScalarAffineFunction(MOI.ScalarAffineTerm{Float64}[], 0.0)
    values = Any[(2,)]
    GenOpt._expand_affine!(out, template, values, 1.0)
    @test out.constant == 0.0
    @test length(out.terms) == 2
    @test out.terms[1].coefficient == 1.0
    @test out.terms[1].variable == MOI.VariableIndex(2)
    @test out.terms[2].coefficient == 1.0
    @test out.terms[2].variable == MOI.VariableIndex(3)
end

function test_chained_iterator_indices()
    index = GenOpt.IteratorIndex(1)
    values = Any[GenOpt.IteratorIndex(2), 3.0]
    @test @inferred(GenOpt._integer_index(index, values))
    @test @inferred(GenOpt._to_int(index, values)) === 3
    @test @inferred(GenOpt._eval_index(index, values)) === 3.0
    values[2] = CartesianIndex(3)
    @test !GenOpt._integer_index(index, values)
    wrapped = MOI.ScalarNonlinearFunction(:getindex, Any[index, 1])
    for value in (2, 2.0, 2.0f0)
        @test GenOpt._eval_index(wrapped, Any[(value,)]) === 2.0
        @test GenOpt._eval_index(wrapped, Any[[value]]) === 2.0
    end
    return
end

function test_eval_index_getindex_iterator_index_alloc()
    # JuMP-wrapped iterator-reference pattern (`SNF(:getindex, [IteratorIndex(k), j])`).
    # `_eval_index` is intentionally allowed small allocations — see the comment
    # at its definition: it is called only off the `:getindex` resolution path,
    # not the affine hot path, so the recursive `Float64` return type isn't
    # forced to be allocation-free. The bound below is the headroom around the
    # one box per `Vector{Any}` read (tuple value + arg slot). Tighten if the
    # implementation later avoids those.
    expr =
        MOI.ScalarNonlinearFunction(:getindex, Any[GenOpt.IteratorIndex(1), 1])
    values = Any[(7,)]
    @test GenOpt._eval_index(expr, values) === 7.0
    @test GenOpt._to_int(expr, values) === 7
    # Warm up before measuring so first-call compilation isn't counted.
    GenOpt._eval_index(expr, values)
    GenOpt._to_int(expr, values)
    @test @allocated(GenOpt._eval_index(expr, values)) <= 64
    @test @allocated(GenOpt._to_int(expr, values)) <= 64
end

function test_eval_index_getindex_data_collection()
    # Covers the `coll isa IteratorIndex ? ... : coll` else branch — used when
    # an inner index expression itself dereferences a constant data array,
    # e.g. `vpll_d[some_data[k], s]`.
    data = [10, 20, 30, 40]
    expr = MOI.ScalarNonlinearFunction(
        :getindex,
        Any[
            data,
            MOI.ScalarNonlinearFunction(:+, Any[GenOpt.IteratorIndex(1), 1]),
        ],
    )
    @test GenOpt._eval_index(expr, [1]) == 20.0
    @test GenOpt._to_int(expr, [2]) == 30
end

function test_eval_index_getindex_n3()
    # Covers the n == 3 (2-D `getindex`) branch of `_eval_index`.
    mat = [10 20; 30 40]
    expr = MOI.ScalarNonlinearFunction(
        :getindex,
        Any[mat, GenOpt.IteratorIndex(1), GenOpt.IteratorIndex(2)],
    )
    @test GenOpt._eval_index(expr, Any[2, 1]) == 30.0
end

function test_eval_index_getindex_nlarge()
    # Covers the ntuple fallback branch (n > 3). 3-rd order tensor — fallback
    # path that pays one box per call, so we don't check allocations here.
    arr = reshape(collect(1:8), (2, 2, 2))
    expr = MOI.ScalarNonlinearFunction(
        :getindex,
        Any[
            arr,
            GenOpt.IteratorIndex(1),
            GenOpt.IteratorIndex(2),
            GenOpt.IteratorIndex(3),
        ],
    )
    @test GenOpt._eval_index(expr, Any[2, 2, 2]) == 8.0
end

function test_eval_index_unsupported_head_error()
    # Covers the unsupported-SNF-head error branch. The error message must
    # NOT call `string(::SNF)` on an SNF containing `IteratorIndex` — that
    # would trigger an unrelated MOI `_to_string` MethodError and mask the
    # real "Cannot resolve" message.
    expr = MOI.ScalarNonlinearFunction(:sin, Any[GenOpt.IteratorIndex(1)])
    err = try
        GenOpt._eval_index(expr, Any[(2,)])
    catch e
        e
    end
    @test err isa ErrorException
    msg = sprint(showerror, err)
    @test occursin("Cannot resolve `getindex` index", msg)
    @test occursin(":sin", msg)
end

function test_eval_index_unsupported_type_error()
    # Covers the top-level unsupported-type fallback (anything that is not
    # Integer / AbstractFloat / IteratorIndex / SNF).
    err = try
        GenOpt._eval_index(:not_a_number, Any[])
    catch e
        e
    end
    @test err isa ErrorException
    @test occursin("Symbol", sprint(showerror, err))
end

function test_to_int_unsupported_type_error()
    # Same as above for `_to_int`'s top-level fallback.
    err = try
        GenOpt._to_int(:not_a_number, Any[])
    catch e
        e
    end
    @test err isa ErrorException
    @test occursin("Symbol", sprint(showerror, err))
end

function test_to_int_abstract_float()
    # Covers the `_to_int` AbstractFloat branch: a Float index is truncated.
    @test GenOpt._to_int(2.0, Any[]) === 2
end

function test_eval_index_abstract_float()
    # Covers the `_eval_index` AbstractFloat branch.
    @test GenOpt._eval_index(2.5f0, Any[]) === 2.5
end

function test_eval_index_unary_minus()
    # Covers `:- && n == 1` in `_eval_index`.
    expr = MOI.ScalarNonlinearFunction(:-, Any[GenOpt.IteratorIndex(1)])
    @test GenOpt._eval_index(expr, [3]) === -3.0
end

function test_eval_index_division()
    # Covers `:/ && n == 2` in `_eval_index`.
    expr = MOI.ScalarNonlinearFunction(:/, Any[GenOpt.IteratorIndex(1), 2])
    @test GenOpt._eval_index(expr, [7]) === 3.5
end

function test_eval_index_pow()
    # Covers `:^ && n == 2` in `_eval_index`.
    expr = MOI.ScalarNonlinearFunction(:^, Any[GenOpt.IteratorIndex(1), 3])
    @test GenOpt._eval_index(expr, [2]) === 8.0
end

function test_resolve_getindex_fallback()
    # Covers `_resolve_getindex` (and the `else` branch in
    # `_expand_getindex_affine!` that calls it). Triggered when the collection
    # type is not matched by any of the specialized branches — e.g. a
    # `Vector{Any}` of variables that is neither `ContiguousArrayOfVariables`
    # nor `AbstractArray{<:Number}`.
    x = [MOI.VariableIndex(1), MOI.VariableIndex(2), MOI.VariableIndex(3)]
    coll = convert(Vector{Any}, x)
    template = MOI.ScalarNonlinearFunction(
        :getindex,
        Any[coll, GenOpt.IteratorIndex(1)],
    )
    out = MOI.ScalarAffineFunction(MOI.ScalarAffineTerm{Float64}[], 0.0)
    GenOpt._expand_affine!(out, template, Any[2], 1.0)
    @test out.constant == 0.0
    @test length(out.terms) == 1
    @test out.terms[1].coefficient == 1.0
    @test out.terms[1].variable == MOI.VariableIndex(2)
end

function test_expand_with_variable_in_expr()
    func = MOI.ScalarNonlinearFunction(
        :+,
        Any[MOI.VariableIndex(1), GenOpt.IteratorIndex(1)],
    )
    result = GenOpt._expand(func, [3.0])
    @test result isa MOI.ScalarNonlinearFunction
    @test result.head == :+
    @test result.args[1] == MOI.VariableIndex(1)
    @test result.args[2] == 3.0
end

function test_simple_constraint_group()
    # min sum(x)  s.t.  x[i] >= 1 for i in 1..3
    optimizer = _create_optimizer()
    x = MOI.add_variables(optimizer, 3)
    for xi in x
        MOI.add_constraint(optimizer, xi, MOI.GreaterThan(0.0))
    end

    x_block = GenOpt.ContiguousArrayOfVariables(0, (3,))
    template = MOI.ScalarNonlinearFunction(
        :-,
        Any[
            MOI.ScalarNonlinearFunction(
                :getindex,
                Any[x_block, GenOpt.IteratorIndex(1)],
            ),
            1.0,
        ],
    )
    iterators = [GenOpt.Iterator([1, 2, 3])]
    func_gen = GenOpt.FunctionGenerator{MOI.ScalarAffineFunction{Float64}}(
        template,
        iterators,
    )
    MOI.add_constraint(optimizer, func_gen, MOI.Nonnegatives(3))

    _minimize!(optimizer, _affine_sum(x))
    MOI.optimize!(optimizer)
    @test MOI.get(optimizer, MOI.TerminationStatus()) == MOI.OPTIMAL

    for xi in x
        @test MOI.get(optimizer, MOI.VariablePrimal(), xi) ≈ 1.0 atol = 1e-6
    end
end

# The filter of the sum compares its values with the row of the constraint,
# as in the bus balances of an optimal power flow.
function test_correlated_filter_constraint_group()
    group = [2, 1, 2, 2]
    model = JuMP.Model(_create_optimizer)
    JuMP.@variable(model, x[1:4])
    JuMP.@variable(model, y[1:3])
    JuMP.fix.(x, [1.0, 3.0, 5.0, 7.0])
    JuMP.@objective(model, Min, sum(y))
    JuMP.@constraint(
        model,
        [i in 1:3],
        y[i] - GenOpt.lazy_sum(2x[j] for j in 1:4 if group[j] == i) == i,
        container = GenOpt.ParametrizedArray,
    )
    JuMP.optimize!(model)
    @test JuMP.termination_status(model) == MOI.OPTIMAL
    @test JuMP.value.(y) ≈ [7, 28, 3]
    return
end

# The nonlinear expansion selects the same terms in each row.
function test_correlated_filter_nonlinear_expansion()
    group = [2, 1, 2, 2]
    model = JuMP.Model()
    JuMP.@variable(model, x[1:4])
    JuMP.@variable(model, y[1:3])
    JuMP.@constraint(
        model,
        [i in 1:3],
        sin(y[i]) - GenOpt.lazy_sum(x[j] for j in 1:4 if group[j] == i) == 0,
        container = GenOpt.ParametrizedArray,
    )
    F = GenOpt.FunctionGenerator{MOI.ScalarNonlinearFunction}
    backend = JuMP.backend(model)
    ci = only(MOI.get(backend, MOI.ListOfConstraintIndices{F,MOI.Zeros}()))
    generator = MOI.get(backend, MOI.ConstraintFunction(), ci)
    dest = MOI.Utilities.Model{Float64}()
    MOI.add_variables(dest, 7)
    cis = GenOpt.add_constraints(dest, generator, MOI.EqualTo(0.0))
    # Variable `k` takes value `k`, so `y[i]` takes value `4 + i`.
    for (i, ci) in enumerate(cis)
        f = MOI.get(dest, MOI.ConstraintFunction(), ci)
        value = MOI.Utilities.eval_variables(vi -> Float64(vi.value), dest, f)
        expected = sin(4 + i) - sum(j for j in 1:4 if group[j] == i; init = 0)
        @test value ≈ expected
    end
    return
end

function test_consecutive_constraint_group()
    # min sum(x)  s.t.  x[i] + x[i+1] >= 2 for i in 1..4, x[i] >= 0
    optimizer = _create_optimizer()
    x = MOI.add_variables(optimizer, 5)
    for xi in x
        MOI.add_constraint(optimizer, xi, MOI.GreaterThan(0.0))
    end

    x_block = GenOpt.ContiguousArrayOfVariables(0, (5,))
    idx = GenOpt.IteratorIndex(1)
    idx_plus_1 = MOI.ScalarNonlinearFunction(:+, Any[idx, 1])
    template = MOI.ScalarNonlinearFunction(
        :-,
        Any[
            MOI.ScalarNonlinearFunction(
                :+,
                Any[
                    MOI.ScalarNonlinearFunction(:getindex, Any[x_block, idx]),
                    MOI.ScalarNonlinearFunction(
                        :getindex,
                        Any[x_block, idx_plus_1],
                    ),
                ],
            ),
            2.0,
        ],
    )
    iterators = [GenOpt.Iterator([1, 2, 3, 4])]
    func_gen = GenOpt.FunctionGenerator{MOI.ScalarAffineFunction{Float64}}(
        template,
        iterators,
    )
    MOI.add_constraint(optimizer, func_gen, MOI.Nonnegatives(4))

    _minimize!(optimizer, _affine_sum(x))
    MOI.optimize!(optimizer)
    @test MOI.get(optimizer, MOI.TerminationStatus()) == MOI.OPTIMAL

    for i in 1:4
        xi = MOI.get(optimizer, MOI.VariablePrimal(), x[i])
        xi1 = MOI.get(optimizer, MOI.VariablePrimal(), x[i+1])
        @test xi + xi1 >= 2.0 - 1e-6
    end
end

function test_parameter_data_lookup()
    # min sum(x)  s.t.  x[i] >= demand[i] for i in 1..3
    # demand = [1.0, 2.0, 3.0]
    optimizer = _create_optimizer()
    x = MOI.add_variables(optimizer, 3)
    for xi in x
        MOI.add_constraint(optimizer, xi, MOI.GreaterThan(0.0))
    end

    demand = [1.0, 2.0, 3.0]
    x_block = GenOpt.ContiguousArrayOfVariables(0, (3,))
    idx = GenOpt.IteratorIndex(1)
    template = MOI.ScalarNonlinearFunction(
        :-,
        Any[
            MOI.ScalarNonlinearFunction(:getindex, Any[x_block, idx]),
            MOI.ScalarNonlinearFunction(:getindex, Any[demand, idx]),
        ],
    )
    iterators = [GenOpt.Iterator([1, 2, 3])]
    func_gen = GenOpt.FunctionGenerator{MOI.ScalarAffineFunction{Float64}}(
        template,
        iterators,
    )
    MOI.add_constraint(optimizer, func_gen, MOI.Nonnegatives(3))

    _minimize!(optimizer, _affine_sum(x))
    MOI.optimize!(optimizer)
    @test MOI.get(optimizer, MOI.TerminationStatus()) == MOI.OPTIMAL

    for (i, d) in enumerate(demand)
        @test MOI.get(optimizer, MOI.VariablePrimal(), x[i]) ≈ d atol = 1e-6
    end
end

function test_multidim_constraint_group()
    # x[2*(i-1) + j] >= 1 for i in 1..2, j in 1..2  (4 constraints, 4 variables)
    optimizer = _create_optimizer()
    x = MOI.add_variables(optimizer, 4)
    for xi in x
        MOI.add_constraint(optimizer, xi, MOI.GreaterThan(0.0))
    end

    x_block = GenOpt.ContiguousArrayOfVariables(0, (4,))
    idx_expr = MOI.ScalarNonlinearFunction(
        :+,
        Any[
            MOI.ScalarNonlinearFunction(
                :*,
                Any[
                    2,
                    MOI.ScalarNonlinearFunction(
                        :-,
                        Any[GenOpt.IteratorIndex(1), 1],
                    ),
                ],
            ),
            GenOpt.IteratorIndex(2),
        ],
    )
    template = MOI.ScalarNonlinearFunction(
        :-,
        Any[
            MOI.ScalarNonlinearFunction(:getindex, Any[x_block, idx_expr]),
            1.0,
        ],
    )
    iterators = [GenOpt.Iterator([1, 2]), GenOpt.Iterator([1, 2])]
    func_gen = GenOpt.FunctionGenerator{MOI.ScalarAffineFunction{Float64}}(
        template,
        iterators,
    )
    MOI.add_constraint(optimizer, func_gen, MOI.Nonnegatives(4))

    _minimize!(optimizer, _affine_sum(x))
    MOI.optimize!(optimizer)
    @test MOI.get(optimizer, MOI.TerminationStatus()) == MOI.OPTIMAL

    for xi in x
        @test MOI.get(optimizer, MOI.VariablePrimal(), xi) ≈ 1.0 atol = 1e-6
    end
end

function test_equality_constraint_group()
    # x[i] == 5 for i in 1..3
    optimizer = _create_optimizer()
    x = MOI.add_variables(optimizer, 3)

    x_block = GenOpt.ContiguousArrayOfVariables(0, (3,))
    template = MOI.ScalarNonlinearFunction(
        :-,
        Any[
            MOI.ScalarNonlinearFunction(
                :getindex,
                Any[x_block, GenOpt.IteratorIndex(1)],
            ),
            5.0,
        ],
    )
    iterators = [GenOpt.Iterator([1, 2, 3])]
    func_gen = GenOpt.FunctionGenerator{MOI.ScalarAffineFunction{Float64}}(
        template,
        iterators,
    )
    MOI.add_constraint(optimizer, func_gen, MOI.Zeros(3))

    _minimize!(optimizer, _affine_sum(x))
    MOI.optimize!(optimizer)
    @test MOI.get(optimizer, MOI.TerminationStatus()) == MOI.OPTIMAL

    for xi in x
        @test MOI.get(optimizer, MOI.VariablePrimal(), xi) ≈ 5.0 atol = 1e-6
    end
end

# Integration test for using a non-`Vector` index set (e.g. `keys(dict)`) with a GenOpt
# `container` constraint.
#
# Why it is useful: models are frequently indexed by the keys of a `Dict` (component ids,
# names, ...) rather than by `1:n`, exactly like PowerModels. `keys(dict)` is iterable but not
# integer-indexable, so the iterator machinery must not assume `axe[1]`. This builds a
# vectorized constraint indexed over `keys(dict)` and checks it solves.
function test_constraint_indexed_over_dict_keys()
    demand = Dict(1 => 3.0, 2 => 5.0, 3 => 4.0)
    model = JuMP.direct_model(_create_optimizer())
    JuMP.@variable(model, x[1:3, 1:1])
    JuMP.@objective(model, Min, sum(x))
    # Index the family of constraints by `keys(demand)`, not `1:n`.
    JuMP.@constraint(
        model,
        [i in keys(demand)],
        x[i, 1] >= demand[i],
        container = GenOpt.ParametrizedArray,
    )
    JuMP.optimize!(model)
    @test JuMP.termination_status(model) == MOI.OPTIMAL
    @test JuMP.value(x[1, 1]) ≈ 3.0
    @test JuMP.value(x[2, 1]) ≈ 5.0
    @test JuMP.value(x[3, 1]) ≈ 4.0
end

function test_try_const_leaf_types()
    x = MOI.VariableIndex(1)
    index = GenOpt.IteratorIndex(1)
    for T in (Float32, Float64)
        for (expr, values, expected) in (
            (T(2), Any[], T(2)),
            (2, Any[], T(2)),
            (x, Any[], nothing),
            (index, Any[T(2)], T(2)),
            (index, Any[2], T(2)),
            (index, Any[1//2], T(0.5)),
            (:not_a_constant, Any[], nothing),
        )
            @test (@inferred Union{T,Nothing} GenOpt._try_const(
                T,
                expr,
                values,
            )) === expected
        end
        lookup = MOI.ScalarNonlinearFunction(:getindex, Any[T[1 2; 3 4], 1, 2])
        @test (@inferred Union{T,Nothing} GenOpt._try_const(
            T,
            lookup,
            Any[],
        )) === T(2)
    end
    return
end

function test_build_polynomial_leaf_and_operator_cases()
    x, y = MOI.VariableIndex(1), MOI.VariableIndex(2)
    for T in (Float32, Float64),
        F in (MOI.ScalarAffineFunction{T}, MOI.ScalarQuadraticFunction{T})

        for (template, coefficient, constant) in (
            (MOI.ScalarNonlinearFunction(:-, Any[x]), -one(T), zero(T)),
            (MOI.ScalarNonlinearFunction(:*, Any[x, 3]), T(3), zero(T)),
            (MOI.ScalarNonlinearFunction(:+, Any[x, 1//2]), one(T), T(0.5)),
        )
            expected = MOI.ScalarAffineFunction(
                [MOI.ScalarAffineTerm(coefficient, x)],
                constant,
            )
            _test_build_function_and_bridge(
                T,
                template,
                [1],
                [convert(F, expected)],
            )
        end
        constant = MOI.ScalarNonlinearFunction(:sin, Any[T(1)])
        _test_build_function_and_bridge(
            T,
            constant,
            [1],
            [convert(F, sin(T(1)))],
        )
        for n in (0, 3)
            invalid = MOI.ScalarNonlinearFunction(:-, Any[x for _ in 1:n])
            @test_throws r"Unexpected arity" GenOpt._build_function(
                F,
                invalid,
                Any[],
            )
        end
    end
    for T in (Float32, Float64)
        cross = MOI.ScalarNonlinearFunction(:*, Any[x, y])
        expected = MOI.ScalarQuadraticFunction(
            [MOI.ScalarQuadraticTerm(one(T), x, y)],
            MOI.ScalarAffineTerm{T}[],
            zero(T),
        )
        _test_build_function_and_bridge(T, cross, [1], [expected])
        for exponent in (2, 2.0, 2.0f0, 2 // 1)
            square = MOI.ScalarNonlinearFunction(:^, Any[x, exponent])
            expected = MOI.ScalarQuadraticFunction(
                [MOI.ScalarQuadraticTerm(T(2), x, x)],
                MOI.ScalarAffineTerm{T}[],
                zero(T),
            )
            _test_build_function_and_bridge(T, square, [1], [expected])
        end
    end
    return
end

function test_try_const_nested_affine_allocation_free()
    function _loop(::Type{T}, expr, values, n) where {T}
        result = nothing
        for _ in 1:n
            result = GenOpt._try_const(T, expr, values)
        end
        return result
    end
    indexed = MOI.ScalarNonlinearFunction(
        :getindex,
        Any[
            GenOpt.ContiguousArrayOfVariables(0, (3,)),
            GenOpt.IteratorIndex(1),
        ],
    )
    values = Any[2]
    for T in (Float32, Float64)
        template = MOI.ScalarNonlinearFunction(:+, Any[indexed, one(T)])
        # Quadratic products inspect affine factors for constant coefficients.
        # Reject variable-containing factors without allocating expanded trees.
        @test _loop(T, template, values, 1) === nothing
        if VERSION >= v"1.12"
            @test (@allocated _loop(T, template, values, 1000)) == 0
        end
    end
    return
end

function test_expand_quadratic_affine_recursion_allocation_free()
    function _loop!(
        out::MOI.ScalarQuadraticFunction{T},
        expr,
        values,
        n,
    ) where {T}
        for _ in 1:n
            empty!(out.quadratic_terms)
            empty!(out.affine_terms)
            out.constant = zero(T)
            GenOpt._expand_quadratic!(out, expr, values, one(T))
        end
        return
    end
    snf(head, args...) = MOI.ScalarNonlinearFunction(head, Any[args...])
    block = GenOpt.ContiguousArrayOfVariables(0, (3,))
    index = GenOpt.IteratorIndex(1)
    for T in (Float32, Float64)
        template = snf(
            :+,
            snf(
                :-,
                snf(:*, T(2), snf(:getindex, block, 1)),
                snf(:getindex, block, index),
            ),
            snf(:*, snf(:getindex, T[2, 3, 5], index), MOI.VariableIndex(3)),
            snf(:-, snf(:+, GenOpt.IteratorIndex(2), one(T))),
            snf(:*, GenOpt.IteratorIndex(3), T(2)),
            1,
        )
        # Follow chained placeholders to both numeric and variable leaves.
        values = Any[
            2,
            GenOpt.IteratorIndex(4),
            GenOpt.IteratorIndex(5),
            T(3),
            MOI.VariableIndex(1),
        ]
        out = MOI.ScalarQuadraticFunction(
            MOI.ScalarQuadraticTerm{T}[],
            MOI.ScalarAffineTerm{T}[],
            zero(T),
        )
        sizehint!(out.affine_terms, 4)
        @test @inferred(
            GenOpt._expand_quadratic!(out, template, values, one(T)),
        ) === nothing
        @test isempty(out.quadratic_terms)
        @test out.affine_terms == [
            MOI.ScalarAffineTerm(T(2), MOI.VariableIndex(1)),
            MOI.ScalarAffineTerm(-one(T), MOI.VariableIndex(2)),
            MOI.ScalarAffineTerm(T(3), MOI.VariableIndex(3)),
            MOI.ScalarAffineTerm(T(2), MOI.VariableIndex(1)),
        ]
        @test out.constant === T(-3)
        # Scalar products and lookups can recurse into the pre-sized output
        # without constructing intermediate polynomial or substituted trees.
        _loop!(out, template, values, 1)
        # Older Julia versions still box this mutually recursive path.
        if VERSION >= v"1.12"
            @test (@allocated _loop!(out, template, values, 1000)) == 0
        end
    end
    return
end

# `x[a[i]] - x[b[i]] + c` with `(a[i], b[i])` the values of the iterator.
function _difference_template(c)
    x = GenOpt.ContiguousArrayOfVariables(0, (3,))
    i = GenOpt.IteratorIndex(1)
    xi(k) = MOI.ScalarNonlinearFunction(
        :getindex,
        Any[x, MOI.ScalarNonlinearFunction(:getindex, Any[i, k])],
    )
    difference = MOI.ScalarNonlinearFunction(:-, Any[xi(1), xi(2)])
    return MOI.ScalarNonlinearFunction(:+, Any[difference, c])
end

const _DIFFERENCES = GenOpt.Iterator([(1, 2), (2, 3), (3, 1)])

function test_runtests_hyperrectangle()
    # The constant is moved to the interval of each row but the set of the
    # generator keeps the bounds it was given.
    return MOI.Bridges.runtests(
        GenOpt.FunctionGeneratorBridge,
        model -> begin
            MOI.add_variables(model, 3)
            func =
                GenOpt.FunctionGenerator{MOI.ScalarAffineFunction{Float64}}(
                    _difference_template(1.0),
                    GenOpt.Iterator[_DIFFERENCES],
                )
            set = MOI.HyperRectangle([-1.0, -2.0, -3.0], [1.0, 2.0, 3.0])
            MOI.add_constraint(model, func, set)
        end,
        model -> begin
            x = MOI.add_variables(model, 3)
            for (a, b, l, u) in
                ((1, 2, -2.0, 0.0), (2, 3, -3.0, 1.0), (3, 1, -4.0, 2.0))
                MOI.add_constraint(
                    model,
                    1.0 * x[a] - 1.0 * x[b],
                    MOI.Interval(l, u),
                )
            end
        end,
        cannot_unbridge = true,
    )
end

function test_solve_hyperrectangle()
    inner = HiGHS.Optimizer()
    MOI.set(inner, MOI.Silent(), true)
    # Only the GenOpt bridge so that the solver gets the `MOI.Interval` rows.
    optimizer = MOI.Bridges.LazyBridgeOptimizer(inner)
    MOI.Bridges.add_bridge(optimizer, GenOpt.FunctionGeneratorBridge{Float64})
    x = MOI.add_variables(optimizer, 3)
    func = GenOpt.FunctionGenerator{MOI.ScalarAffineFunction{Float64}}(
        _difference_template(0.0),
        GenOpt.Iterator[_DIFFERENCES],
    )
    set = MOI.HyperRectangle([-1.0, -2.0, -3.0], [1.0, 2.0, 3.0])
    ci = MOI.add_constraint(optimizer, func, set)
    @test MOI.get(optimizer, MOI.ConstraintSet(), ci) == set
    MOI.set(optimizer, MOI.ObjectiveSense(), MOI.MAX_SENSE)
    obj = 1.0 * x[1] - 1.0 * x[3]
    MOI.set(optimizer, MOI.ObjectiveFunction{typeof(obj)}(), obj)
    MOI.optimize!(optimizer)
    @test MOI.get(optimizer, MOI.TerminationStatus()) == MOI.OPTIMAL
    # The first two intervals limit `x[1] - x[3]` to `1 + 2`.
    @test MOI.get(optimizer, MOI.ObjectiveValue()) ≈ 3.0
    return
end

function test_jump_hyperrectangle()
    # MOI 1.56.0's split bridge claims generators it cannot lower. Run this
    # integration test on patched builds and on subsequent releases.
    F = GenOpt.FunctionGenerator{MOI.ScalarAffineFunction{Float64}}
    split_supports_generator = MOI.supports_constraint(
        MOI.Bridges.Constraint.SplitHyperRectangleBridge{Float64},
        F,
        MOI.HyperRectangle{Float64},
    )
    if Base.pkgversion(MOI) <= v"1.56.0" && split_supports_generator
        @test_skip !split_supports_generator
        return
    end
    model = JuMP.Model(HiGHS.Optimizer)
    JuMP.set_silent(model)
    JuMP.add_bridge(model, GenOpt.FunctionGeneratorBridge)
    JuMP.@variable(model, x[1:3])
    a, b = [1, 2, 3], [2, 3, 1]
    l, u = [-1.0, -2.0, -3.0], [1.0, 2.0, 3.0]
    JuMP.@constraint(
        model,
        [i in 1:3],
        l[i] <= x[a[i]] - x[b[i]] <= u[i],
        container = GenOpt.ParametrizedArray,
    )
    JuMP.@objective(model, Max, x[1] - x[3])
    JuMP.optimize!(model)
    @test JuMP.termination_status(model) == MOI.OPTIMAL
    @test JuMP.objective_value(model) ≈ 3.0
    return
end

function test_add_constraints_per_row_sets()
    # A nonlinear function goes through the row-by-row expansion while an
    # affine function goes through the batched expansion.
    for F in (MOI.ScalarNonlinearFunction, MOI.ScalarAffineFunction{Float64})
        model = MOI.Utilities.Model{Float64}()
        reference = MOI.Utilities.Model{Float64}()
        MOI.add_variables(model, 3)
        MOI.add_variables(reference, 3)
        template = _difference_template(1.0)
        func =
            GenOpt.FunctionGenerator{F}(template, GenOpt.Iterator[_DIFFERENCES])
        sets = MOI.Interval.([-1.0, -2.0, -3.0], [1.0, 2.0, 3.0])
        indices = GenOpt.add_constraints(model, func, sets)
        @test indices isa Vector{MOI.ConstraintIndex{F,MOI.Interval{Float64}}}
        for (index, value, set) in zip(indices, _DIFFERENCES.values, sets)
            expected = MOI.Utilities.normalize_and_add_constraint(
                reference,
                GenOpt._build_function(F, template, Any[value]),
                set,
            )
            @test MOI.get(model, MOI.ConstraintFunction(), index) ≈
                  MOI.get(reference, MOI.ConstraintFunction(), expected)
            @test MOI.get(model, MOI.ConstraintSet(), index) ==
                  MOI.get(reference, MOI.ConstraintSet(), expected)
        end
        @test_throws DimensionMismatch GenOpt.add_constraints(
            model,
            func,
            sets[1:2],
        )
    end
    return
end

function test_expand_affine_allocation_free()
    # Template: 2 * x[1] + price[i] * x[i] - 1 for i in 1..3
    # Exercises all the relevant branches: `+`, `-`, `*` (literal-on-left,
    # data-lookup-on-left), `:getindex` on both `ContiguousArrayOfVariables`
    # and `Vector{Float64}`.
    x_block = GenOpt.ContiguousArrayOfVariables(0, (3,))
    price = [2.0, 3.0, 5.0]
    idx = GenOpt.IteratorIndex(1)
    template = MOI.ScalarNonlinearFunction(
        :-,
        Any[
            MOI.ScalarNonlinearFunction(
                :+,
                Any[
                    MOI.ScalarNonlinearFunction(
                        :*,
                        Any[
                            2.0,
                            MOI.ScalarNonlinearFunction(
                                :getindex,
                                Any[x_block, 1],
                            ),
                        ],
                    ),
                    MOI.ScalarNonlinearFunction(
                        :*,
                        Any[
                            MOI.ScalarNonlinearFunction(
                                :getindex,
                                Any[price, idx],
                            ),
                            MOI.ScalarNonlinearFunction(
                                :getindex,
                                Any[x_block, idx],
                            ),
                        ],
                    ),
                ],
            ),
            1.0,
        ],
    )
    values = Vector{Any}(undef, 1)
    values[1] = 2  # iterator value
    out = MOI.ScalarAffineFunction(MOI.ScalarAffineTerm{Float64}[], 0.0)
    sizehint!(out.terms, 2) # final term count for this template
    # Warm up to force compilation.
    GenOpt._expand_affine!(out, template, values, 1.0)
    @test out.constant == -1.0
    @test length(out.terms) == 2
    @test out.terms[1].coefficient == 2.0
    @test out.terms[1].variable.value == 1
    @test out.terms[2].coefficient == 3.0
    @test out.terms[2].variable.value == 2
    # With the buffer pre-sized via `sizehint!` and `N ∈ {0, 1, 2}` enumerated
    # in `_expand_getindex_affine!`, the inner expansion is fully allocation-
    # free. Amortize over a loop to filter out one-shot @allocated overhead.
    function _loop!(out, expr, values, n)
        for _ in 1:n
            empty!(out.terms)
            out.constant = 0.0
            GenOpt._expand_affine!(out, expr, values, 1.0)
        end
    end
    _loop!(out, template, values, 1) # warm
    @test (@allocated _loop!(out, template, values, 1000)) == 0
end

end  # module

TestBridge.runtests()
