# Copyright (c) 2024: Benoît Legat and contributors
#
# Use of this source code is governed by an MIT-style license that can be found
# in the LICENSE.md file or at https://opensource.org/licenses/MIT.

const ScalarFunction = Union{
    MOI.ScalarNonlinearFunction,
    GenOpt.PolynomialFunction,
    GenOpt.SumGenerator,
    GenOpt.FilteredSumGenerator,
}
const ScalarSet =
    Union{MOI.Utilities.ScalarLinearSet{Float64},MOI.Interval{Float64}}
const VectorSet =
    Union{MOI.Utilities.VectorLinearSet,MOI.HyperRectangle{Float64}}

mutable struct Model <: MOI.ModelLike
    sense::MOI.OptimizationSense
    objective::Union{Nothing,ScalarFunction}
    constraints::Vector{
        Tuple{MOI.AbstractFunction,MOI.AbstractSet,UnitRange{Int}},
    }
    nrows::Int
end

Model() = Model(MOI.FEASIBILITY_SENSE, nothing, [], 0)
function MOI.Nonlinear.model(::Mode)
    return MOI.Nonlinear.ModelWithQuad(MOI.Nonlinear.ModelWithOracles(Model()))
end

function MOI.empty!(m::Model)
    m.sense = MOI.FEASIBILITY_SENSE
    m.objective = nothing
    empty!(m.constraints)
    m.nrows = 0
    return
end

MOI.supports_incremental_interface(::Model) = true
function MOI.is_empty(m::Model)
    return isempty(m.constraints) &&
           isnothing(m.objective) &&
           m.sense == MOI.FEASIBILITY_SENSE
end
MOI.supports(::Model, ::MOI.ObjectiveSense) = true
MOI.get(m::Model, ::MOI.ObjectiveSense) = m.sense
function MOI.set(m::Model, ::MOI.ObjectiveSense, sense)
    m.sense = sense
    return
end
MOI.supports(::Model, ::MOI.ObjectiveFunction{<:ScalarFunction}) = true
MOI.get(m::Model, ::MOI.ObjectiveFunctionType) = typeof(m.objective)
MOI.get(m::Model, ::MOI.ObjectiveFunction{F}) where {F} = m.objective::F
function MOI.Nonlinear.set_objective(
    m::Model,
    obj::Union{Nothing,ScalarFunction},
)
    m.objective = obj
    return
end
function MOI.set(
    m::Model,
    ::MOI.ObjectiveFunction{F},
    f::F,
) where {F<:ScalarFunction}
    MOI.Nonlinear.set_objective(m, f)
    return
end

const OPERATORS = filter(
    op -> isdefined(MOI.Nonlinear, op),
    union(
        MOI.Nonlinear.DEFAULT_UNIVARIATE_OPERATORS,
        MOI.Nonlinear.DEFAULT_MULTIVARIATE_OPERATORS,
        [:<, :<=, :(==), :>=, :>],
    ),
)
MOI.get(::Model, ::MOI.ListOfSupportedNonlinearOperators) = copy(OPERATORS)

function MOI.supports_constraint(
    ::Model,
    ::Type{<:ScalarFunction},
    ::Type{<:ScalarSet},
)
    return true
end
function MOI.supports_constraint(
    ::Model,
    ::Type{<:GenOpt.FunctionGenerator},
    ::Type{<:VectorSet},
)
    return true
end

function MOI.add_constraint(
    m::Model,
    f::F,
    s::S,
) where {
    F<:Union{ScalarFunction,GenOpt.FunctionGenerator},
    S<:Union{ScalarSet,VectorSet},
}
    if !MOI.supports_constraint(m, F, S)
        throw(MOI.UnsupportedConstraint{F,S}())
    elseif MOI.output_dimension(f) != MOI.dimension(s)
        throw(
            DimensionMismatch("generator and constraint set dimensions differ"),
        )
    end
    rows = (m.nrows+1):(m.nrows+MOI.dimension(s))
    push!(m.constraints, (f, s, rows))
    m.nrows += length(rows)
    return MOI.ConstraintIndex{F,S}(length(m.constraints))
end

function MOI.is_valid(m::Model, c::MOI.ConstraintIndex{F,S}) where {F,S}
    return checkbounds(Bool, m.constraints, c.value) &&
           m.constraints[c.value][1] isa F &&
           m.constraints[c.value][2] isa S
end
function MOI.get(m::Model, ::MOI.ListOfConstraintTypesPresent)
    return unique(
        Tuple{Type,Type}[(typeof(f), typeof(s)) for (f, s, _) in m.constraints],
    )
end
function MOI.get(m::Model, ::MOI.ListOfConstraintIndices{F,S}) where {F,S}
    return [
        MOI.ConstraintIndex{F,S}(i) for
        (i, (f, s, _)) in enumerate(m.constraints) if f isa F && s isa S
    ]
end
function MOI.get(m::Model, ::MOI.NumberOfConstraints{F,S}) where {F,S}
    return count(c -> c[1] isa F && c[2] isa S, m.constraints)
end
function MOI.get(m::Model, ::MOI.ConstraintFunction, c::MOI.ConstraintIndex)
    MOI.throw_if_not_valid(m, c)
    return m.constraints[c.value][1]
end
function MOI.get(m::Model, ::MOI.ConstraintSet, c::MOI.ConstraintIndex)
    MOI.throw_if_not_valid(m, c)
    return m.constraints[c.value][2]
end
function MOI.Utilities.rows(m::Model, c::MOI.ConstraintIndex{F}) where {F}
    MOI.throw_if_not_valid(m, c)
    rows = m.constraints[c.value][3]
    return F <: MOI.AbstractVectorFunction ? rows : only(rows)
end
function MOI.Utilities.constraint_bounds(m::Model)
    lower, upper = zeros(m.nrows), zeros(m.nrows)
    for (_, s, rows) in m.constraints
        if s isa MOI.HyperRectangle
            lower[rows], upper[rows] = s.lower, s.upper
        elseif s isa MOI.AbstractScalarSet
            interval = convert(MOI.Interval{Float64}, s)
            lower[only(rows)], upper[only(rows)] =
                interval.lower, interval.upper
        elseif s isa MOI.Nonnegatives
            upper[rows] .= Inf
        elseif s isa MOI.Nonpositives
            lower[rows] .= -Inf
        end
    end
    return MOI.Utilities.Hyperrectangle(lower, upper)
end
MOI.Nonlinear.constraint_dual_starts(m::Model) = fill(nothing, m.nrows)
