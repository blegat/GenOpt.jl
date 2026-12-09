# Copyright (c) 2024: Benoît Legat and contributors
#
# Use of this source code is governed by an MIT-style license that can be found
# in the LICENSE.md file or at https://opensource.org/licenses/MIT.

# TODO move to a package extension depending on JuMP
import JuMP

include("operators.jl")

"""
    struct IteratorInExpr
        iterators::Iterators
        index::IteratorIndex
    end

Iterator `iterators[index.value]`.
"""
struct IteratorInExpr
    iterators::Iterators
    index::IteratorIndex
end

Base.copy(it::IteratorInExpr) = it

JuMP._is_real(::Union{IteratorInExpr,IteratorIndex}) = true
JuMP.moi_function(i::Union{IteratorInExpr,IteratorIndex}) = i

# Since JuMP v1.32, the fallback of the two-argument `JuMP.moi_function` calls
# `JuMP.check_belongs_to_model` which is not defined for these types and which
# iterates over the elements for an `AbstractArray`. So we define the
# two-argument method for the types used in the templates.
function JuMP.moi_function(
    ::JuMP.GenericModel,
    i::Union{IteratorInExpr,IteratorIndex},
)
    return i
end
JuMP.jump_function(_, i::Union{IteratorInExpr,IteratorIndex}) = i

"""
    abstract type AbstractJuMPArray{T,N} <: AbstractArray{T,N} end

Equivalent of `JuMP.AbstractJuMPScalar` for arrays: an array of JuMP
expressions that should be kept as a single array instead of being treated
element by element. Packages such as ArrayDiff define array operations on it.
"""
abstract type AbstractJuMPArray{T,N} <: AbstractArray{T,N} end

const AbstractJuMPVector{T} = AbstractJuMPArray{T,1}

const AbstractJuMPMatrix{T} = AbstractJuMPArray{T,2}

struct ArrayOfVariables{
    T,
    N,
    V<:JuMP.AbstractVariableRef,
    M<:JuMP.AbstractModel,
} <: AbstractJuMPArray{V,N}
    model::M
    offset::Int64
    size::NTuple{N,Int64}
end

function ArrayOfVariables{T,N}(
    model::M,
    offset::Int64,
    size::NTuple{N,Int64},
) where {T,N,M<:JuMP.AbstractModel}
    T == JuMP.value_type(M) ||
        throw(ArgumentError("Array coefficient type must match its model"))
    V = JuMP.variable_ref_type(M)
    return ArrayOfVariables{T,N,V,M}(model, offset, size)
end

function ArrayOfVariables(
    model::JuMP.AbstractModel,
    offset::Int64,
    size::NTuple{N,Int64},
) where {N}
    return ArrayOfVariables{JuMP.value_type(typeof(model)),N}(
        model,
        offset,
        size,
    )
end

Base.size(array::ArrayOfVariables) = array.size

function JuMP.variable_ref_type(::Type{<:ArrayOfVariables{T,N,V}}) where {T,N,V}
    return V
end

function Base.reshape(array::ArrayOfVariables{T}, size::Dims) where {T}
    if prod(size) != length(array)
        throw(
            DimensionMismatch(
                "Cannot reshape an array of $(length(array)) variables " *
                "into size $size",
            ),
        )
    end
    return ArrayOfVariables{T,length(size)}(array.model, array.offset, size)
end
# Restricting to integers lets `Base` handle other indices, e.g.,
# `CartesianIndex` which JuMP uses when iterating in `check_belongs_to_model`
function Base.getindex(A::ArrayOfVariables{T,N,V}, I::Integer...) where {T,N,V}
    index =
        A.offset + Base._to_linear_index(Base.CartesianIndices(A.size), I...)
    return V(A.model, MOI.VariableIndex(index))
end

function JuMP.check_belongs_to_model(
    array::ArrayOfVariables,
    model::JuMP.AbstractModel,
)
    if array.model !== model && !isempty(array)
        throw(JuMP.VariableNotOwned(first(array)))
    end
    return
end

_check_belongs_to_model(::Any, ::JuMP.AbstractModel) = nothing

function _check_belongs_to_model(
    expr::Union{JuMP.AbstractJuMPScalar,ArrayOfVariables},
    model::JuMP.AbstractModel,
)
    return JuMP.check_belongs_to_model(expr, model)
end

function _check_belongs_to_model(
    expr::JuMP.GenericNonlinearExpr,
    model::JuMP.AbstractModel,
)
    for arg in expr.args
        _check_belongs_to_model(arg, model)
    end
    return
end

JuMP._is_real(::ArrayOfVariables) = true
function JuMP.moi_function(array::ArrayOfVariables)
    return ContiguousArrayOfVariables(array.offset, array.size)
end

function JuMP.moi_function(model::JuMP.GenericModel, array::ArrayOfVariables)
    JuMP.check_belongs_to_model(array, model)
    return JuMP.moi_function(array)
end
function JuMP.jump_function(
    model::JuMP.AbstractModel,
    array::ContiguousArrayOfVariables{N},
) where {N}
    T = JuMP.value_type(typeof(model))
    return ArrayOfVariables{T,N}(model, array.offset, array.size)
end

function Base.convert(
    ::Type{ArrayOfVariables{T,N}},
    array::Array{V,N},
) where {T,N,V<:JuMP.AbstractVariableRef}
    model = JuMP.owner_model(array[1])
    offset = JuMP.index(array[1]).value - 1
    for i in eachindex(array)
        @assert JuMP.owner_model(array[i]) === model
        @assert JuMP.index(array[i]).value == offset + i
    end
    return ArrayOfVariables{T,N}(model, offset, size(array))
end

function to_generator(array::Array{V,N}) where {V<:JuMP.AbstractVariableRef,N}
    T = JuMP.value_type(V)
    return convert(ArrayOfVariables{T,N}, array)
end

# Allows `@variable(model, x[1:m, 1:n], container = ArrayOfVariables)`.
function JuMP.Containers.container(
    f::Function,
    indices::JuMP.Containers.VectorizedProductIterator{
        NTuple{N,Base.OneTo{Int}},
    },
    ::Type{ArrayOfVariables},
) where {N}
    return to_generator(JuMP.Containers.container(f, indices, Array))
end

struct ExprGenerator{E,V<:JuMP.AbstractVariableRef} <:
       AbstractVector{JuMP.GenericNonlinearExpr{V}}
    expr::ExprTemplate{E,V}
end

function JuMP.moi_function_type(::Type{ExprGenerator{E,V}}) where {E,V}
    return FunctionGenerator{JuMP.moi_function_type(E)}
end

function JuMP.moi_function(f::ExprGenerator{E}) where {E}
    return FunctionGenerator{JuMP.moi_function_type(E)}(
        JuMP.moi_function(f.expr.expr),
        _materialize!(f.expr.iterators),
    )
end

# Since JuMP v1.32, without this method, the method for
# `AbstractVector{<:JuMP.GenericNonlinearExpr}` would be called and the
# generator would be expanded into a `MOI.VectorNonlinearFunction`.
function JuMP.moi_function(
    model::JuMP.GenericModel,
    f::ExprGenerator{E},
) where {E}
    return FunctionGenerator{JuMP.moi_function_type(E)}(
        JuMP.moi_function(model, f.expr.expr),
        _materialize!(f.expr.iterators),
    )
end

function JuMP.jump_function_type(model, ::Type{FunctionGenerator{F}}) where {F}
    return ExprGenerator{
        JuMP.jump_function_type(model, F),
        JuMP.variable_ref_type(model),
    }
end

# `ExprGenerator` is an `AbstractVector` of expressions but not a `Vector`, so it does not
# match `JuMP.num_constraints(::GenericModel, ::Type{<:Union{AbstractJuMPScalar,
# Vector{<:AbstractJuMPScalar}}}, ::Type{<:MOI.AbstractSet})`, which `show(model)` calls for
# every type of `list_of_constraint_types`.
function JuMP.num_constraints(
    model::JuMP.AbstractModel,
    ::Type{F},
    ::Type{S},
) where {F<:ExprGenerator,S<:MOI.AbstractSet}
    f_type = JuMP.moi_function_type(F)
    return MOI.get(model, MOI.NumberOfConstraints{f_type,S}())
end

function JuMP.all_constraints(
    model::JuMP.AbstractModel,
    ::Type{F},
    ::Type{S},
) where {F<:ExprGenerator,S<:MOI.AbstractVectorSet}
    f_type = JuMP.moi_function_type(F)
    C = JuMP.ConstraintRef{typeof(model),MOI.ConstraintIndex{f_type,S}}
    indices = MOI.get(model, MOI.ListOfConstraintIndices{f_type,S}())
    return C[JuMP.constraint_ref_with_index(model, idx) for idx in indices]
end

function JuMP.jump_function(model, f::FunctionGenerator{F}) where {F}
    return ExprGenerator(
        ExprTemplate{JuMP.jump_function_type(model, F)}(
            JuMP.jump_function(model, f.func),
            f.iterators,
        ),
    )
end

_size(expr::ExprGenerator) = length.(expr.expr.iterators)

"""
    _ind2sub(size::Vector{Int}, i::Integer)

Subscripts of the `i`th entry of an array of size `size`, in column-major
order like `CartesianIndices`. `Base` only provides this for a *tuple* of
dimensions; `size` is a vector here since the number of iterators is not
known at compile time.
"""
function _ind2sub(size::Vector{Int}, i::Integer)
    sub = similar(size)
    rest = i - 1
    for k in eachindex(size)
        rest, j = divrem(rest, size[k])
        sub[k] = j + 1
    end
    return sub
end

index_iterators(func, _) = func

function index_iterators(index::IteratorIndex, values)
    return values[index.value]
end

function index_iterators(func::JuMP.GenericNonlinearExpr, values)
    args = map(Base.Fix2(index_iterators, values), func.args)
    if any(JuMP._has_variable_ref_type, args)
        return JuMP.GenericNonlinearExpr(func.head, args...)
    elseif func.head == :getindex
        # `JuMP.jump_function` converts every number to `Float64` when it
        # converts a `MOI` function back, so the indices need to be converted
        # back to `Int` here, indexing with a `Real` being deprecated.
        return getindex(args[1], Int[i for i in args[2:end]]...)
    else
        registry = MOI.Nonlinear.OperatorRegistry()
        if length(func.args) == 1
            MOI.Nonlinear.eval_univariate_function(registry, func.head, args[])
        else
            MOI.Nonlinear.eval_multivariate_function(registry, func.head, args)
        end
    end
end

function Base.getindex(expr::ExprGenerator, i::Integer)
    @boundscheck checkbounds(expr, i)
    its = expr.expr.iterators
    sub = _ind2sub(_size(expr), i)
    values = [its[k].values[sub[k]] for k in eachindex(its)]
    return index_iterators(expr.expr.expr, values)
end

Base.size(expr::ExprGenerator) = (prod(_size(expr)),)

"""
    ConstraintGroup

A group of indexed constraints represented by one JuMP vector constraint.
After `using GenOpt`, pass `container = ConstraintGroup` to `@constraint`.
The result holds the constraint reference and the iterators over its indices.
"""
struct ConstraintGroup
    constraint::Any
    iterators::Any
end

function JuMP.Containers.container(
    f::Function,
    indices::JuMP.Containers.VectorizedProductIterator,
    ::Type{ConstraintGroup},
)
    its = iterators(indices.prod.iterators)
    return ConstraintGroup(f(its...), its)
end

function JuMP.build_constraint(
    error_fn::Function,
    func::ExprTemplate,
    set::MOI.Utilities.ScalarLinearSet,
)
    new_func = ExprGenerator(func - MOI.constant(set))
    S = MOI.Utilities.vector_set_type(typeof(set))
    vector_set = S(length(new_func))
    return JuMP.build_constraint(error_fn, new_func, vector_set)
end

# Interval constraint `lb[i] <= f(i) <= ub[i]` under `container`: the bounds `lb`/`ub` are
# looked up at the iterator `i` (so they are `IteratorValues`, or a plain number if constant).
function JuMP.build_constraint(
    error_fn::Function,
    func::ExprTemplate,
    lb::Union{IteratorValues,Real},
    ub::Union{IteratorValues,Real},
)
    return _build_interval(error_fn, func, lb, ub)
end

# Disambiguate with `JuMP.build_constraint(::Function, ::JuMP.AbstractJuMPScalar, ::Real,
# ::Real)` when both bounds are constant, e.g. `1 <= f(i) <= 2`. The generic JuMP method
# would build a scalar `MOI.Interval` constraint, losing the generator structure.
function JuMP.build_constraint(
    error_fn::Function,
    func::ExprTemplate,
    lb::Real,
    ub::Real,
)
    return _build_interval(error_fn, func, lb, ub)
end

function _build_interval(error_fn::Function, func::ExprTemplate, lb, ub)
    new_func = ExprGenerator(func)
    n = length(new_func)
    set = MOI.HyperRectangle(_bound_values(lb, n), _bound_values(ub, n))
    return JuMP.build_constraint(error_fn, new_func, set)
end

# Materialize a (possibly iterator-dependent) constraint bound into a length-`n` vector.
function _bound_values(v::IteratorValues, n)
    return [t[v.value_index] for t in v.iterators[v.index.value].values]
end
_bound_values(x::Real, n) = fill(float(x), n)

struct IteratedConstraint{
    E,
    V<:JuMP.AbstractVariableRef,
    S<:MOI.AbstractVectorSet,
} <: JuMP.AbstractConstraint
    func::ExprGenerator{E,V}
    set::S
end

JuMP.shape(::IteratedConstraint) = JuMP.VectorShape()

JuMP.reshape_vector(f::ExprGenerator, ::JuMP.VectorShape) = f

function JuMP.check_belongs_to_model(
    con::IteratedConstraint,
    model::JuMP.AbstractModel,
)
    return JuMP.check_belongs_to_model(con.func.expr, model)
end

function JuMP.build_constraint(
    ::Function,
    expr::ExprGenerator,
    set::MOI.AbstractVectorSet,
)
    return IteratedConstraint(expr, set)
end

function JuMP.constraint_object(
    con_ref::JuMP.ConstraintRef{
        <:JuMP.AbstractModel,
        MOI.ConstraintIndex{FuncType,SetType},
    },
) where {FuncType<:FunctionGenerator,SetType<:MOI.AbstractVectorSet}
    model = con_ref.model
    f = MOI.get(model, MOI.ConstraintFunction(), con_ref)::FuncType
    s = MOI.get(model, MOI.ConstraintSet(), con_ref)::SetType
    return IteratedConstraint(JuMP.jump_function(model, f), s)
end

include("print.jl")
