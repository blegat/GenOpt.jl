# Copyright (c) 2024: Benoît Legat and contributors
#
# Use of this source code is governed by an MIT-style license that can be found
# in the LICENSE.md file or at https://opensource.org/licenses/MIT.

module GenOptExaModelsExt

import ExaModels
import GenOpt
import MathOptInterface as MOI

# The triggers of this extension are a strict superset of the ones of
# `ExaModelsMOI` so `ExaModelsMOI` is precompiled and loaded before this one,
# see https://github.com/JuliaLang/julia/pull/56368 and
# https://github.com/JuliaLang/julia/pull/49891
const ExaModelsMOI = Base.get_extension(ExaModels, :ExaModelsMOI)

# Objective

function MOI.supports(
    ::ExaModelsMOI.Optimizer,
    ::MOI.ObjectiveFunction{<:GenOpt.PolynomialFunction},
)
    return true
end

function MOI.set(
    model::ExaModelsMOI.Optimizer,
    ::MOI.ObjectiveFunction{F},
    f::F,
) where {F<:GenOpt.PolynomialFunction}
    # Unwrap the degree tag, keeping generator templates and iterator data.
    return MOI.set(
        model,
        MOI.ObjectiveFunction{MOI.ScalarNonlinearFunction}(),
        f.func,
    )
end

function ExaModelsMOI.update_bin!(
    bins::Vector{ExaModelsMOI.Bin},
    fn::ExaModelsMOI.AbstractBin,
    f::GenOpt.PolynomialFunction,
)
    return ExaModelsMOI.update_bin!(bins, fn, f.func)
end

function MOI.supports(
    ::ExaModelsMOI.Optimizer,
    ::MOI.ObjectiveFunction{<:GenOpt.SumGenerator},
)
    return true
end

function MOI.set(
    model::ExaModelsMOI.Optimizer,
    ::MOI.ObjectiveFunction{F},
    f::F,
) where {F<:GenOpt.SumGenerator}
    empty!(model.objs)
    ExaModelsMOI.update_bin!(model.objs, ExaModelsMOI.ObjectiveBin(), f)
    return
end

# This is also called for each `GenOpt.SumGenerator` of a `+` in the objective
function ExaModelsMOI.update_bin!(
    bins::Vector{ExaModelsMOI.Bin},
    ::ExaModelsMOI.ObjectiveBin,
    f::GenOpt.SumGenerator,
)
    lengths = map(GenOpt._arity, f.iterators)
    if length(lengths) == 1 && lengths[] == 1
        bin = ExaModelsMOI.Bin(
            exagen(f.func, nothing),
            only.(f.iterators[].values),
        )
    else
        bin = ExaModelsMOI.Bin(
            exagen(f.func, _offsets(lengths)),
            _data(f.iterators),
        )
    end
    push!(bins, bin)
    return bins
end

# Constraints

const _Sets = Union{MOI.Zeros,MOI.Nonnegatives,MOI.Nonpositives}

function MOI.supports_constraint(
    ::ExaModelsMOI.Optimizer{T},
    ::Type{<:GenOpt.FunctionGenerator},
    ::Type{MOI.HyperRectangle{T}},
) where {T}
    return true
end

function MOI.supports_constraint(
    ::ExaModelsMOI.Optimizer,
    ::Type{<:GenOpt.FunctionGenerator},
    ::Type{<:_Sets},
)
    return true
end

_scalar_bounds(::MOI.Zeros, ::Type{T}) where {T} = (zero(T), zero(T))
_scalar_bounds(::MOI.Nonnegatives, ::Type{T}) where {T} = (zero(T), typemax(T))
_scalar_bounds(::MOI.Nonpositives, ::Type{T}) where {T} = (typemin(T), zero(T))

# MOI vector sets provide one lower and upper bound per generated row.
function _bounds(s::_Sets, ::Type{T}) where {T}
    l, u = _scalar_bounds(s, T)
    return fill(l, MOI.dimension(s)), fill(u, MOI.dimension(s))
end

_bounds(s::MOI.HyperRectangle, _) = s.lower, s.upper

function MOI.add_constraint(
    model::ExaModelsMOI.Optimizer{T},
    f::GenOpt.FunctionGenerator,
    s::Union{_Sets,MOI.HyperRectangle{T}},
) where {T}
    row = length(model.lcon) + 1
    l, u = _bounds(s, T)
    if MOI.output_dimension(f) != length(l)
        throw(
            DimensionMismatch("generator and constraint set dimensions differ"),
        )
    end
    ci = MOI.ConstraintIndex{typeof(f),typeof(s)}(row)
    if isempty(l)
        return ci
    end
    lengths = map(GenOpt._arity, f.iterators)
    offsets = _offsets(lengths)
    outer_data = _data(f.iterators)
    # Nothing is added to `model` until every term is lowered, so an
    # unsupported term leaves it unchanged.
    bins = ExaModelsMOI.Bin[]
    add_sum =
        (sum, coefficient) -> _add_sum!(
            bins,
            sum,
            coefficient,
            f.iterators,
            outer_data,
            offsets,
            row,
        )
    expr = _constraint_expression(f.func, offsets, add_sum, 1)
    if !(expr isa Number && iszero(expr))
        _push_rows!(
            bins,
            expr,
            ((d..., row + i - 1) for (i, d) in enumerate(outer_data)),
            sum(lengths),
        )
    end
    append!(model.cons, bins)
    append!(model.lcon, l)
    append!(model.ucon, u)
    return ci
end

# Each sum that is a linear term of the constraint becomes its own
# indexed augmentation, scaled by the product of the constant factors and
# signs on its path.
function _constraint_expression(
    f::MOI.ScalarNonlinearFunction,
    offsets,
    add_sum,
    coefficient,
)
    if f.head == :+ || f.head == :-
        args = map(enumerate(f.args)) do (i, arg)
            negated = f.head == :- && (i > 1 || length(f.args) == 1)
            c = negated ? -coefficient : coefficient
            return _constraint_expression(arg, offsets, add_sum, c)
        end
        return getfield(MOI.Nonlinear, f.head)(args...)
    end
    if f.head == :* && count(arg -> !(arg isa Number), f.args) == 1
        factor = prod(arg for arg in f.args if arg isa Number)
        term = only(arg for arg in f.args if !(arg isa Number))
        expr =
            _constraint_expression(term, offsets, add_sum, factor * coefficient)
        return factor * expr
    end
    return exagen(f, offsets)
end

function _constraint_expression(
    f::GenOpt.PolynomialFunction,
    offsets,
    add_sum,
    coefficient,
)
    return _constraint_expression(f.func, offsets, add_sum, coefficient)
end

function _constraint_expression(
    f::Union{GenOpt.SumGenerator,GenOpt.FilteredSumGenerator},
    _,
    add_sum,
    coefficient,
)
    add_sum(f, coefficient)
    return 0
end

_constraint_expression(f, offsets, _, _) = exagen(f, offsets)

function _push_rows!(bins, expr, rows, width)
    data = collect(rows)
    if !isempty(data)
        index = ExaModels.DataIndexed(ExaModels.DataSource(), width + 1)
        push!(bins, ExaModelsMOI.Bin(index => expr, data))
    end
    return
end

function _filter_column(value::GenOpt.IteratorValues, iterators, offsets)
    source = value.iterators[value.index.value]
    position = findfirst(it -> it.identity === source.identity, iterators)
    if position === nothing
        return nothing
    end
    # Mapping only appends columns, so the column recorded in `value` exists
    # unless the generator holds an older, narrower copy of the iterator.
    @assert value.value_index <= GenOpt._arity(iterators[position])
    return offsets[position] + value.value_index
end

function _add_sum!(
    bins,
    f,
    coefficient,
    outer_iters,
    outer_data,
    outer_offsets,
    row,
)
    if any(it -> isempty(it.values), f.iterators)
        return
    end
    lengths = map(GenOpt._arity, f.iterators)
    offsets = _offsets(lengths)
    data = _data(f.iterators)
    rows =
        _sum_rows(f, data, offsets, outer_iters, outer_data, outer_offsets, row)
    expr = exagen(f.func, offsets)
    _push_rows!(
        bins,
        isone(coefficient) ? expr : coefficient * expr,
        rows,
        sum(lengths),
    )
    return
end

# Without a filter, every row gets every term of the sum.
function _sum_rows(::GenOpt.SumGenerator, data, _, _, outer_data, _, row)
    return ((d..., row + i - 1) for i in eachindex(outer_data) for d in data)
end

# The equality selects inner terms by key. Build a lookup once so this is a
# join of the iterator data instead of a scan of all terms for every row.
function _sum_rows(
    f::GenOpt.FilteredSumGenerator,
    data,
    offsets,
    outer_iters,
    outer_data,
    outer_offsets,
    row,
)
    filter = f.filter
    if filter.head != :(==) ||
       length(filter.args) != 2 ||
       !all(arg -> arg isa GenOpt.IteratorValues, filter.args)
        throw(
            ArgumentError(
                "ExaModels requires an equality between inner and outer iterator values in an additive filtered sum",
            ),
        )
    end
    lhs, rhs = filter.args
    inner = _filter_column(lhs, f.iterators, offsets)
    outer = _filter_column(rhs, outer_iters, outer_offsets)
    if inner === nothing || outer === nothing
        inner = _filter_column(rhs, f.iterators, offsets)
        outer = _filter_column(lhs, outer_iters, outer_offsets)
    end
    if inner === nothing || outer === nothing
        throw(
            ArgumentError(
                "ExaModels requires an equality between inner and outer iterator values in an additive filtered sum",
            ),
        )
    end
    by_key = Dict{Any,Vector{eltype(data)}}()
    for d in data
        key = _filter_key(d[inner])
        push!(get!(Vector{eltype(data)}, by_key, key), d)
    end
    empty_terms = eltype(data)[]
    return (
        (d..., row + i - 1) for (i, outer_values) in enumerate(outer_data) for
        d in get(by_key, _filter_key(outer_values[outer]), empty_terms) if
        (d[inner] == outer_values[outer]) === true
    )
end

_filter_key(x) = x
_filter_key(x::Number) = iszero(x) ? 0 : x

function exagen(::Union{GenOpt.SumGenerator,GenOpt.FilteredSumGenerator}, _)
    return throw(
        ArgumentError(
            "ExaModels supports sums in constraints only as additive terms",
        ),
    )
end

# Convert GenOpt expression trees to ExaModels format

_offsets(lengths) = [0; cumsum(lengths)[1:(end-1)]]

function _data(iterators)
    values = ntuple(i -> iterators[i].values, length(iterators))
    return vec(map(Base.Iterators.ProductIterator(values)) do I
        return reduce((i, j) -> tuple(i..., j...), I)
    end)
end

exagen(α::Number, _) = α
exagen(f::GenOpt.PolynomialFunction, offsets) = exagen(f.func, offsets)

function ExaModelsMOI._exafy(
    f::GenOpt.PolynomialFunction,
    data::Tuple,
    var_to_data,
)
    return ExaModelsMOI._exafy(f.func, data, var_to_data)
end

function exagen(f::MOI.ScalarNonlinearFunction, offsets)
    if f.head != :getindex
        # This assumes that we support only the default functions in
        # `MOI.Nonlinear`, like `ExaModelsMOI._exafy`
        op = getfield(MOI.Nonlinear, f.head)
        return op((exagen(e, offsets) for e in f.args)...)
    end
    v = f.args[1]
    if v isa GenOpt.ContiguousArrayOfVariables
        # `ExaModelsMOI` uses the MOI variable index as ExaModels index
        idx = exagen(f.args[2], offsets)
        if !iszero(v.offset)
            idx = v.offset + idx
        end
        cp = cumprod(v.size)
        for i in 3:length(f.args)
            idx += cp[i-2] * (exagen(f.args[i], offsets) - 1)
        end
        return ExaModels.Var(idx)
    elseif v isa GenOpt.IteratorIndex
        @assert length(f.args) == 2
        @assert f.args[2] isa Integer
        if isnothing(offsets)
            @assert isone(f.args[2])
            return ExaModels.DataSource()
        end
        return ExaModels.DataIndexed(
            ExaModels.DataSource(),
            offsets[v.value] + f.args[2],
        )
    end
    return error(
        "Unexpected the first operand of `getindex` to be of type " *
        "`$(typeof(v))`",
    )
end

end # module
