# Copyright (c) 2024: Benoît Legat and contributors
#
# Use of this source code is governed by an MIT-style license that can be found
# in the LICENSE.md file or at https://opensource.org/licenses/MIT.

const Sum = Union{GenOpt.SumGenerator,GenOpt.FilteredSumGenerator}
const Coordinate = Tuple{Int,Int}

# Construct a type-stable scalar function of local variables and passive data.
# Each slot is reused in every instance of the template.
struct Node{F}
    f::F
    variables::BitSet
    curvature::Set{Coordinate}
end
Node(f, vars = BitSet()) = Node(f, vars, Set{Coordinate}())

struct Layout
    columns::Vector{Vector{Int}}
    parameters::Vector{Vector}
end

function _variable!(layout, columns)
    slot = findfirst(==(columns), layout.columns)
    if slot === nothing
        push!(layout.columns, columns)
        slot = length(layout.columns)
    end
    return _variable_node(slot)
end

function _variable_node(slot::Int)
    return Node((x, p) -> x[slot], BitSet(slot:slot))
end

_node!(layout, x::Number, data, config) = Node((z, p) -> x)
function _node!(layout, v::MOI.VariableIndex, data, config)
    return _variable!(layout, fill(config.columns[v], length(data)))
end
function _node!(
    layout,
    f::Union{MOI.ScalarAffineFunction,MOI.ScalarQuadraticFunction},
    data,
    config,
)
    return _node!(layout, convert(MOI.ScalarNonlinearFunction, f), data, config)
end
function _node!(layout, f::GenOpt.PolynomialFunction, data, config)
    return _node!(layout, f.func, data, config)
end

# Evaluate passive index arithmetic at setup. A tuple is one iterator's row.
_index_value(x, data) = x
_index_value(i::GenOpt.IteratorIndex, data) = data[i.value]
function _index_value(f::MOI.ScalarNonlinearFunction, data)
    args = map(a -> _index_value(a, data), f.args)
    if f.head == :getindex
        return getindex(first(args), map(GenOpt._to_index, args[2:end])...)
    end
    return _operator(f.head)(args...)
end

function _operator(head)
    if !(head in OPERATORS)
        throw(MOI.UnsupportedNonlinearOperator(head))
    elseif head == :ifelse
        return (c, a, b) -> ifelse(Bool(c), a, b)
    end
    return getfield(MOI.Nonlinear, head)
end

function _node!(layout, f::MOI.ScalarNonlinearFunction, data, config)
    if f.head == :getindex
        values = map(d -> _index_value(f, d), data)
        if first(values) isa MOI.VariableIndex
            return _variable!(layout, Int[config.columns[v] for v in values])
        end
        # DI preparations require the same context type across rows, even
        # when the iterator supplies different numeric types.
        if !isconcretetype(eltype(values))
            T = mapreduce(typeof, promote_type, values)
            values = convert(Vector{T}, values)
        end
        push!(layout.parameters, values)
        slot = length(layout.parameters)
        return Node((x, p) -> p[slot])
    end
    nodes = map(a -> _node!(layout, a, data, config), f.args)
    op = _operator(f.head)
    fs = Tuple(n.f for n in nodes)
    expr = (x, p) -> op(map(fun -> fun(x, p), fs)...)
    if !config.second_order
        return Node(expr)
    end
    vars, curvature = BitSet(), Set{Coordinate}()
    for n in nodes
        union!(vars, n.variables)
        union!(curvature, n.curvature)
    end
    if f.head == :*
        seen = BitSet()
        for n in nodes
            for i in seen, j in n.variables
                push!(curvature, (max(i, j), min(i, j)))
            end
            union!(seen, n.variables)
        end
    elseif !(
        f.head in (:+, :-) || (f.head == :/ && isempty(last(nodes).variables))
    )
        for i in vars, j in vars
            if i >= j
                push!(curvature, (i, j))
            end
        end
    end
    return Node(expr, vars, curvature)
end

# One group may contribute several terms to the same output row. Row zero
# denotes the objective. Store sparse destinations once for all callbacks.
mutable struct Kernel{F,P}
    f::F
    params::Vector{P}
    rows::Vector{Int}
    columns::Matrix{Int}
    curvature::Vector{Coordinate}
    jac_slots::Matrix{Int}
    hess_slots::Matrix{Int}
    x::Vector{Float64}
    gradient::Vector{Float64}
    hessian::Matrix{Float64}
    gradient_prep::Any
    hessian_prep::Any
end

function _kernel(expr, data, rows, config)
    layout = Layout([], [])
    node = _node!(layout, expr, data, config)
    params =
        isempty(layout.parameters) ? fill((), length(rows)) :
        collect(zip(layout.parameters...))
    n = length(layout.columns)
    cols = zeros(Int, n, length(rows))
    for (i, col) in enumerate(layout.columns)
        cols[i, :] .= col
    end
    return Kernel(
        node.f,
        params,
        rows,
        cols,
        sort!(collect(node.curvature)),
        zeros(Int, 0, 0),
        zeros(Int, 0, 0),
        zeros(n),
        zeros(n),
        zeros(0, 0),
        nothing,
        nothing,
    )
end

function _data(iterators)
    return vec(collect(Iterators.product((it.values for it in iterators)...)))
end
_contains_sum(f) = false
_contains_sum(f::Sum) = true
_contains_sum(f::GenOpt.PolynomialFunction) = _contains_sum(f.func)
_contains_sum(f::MOI.ScalarNonlinearFunction) = any(_contains_sum, f.args)

function _matching_terms(f::GenOpt.SumGenerator, data, outer, outer_data)
    return ((i, j) for j in eachindex(outer_data) for i in eachindex(data))
end
function _matching_terms(
    f::GenOpt.FilteredSumGenerator,
    data,
    outer,
    outer_data,
)
    fields = GenOpt._join_fields(f, outer)
    if fields !== nothing
        (i, j), (k, l) = fields
        return GenOpt._equality_join(
            data,
            outer_data,
            d -> d[i][j],
            d -> d[k][l],
        )
    end
    filter = GenOpt._bind_filter(f.filter, f.iterators, outer)
    return (
        (i, j) for j in eachindex(outer_data) for i in eachindex(data) if
        GenOpt._expand_filter(filter, data[i], f.iterators, outer_data[j])
    )
end

function _kernels!(out, f, iterators, data, rows, config, scale = 1)
    if isempty(rows)
        return
    elseif f isa GenOpt.PolynomialFunction
        _kernels!(out, f.func, iterators, data, rows, config, scale)
    elseif f isa Sum
        inner_data = _data(f.iterators)
        indices, destinations = Int[], Int[]
        for (i, j) in _matching_terms(f, inner_data, iterators, data)
            push!(indices, i)
            push!(destinations, rows[j])
        end
        _kernels!(
            out,
            f.func,
            f.iterators,
            inner_data[indices],
            destinations,
            config,
            scale,
        )
    elseif _contains_sum(f)
        if f.head in (:+, :-)
            for (i, a) in enumerate(f.args)
                negative = f.head == :- && (i > 1 || length(f.args) == 1)
                _kernels!(
                    out,
                    a,
                    iterators,
                    data,
                    rows,
                    config,
                    negative ? -scale : scale,
                )
            end
        elseif f.head == :* && count(a -> !(a isa Number), f.args) == 1
            arg = only(a for a in f.args if !(a isa Number))
            factor = prod(a for a in f.args if a isa Number; init = scale)
            _kernels!(out, arg, iterators, data, rows, config, factor)
        else
            # A nonlinear function of a sum couples its terms. Preserve the
            # full row expression, including its cross derivatives.
            bound = GenOpt._bind_outer_filters(f, iterators)
            for (d, r) in zip(data, rows)
                _kernels!(
                    out,
                    GenOpt._expand(bound, d),
                    GenOpt.Iterator[],
                    [()],
                    [r],
                    config,
                    scale,
                )
            end
        end
    else
        expr = isone(scale) ? f : MOI.ScalarNonlinearFunction(:*, Any[scale, f])
        push!(out, _kernel(expr, data, rows, config))
    end
    return
end
