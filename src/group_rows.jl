# Copyright (c) 2024: Benoît Legat and contributors
#
# Use of this source code is governed by an MIT-style license that can be found
# in the LICENSE.md file or at https://opensource.org/licenses/MIT.

# Return (iterator, field) for both sides of an inner/outer equijoin.
function _join_fields(f::FilteredSumGenerator, outer)
    filter = f.filter
    if filter.head == :(==) &&
       length(filter.args) == 2 &&
       all(v -> v isa IteratorValues, filter.args)
        for (lhs, rhs) in (filter.args, reverse(filter.args))
            i = _iterator_position(lhs, f.iterators)
            j = _iterator_position(rhs, outer)
            if i !== nothing && j !== nothing
                return (i, lhs.value_index), (j, rhs.value_index)
            end
        end
    end
    return nothing
end

# Dict uses isequal, whereas the filter uses == (including signed zeros).
_join_key(x) = x
_join_key(x::Number) = iszero(x) ? 0 : x

function _equality_join(inner, outer, inner_key, outer_key)
    by_key = Dict{Any,Vector{Int}}()
    for (i, data) in enumerate(inner)
        push!(get!(Vector{Int}, by_key, _join_key(inner_key(data))), i)
    end
    empty_rows = Int[]
    return (
        (i, j) for (j, data) in enumerate(outer) for
        i in get(by_key, _join_key(outer_key(data)), empty_rows) if
        (inner_key(inner[i]) == outer_key(data)) === true
    )
end

# Solvers may use this MOI hook to compute constraint primals from variables.
function MOI.Utilities.eval_variables(
    value_fn,
    model::MOI.ModelLike,
    f::FunctionGenerator,
)
    template = _bind_outer_filters(f.func, f.iterators)
    data = Base.Iterators.product((it.values for it in f.iterators)...)
    return vec(
        map(data) do row
            expr = _expand(template, row)
            return expr isa Number ? expr :
                   MOI.Utilities.eval_variables(value_fn, model, expr)
        end,
    )
end
