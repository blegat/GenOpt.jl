# Copyright (c) 2024: Benoît Legat and contributors
#
# Use of this source code is governed by an MIT-style license that can be found
# in the LICENSE.md file or at https://opensource.org/licenses/MIT.

import MathOptInterface as MOI

struct ContiguousArrayOfVariables{N} <: AbstractArray{MOI.VariableIndex,N}
    offset::Int64
    size::NTuple{N,Int64}
end

Base.copy(array::ContiguousArrayOfVariables) = array
Base.size(array::ContiguousArrayOfVariables) = array.size

function Base.getindex(A::ContiguousArrayOfVariables, I::Integer...)
    index = A.offset + Base._to_linear_index(CartesianIndices(A.size), I...)
    return MOI.VariableIndex(index)
end

# Keep mapped data in separate columns until JuMP hands the iterator to MOI.
# Each snapshot owns its tuple of columns and shares the existing vectors.
struct _IteratorRows{T,C<:Tuple} <: AbstractVector{T}
    columns::C
    nrows::Int
end

function _IteratorRows(columns::Tuple)
    T = Tuple{map(eltype, columns)...}
    return _IteratorRows{T,typeof(columns)}(columns, length(first(columns)))
end

Base.IndexStyle(::Type{<:_IteratorRows}) = IndexLinear()
Base.size(rows::_IteratorRows) = (rows.nrows,)

@inline function Base.getindex(rows::_IteratorRows, i::Int)
    @boundscheck checkbounds(rows, i)
    return map(column -> @inbounds(column[i]), rows.columns)
end

"""
    Iterator{T}

An iterator over rows of template data. Mappings append columns without
changing the earlier columns or the identity of the iterator.
"""
struct Iterator{T,V<:Union{Vector{T},_IteratorRows{T}}}
    values::V
    identity::Base.RefValue{Nothing}
end

Iterator(values::Vector) = Iterator(values, Ref(nothing))
function Iterator{T}(
    values,
    identity::Base.RefValue{Nothing} = Ref(nothing),
) where {T}
    return Iterator(convert(Vector{T}, values), identity)
end
Iterator(values::AbstractArray) = Iterator(vec(collect(values)))

_columns(rows::_IteratorRows) = rows.columns

function _columns(rows::Vector)
    width = isempty(rows) ? fieldcount(eltype(rows)) : length(first(rows))
    return ntuple(i -> map(row -> row[i], rows), width)
end

_materialize(it::Iterator) = it

function _materialize(it::Iterator{T,<:_IteratorRows{T}}) where {T}
    return Iterator(collect(it.values), it.identity)
end

function _materialize!(iterators)
    for i in eachindex(iterators)
        iterators[i] = _materialize(iterators[i])
    end
    return iterators
end

# Number of columns, i.e. the iterator's own value plus one per data mapping.
function _arity(it::Iterator{T}) where {T}
    return isempty(it.values) ? fieldcount(T) : length(first(it.values))
end
_arity(it::Iterator{T,<:_IteratorRows{T}}) where {T} = length(it.values.columns)

@inline function Base.length(it::Iterator)
    values = it.values
    if values isa Vector
        return length(values)
    end
    return (values::_IteratorRows).nrows
end

# A generator erases the iterator's storage type. Keep vector indexing
# visible to inference and to the compiler when building a trimmed binary.
Base.@nospecializeinfer function _iterator_row(
    @nospecialize(it::Iterator),
    i::Int,
)
    values = it.values
    if values isa Vector
        return @inbounds @inline getindex(values, i)
    end
    return @inbounds getindex(values, i)
end

function Base.show(io::IO, it::Iterator{T}) where {T}
    # Display the row type without exposing the storage type or identity.
    print(io, Iterator, "{", T, "}(")
    show(io, it.values)
    return print(io, ")")
end

struct IteratorIndex
    value::Int
end

Base.copy(i::IteratorIndex) = i
function Base.isapprox(a::IteratorIndex, b::IteratorIndex; kwargs...)
    return a.value == b.value
end
MOI.Utilities.map_indices(::Function, i::IteratorIndex) = i

"""
    struct IteratorRef
        iterator::Iterator
    end

Reference to an [`Iterator`](@ref) by identity, usable in a template
expression before any generator exists. Unlike the positional
[`IteratorIndex`](@ref), it does not depend on a generator's iterator list,
so templates can be built eagerly and the same iterator can be reused across
generators. The [`FunctionGenerator`](@ref) constructor taking only a
template discovers the distinct iterators (in first-encounter order) and
rewrites each `IteratorRef` into the corresponding `IteratorIndex`.
"""
struct IteratorRef
    iterator::Iterator
end

struct FunctionGenerator{F} <: MOI.AbstractVectorFunction
    func::MOI.ScalarNonlinearFunction
    iterators::Vector{Iterator} # Slight type instability, we don't have `Iterator{T}`
end

function _index_refs(
    func::MOI.ScalarNonlinearFunction,
    positions::IdDict{Iterator,Int},
    iterators::Vector{Iterator},
)
    args = Any[_index_refs(arg, positions, iterators) for arg in func.args]
    return MOI.ScalarNonlinearFunction(func.head, args)
end

function _index_refs(
    ref::IteratorRef,
    positions::IdDict{Iterator,Int},
    iterators::Vector{Iterator},
)
    position = get!(positions, ref.iterator) do
        push!(iterators, ref.iterator)
        return length(iterators)
    end
    return IteratorIndex(position)
end

_index_refs(arg, _, _) = arg

function collect_iterator_refs(func::MOI.ScalarNonlinearFunction) where {F}
    iterators = Iterator[]
    func = _index_refs(func, IdDict{Iterator,Int}(), iterators)
    return func, iterators
end

function Base.copy(f::FunctionGenerator{F}) where {F}
    return FunctionGenerator{F}(copy(f.func), f.iterators)
end

function Base.isapprox(a::FunctionGenerator, b::FunctionGenerator; kwargs...)
    return isapprox(a.func, b.func; kwargs...) &&
           length(a.iterators) == length(b.iterators) &&
           all(
               isapprox(ai.values, bi.values; kwargs...) for
               (ai, bi) in zip(a.iterators, b.iterators)
           )
end
function MOI.Utilities.is_canonical(f::FunctionGenerator)
    return MOI.Utilities.is_canonical(f.func)
end

function MOI.output_dimension(f::FunctionGenerator)
    return prod(length, f.iterators)
end

function MOI.Utilities.scalar_type(::Type{FunctionGenerator{F}}) where {F}
    return F
end

function MOI.Utilities.is_coefficient_type(
    ::Type{FunctionGenerator{F}},
    ::Type{T},
) where {F,T}
    return MOI.Utilities.is_coefficient_type(F, T)
end

# Generic bridges ask for these result types while building the bridge graph.
# The result of each operation is still a generator of the promoted rows.
function MOI.Utilities.promote_operation(
    ::typeof(-),
    ::Type{T},
    ::Type{FunctionGenerator{F}},
) where {T,F}
    return FunctionGenerator{MOI.Utilities.promote_operation(-, T, F)}
end

function MOI.Utilities.promote_operation(
    ::typeof(-),
    ::Type{T},
    ::Type{FunctionGenerator{F}},
    ::Type{V},
) where {T,F,V<:Union{AbstractVector{T},MOI.VectorOfVariables}}
    G = MOI.Utilities.scalar_type(V)
    return FunctionGenerator{MOI.Utilities.promote_operation(-, T, F, G)}
end

struct SumGenerator{F} <: MOI.AbstractScalarFunction
    func::MOI.ScalarNonlinearFunction
    iterators::Vector{Iterator} # Slight type instability, we don't have `Iterator{T}`
end

function Base.copy(f::SumGenerator{F}) where {F}
    return SumGenerator{F}(copy(f.func), f.iterators)
end

# Like a `JuMP.GenericNonlinearExpr{V}` but containing no JuMP variables
# so `V` isn't defined
struct FilterExpression
    head::Symbol
    args::Vector{Any}
end

struct FilteredSumGenerator{F} <: MOI.AbstractScalarFunction
    func::MOI.ScalarNonlinearFunction
    iterators::Vector{Iterator} # Slight type instability, we don't have `Iterator{T}`
    filter::FilterExpression
end

function Base.copy(f::FilteredSumGenerator{F}) where {F}
    return FilteredSumGenerator{F}(copy(f.func), f.iterators, f.filter)
end

function MOI.Utilities.is_canonical(s::Union{SumGenerator,FilteredSumGenerator})
    return MOI.Utilities.is_canonical(s.func)
end

function MOI.Utilities.canonicalize!(
    s::Union{SumGenerator,FilteredSumGenerator},
)
    MOI.Utilities.canonicalize!(s.func)
    return s
end

# `MOI.Utilities.IndexMap` is an `AbstractDict` so `map_indices` with an
# `IndexMap` is redirected by MOI to the methods below.

function MOI.Utilities.map_indices(
    index_map::F,
    array::ContiguousArrayOfVariables,
) where {F<:Function}
    offset = index_map(MOI.VariableIndex(array.offset + 1)).value - 1
    # The variables have to remain contiguous in the same order.
    for i in 1:length(array)
        if index_map(MOI.VariableIndex(array.offset + i)).value != offset + i
            error(
                "Cannot map the indices of a `ContiguousArrayOfVariables` as " *
                "the variables are no longer contiguous after the mapping.",
            )
        end
    end
    return ContiguousArrayOfVariables(offset, array.size)
end

function MOI.Utilities.map_indices(
    index_map::F,
    func::FunctionGenerator{G},
) where {F<:Function,G}
    return FunctionGenerator{G}(
        MOI.Utilities.map_indices(index_map, func.func),
        func.iterators,
    )
end

function MOI.Utilities.map_indices(
    index_map::F,
    func::SumGenerator{G},
) where {F<:Function,G}
    return SumGenerator{G}(
        MOI.Utilities.map_indices(index_map, func.func),
        func.iterators,
    )
end

function MOI.Utilities.map_indices(
    index_map::F,
    func::FilteredSumGenerator{G},
) where {F<:Function,G}
    return FilteredSumGenerator{G}(
        MOI.Utilities.map_indices(index_map, func.func),
        func.iterators,
        func.filter,
    )
end
