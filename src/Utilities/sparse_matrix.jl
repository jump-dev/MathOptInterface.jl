# Copyright (c) 2017: Miles Lubin and contributors
# Copyright (c) 2017: Google Inc.
#
# Use of this source code is governed by an MIT-style license that can be found
# in the LICENSE.md file or at https://opensource.org/licenses/MIT.

"""
    abstract type AbstractIndexing end

Indexing to be used for storing the row and column indices of
`MutableSparseMatrixCSC`. See [`ZeroBasedIndexing`](@ref) and
[`OneBasedIndexing`](@ref).
"""
abstract type AbstractIndexing end

"""
    struct ZeroBasedIndexing <: AbstractIndexing end

Zero-based indexing: the `i`th row or column has index `i - 1`. This is useful
when the vectors of row and column indices need to be communicated to a
library using zero-based indexing such as C libraries.
"""
struct ZeroBasedIndexing <: AbstractIndexing end

"""
    struct ZeroBasedIndexing <: AbstractIndexing end

One-based indexing: the `i`th row or column has index `i`. This enables an
allocation-free conversion of [`MutableSparseMatrixCSC`](@ref) to
`SparseArrays.SparseMatrixCSC`.
"""
struct OneBasedIndexing <: AbstractIndexing end

_first_index(::Type{T}, ::ZeroBasedIndexing) where {T} = T(0)
_first_index(::Type{T}, ::OneBasedIndexing) where {T} = T(1)

_shift(x, ::T, ::T) where {T<:AbstractIndexing} = x
_shift(x::Integer, ::ZeroBasedIndexing, ::OneBasedIndexing) = x + one(typeof(x))
_shift(x::Integer, ::OneBasedIndexing, ::ZeroBasedIndexing) = x - one(typeof(x))
function _shift(x::Array{<:Integer}, ::ZeroBasedIndexing, ::OneBasedIndexing)
    return x .+ one(eltype(x))
end

"""
    mutable struct MutableSparseMatrixCSC{Tv,Ti<:Integer,I<:AbstractIndexing}
        indexing::I
        m::Int
        n::Int
        colptr::Vector{Ti}
        rowval::Vector{Ti}
        nzval::Vector{Tv}
        nz_added::Vector{Ti}
    end

Matrix type loading sparse matrices in the Compressed Sparse Column format.
The indexing used is `indexing`, see [`AbstractIndexing`](@ref). The other
fields have the same meaning than for `SparseArrays.SparseMatrixCSC` except
that the indexing is different unless `indexing` is `OneBasedIndexing`. In
addition, `nz_added` is used to cache the number of non-zero terms that have
been added to each column due to the incremental nature of `load_terms`.

To store the matrix in the Compressed Sparse Row format instead, use
`LinearAlgebra.Transpose{Tv,MutableSparseMatrixCSC{Tv,Ti,I}}` (or
`LinearAlgebra.Adjoint` to store the conjugate of the coefficients) as the type
of the coefficients of [`MatrixOfConstraints`](@ref). The parent matrix then
has one column per constraint row and one row per variable. Its columns are
appended as the functions are loaded, so `allocate_terms` and `final_touch` do
nothing.

The matrix is loaded in 5 steps:
1) `MOI.empty!` is called.
2) `MOI.Utilities.add_column` and `MOI.Utilities.allocate_terms` are called in
   any order.
3) `MOI.Utilities.set_number_of_rows` is called.
4) `MOI.Utilities.load_terms` is called for each affine function.
5) `MOI.Utilities.final_touch` is called.
"""
mutable struct MutableSparseMatrixCSC{Tv,Ti<:Integer,I<:AbstractIndexing}
    indexing::I
    m::Int # Number of rows
    n::Int # Number of columns
    colptr::Vector{Ti}
    rowval::Vector{Ti}
    nzval::Vector{Tv}
    nz_added::Vector{Ti}
    function MutableSparseMatrixCSC{Tv,Ti,I}() where {Tv,Ti<:Integer,I}
        indexing = I()
        colptr = [_first_index(Ti, indexing)]
        return new{Tv,Ti,I}(indexing, 0, 0, colptr, Ti[], Tv[], Ti[])
    end
end

function SparseArrays.nzrange(A::MutableSparseMatrixCSC, col)
    start = _shift(A.colptr[col], A.indexing, OneBasedIndexing())
    stop = _shift(A.colptr[col+1], A.indexing, ZeroBasedIndexing())
    return start:stop
end

function MOI.empty!(A::MutableSparseMatrixCSC{Tv,Ti}) where {Tv,Ti}
    A.m = 0
    A.n = 0
    resize!(A.colptr, 1)
    A.colptr[1] = _first_index(Ti, A.indexing)
    empty!(A.rowval)
    empty!(A.nzval)
    empty!(A.nz_added)
    return
end

function add_column(A::MutableSparseMatrixCSC{Tv,Ti}) where {Tv,Ti}
    A.n += 1
    push!(A.colptr, _first_index(Ti, A.indexing))
    push!(A.nz_added, Ti(0))
    return
end

function add_columns(A::MutableSparseMatrixCSC{Tv,Ti}, n) where {Tv,Ti}
    for _ in 1:n
        add_column(A)
    end
    return
end

function set_number_of_rows(A::MutableSparseMatrixCSC, num_rows)
    A.m = num_rows
    offset = _first_index(Int, A.indexing)
    for i in 3:length(A.colptr)
        A.colptr[i] += A.colptr[i-1] - offset
    end
    resize!(A.rowval, A.colptr[end] - offset)
    resize!(A.nzval, A.colptr[end] - offset)
    return
end

final_touch(::MutableSparseMatrixCSC) = nothing

_variable(term::MOI.ScalarAffineTerm) = term.variable
_variable(term::MOI.VectorAffineTerm) = _variable(term.scalar_term)

function allocate_terms(
    A::MutableSparseMatrixCSC,
    index_map,
    func::Union{MOI.ScalarAffineFunction,MOI.VectorAffineFunction},
)
    for term in func.terms
        A.colptr[index_map[_variable(term)].value+1] += 1
    end
    return
end

_output_index(::MOI.ScalarAffineTerm) = 1
_output_index(term::MOI.VectorAffineTerm) = term.output_index

function load_terms(
    A::MutableSparseMatrixCSC,
    index_map,
    func::Union{MOI.ScalarAffineFunction,MOI.VectorAffineFunction},
    offset::Int,
)
    row_offset = _shift(offset, OneBasedIndexing(), A.indexing)
    zero_offset = 1 - _first_index(Int, A.indexing)
    for term in func.terms
        col = index_map[_variable(term)].value
        ptr = A.colptr[col] + A.nz_added[col] + zero_offset
        A.rowval[ptr] = row_offset + _output_index(term)
        A.nzval[ptr] = MOI.coefficient(term)
        A.nz_added[col] += 1
    end
    return
end

function modify_coefficients(
    A::Union{MutableSparseMatrixCSC{Tv},SparseArrays.SparseMatrixCSC{Tv}},
    row::Integer,
    col::Integer,
    new_coefficient::Tv,
) where {Tv}
    idx = _first_in_column(A, row, col)
    range = SparseArrays.nzrange(A, col)
    r = _shift(row, OneBasedIndexing(), _indexing(A))
    if idx <= last(range) && A.rowval[idx] == r
        A.nzval[idx] = new_coefficient
        return true
    end
    return iszero(new_coefficient)
end

"""
    Base.convert(
        ::Type{SparseMatrixCSC{Tv,Ti}},
        A::MutableSparseMatrixCSC{Tv,Ti,I},
    ) where {Tv,Ti,I}

Converts `A` to a `SparseMatrixCSC`. Note that the field `A.nzval` is **not
copied** so if `A` is modified after the call of this function, it can still
affect the value returned. Moreover, if `I` is `OneBasedIndexing`, `colptr`
and `rowval` are not copied either, that is, the conversion is allocation-free.
"""
function Base.convert(
    ::Type{SparseArrays.SparseMatrixCSC{Tv,Ti}},
    A::MutableSparseMatrixCSC{Tv,Ti},
) where {Tv,Ti}
    return SparseArrays.SparseMatrixCSC{Tv,Ti}(
        A.m,
        A.n,
        _shift(A.colptr, A.indexing, OneBasedIndexing()),
        _shift(A.rowval, A.indexing, OneBasedIndexing()),
        A.nzval,
    )
end

_indexing(A::MutableSparseMatrixCSC) = A.indexing

_indexing(::SparseArrays.SparseMatrixCSC) = OneBasedIndexing()

"""
    _first_in_column(
        A::Union{MutableSparseMatrixCSC,SparseArrays.SparseMatrixCSC},
        row::Integer,
        col::Integer,
    )

Return the index of the first non-zero entry in the column `col` that has a row
index greater than or equal to `row`.
If no such entry exists, return `last(SparseArrays.nzrange(A, col)) + 1`.
"""
function _first_in_column(
    A::Union{MutableSparseMatrixCSC,SparseArrays.SparseMatrixCSC},
    row::Integer,
    col::Integer,
)
    range = SparseArrays.nzrange(A, col)
    row = _shift(row, OneBasedIndexing(), _indexing(A))
    idx = searchsortedfirst(view(A.rowval, range), row)
    return get(range, idx, last(range) + 1)
end

function extract_function(
    A::Union{MutableSparseMatrixCSC{T},SparseArrays.SparseMatrixCSC{T}},
    row::Integer,
    constant::T,
) where {T}
    func = MOI.ScalarAffineFunction(MOI.ScalarAffineTerm{T}[], constant)
    for col in 1:A.n
        idx = _first_in_column(A, row, col)
        if idx > last(SparseArrays.nzrange(A, col))
            continue
        end
        r = _shift(A.rowval[idx], _indexing(A), OneBasedIndexing())
        # `modify_coefficients` can create zeros
        if r == row && !iszero(A.nzval[idx])
            push!(
                func.terms,
                MOI.ScalarAffineTerm(A.nzval[idx], MOI.VariableIndex(col)),
            )
        end
    end
    return func
end

function extract_function(A::LinearAlgebra.Transpose, row::Integer, constant)
    return _extract_column_as_function(parent(A), row, constant, identity)
end

function extract_function(A::LinearAlgebra.Adjoint, row::Integer, constant)
    return _extract_column_as_function(parent(A), row, constant, conj)
end

function _extract_column_as_function(
    A::Union{MutableSparseMatrixCSC{T},SparseArrays.SparseMatrixCSC{T}},
    col::Integer,
    constant::T,
    value_map::F,
) where {T,F<:Function}
    func = MOI.ScalarAffineFunction(MOI.ScalarAffineTerm{T}[], constant)
    for i in SparseArrays.nzrange(A, col)
        row = _shift(A.rowval[i], _indexing(A), OneBasedIndexing())
        val = value_map(A.nzval[i])
        # `modify_coefficients` can create zeros
        if !iszero(val)
            push!(func.terms, MOI.ScalarAffineTerm(val, MOI.VariableIndex(row)))
        end
    end
    return func
end

function extract_function(
    A::Union{MutableSparseMatrixCSC{T},SparseArrays.SparseMatrixCSC{T}},
    rows::UnitRange,
    constants::Vector{T},
) where {T}
    func = MOI.VectorAffineFunction(MOI.VectorAffineTerm{T}[], constants)
    if isempty(rows)
        return func
    end
    idx = [_first_in_column(A, first(rows), col) for col in 1:A.n]
    for output_index in eachindex(rows)
        for col in 1:A.n
            if idx[col] > last(SparseArrays.nzrange(A, col))
                continue
            end
            row = _shift(A.rowval[idx[col]], _indexing(A), OneBasedIndexing())
            if row != rows[output_index]
                continue
            end
            # `modify_coefficients` can create zeros
            if !iszero(A.nzval[idx[col]])
                push!(
                    func.terms,
                    MOI.VectorAffineTerm(
                        output_index,
                        MOI.ScalarAffineTerm(
                            A.nzval[idx[col]],
                            MOI.VariableIndex(col),
                        ),
                    ),
                )
            end
            idx[col] += 1
        end
    end
    return func
end

function extract_function(
    A::Union{LinearAlgebra.Transpose,LinearAlgebra.Adjoint},
    rows::UnitRange,
    constants::Vector{T},
) where {T}
    func = MOI.VectorAffineFunction(MOI.VectorAffineTerm{T}[], constants)
    for (output_index, row) in enumerate(rows)
        for term in extract_function(A, row, zero(T)).terms
            push!(func.terms, MOI.VectorAffineTerm(output_index, term))
        end
    end
    return func
end

# A `MutableSparseMatrixCSC` wrapped in a transpose stores the constraint matrix
# row by row. Since `MatrixOfConstraints` loads the functions in the order of
# their rows, each function is appended to the parent matrix as new columns, so
# the terms do not need to be counted beforehand.

const _TransposedMutableSparseMatrixCSC{Tv,Ti,I} = Union{
    LinearAlgebra.Transpose{Tv,MutableSparseMatrixCSC{Tv,Ti,I}},
    LinearAlgebra.Adjoint{Tv,MutableSparseMatrixCSC{Tv,Ti,I}},
}

_value_map(::LinearAlgebra.Transpose) = identity

_value_map(::LinearAlgebra.Adjoint) = conj

MOI.empty!(A::_TransposedMutableSparseMatrixCSC) = MOI.empty!(parent(A))

function add_column(A::_TransposedMutableSparseMatrixCSC)
    parent(A).m += 1
    return
end

function add_columns(A::_TransposedMutableSparseMatrixCSC, n)
    parent(A).m += n
    return
end

function set_number_of_rows(A::_TransposedMutableSparseMatrixCSC, num_rows)
    parent(A).n = num_rows
    sizehint!(parent(A).colptr, num_rows + 1)
    return
end

function allocate_terms(
    ::_TransposedMutableSparseMatrixCSC,
    index_map,
    ::Union{MOI.ScalarAffineFunction,MOI.VectorAffineFunction},
)
    return
end

# End the columns of `A` up to column `col`.
function _end_columns(A::MutableSparseMatrixCSC, col)
    ptr = A.colptr[1] + length(A.rowval)
    while length(A.colptr) <= col
        push!(A.colptr, ptr)
    end
    return
end

# The terms of a canonical function are sorted by variable but the variable
# indices of `index_map` may not be sorted in the same order.
function _sort_column(A::MutableSparseMatrixCSC, col)
    range = SparseArrays.nzrange(A, col)
    if issorted(view(A.rowval, range))
        return
    end
    perm = sortperm(view(A.rowval, range))
    A.rowval[range] = A.rowval[range][perm]
    A.nzval[range] = A.nzval[range][perm]
    return
end

function load_terms(
    A::_TransposedMutableSparseMatrixCSC,
    index_map,
    func::Union{MOI.ScalarAffineFunction,MOI.VectorAffineFunction},
    offset::Int,
)
    B = parent(A)
    if length(B.colptr) != offset + 1
        error(
            "The functions must be loaded in the order of their rows: " *
            "expected an offset of $(length(B.colptr) - 1), got $offset.",
        )
    end
    value_map = _value_map(A)
    for term in func.terms
        _end_columns(B, offset + _output_index(term) - 1)
        row = index_map[_variable(term)].value
        push!(B.rowval, _shift(row, OneBasedIndexing(), B.indexing))
        push!(B.nzval, value_map(MOI.coefficient(term)))
    end
    last_col = offset + MOI.output_dimension(func)
    _end_columns(B, last_col)
    for col in (offset+1):last_col
        _sort_column(B, col)
    end
    return
end

final_touch(::_TransposedMutableSparseMatrixCSC) = nothing

function modify_coefficients(
    A::_TransposedMutableSparseMatrixCSC{Tv},
    row::Integer,
    col::Integer,
    new_coefficient::Tv,
) where {Tv}
    return modify_coefficients(
        parent(A),
        col,
        row,
        _value_map(A)(new_coefficient),
    )
end
