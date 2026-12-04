# Copyright (c) 2013: Iain Dunning, Miles Lubin, and contributors
#
# Use of this source code is governed by an MIT-style license that can be found
# in the LICENSE.md file or at https://opensource.org/licenses/MIT.

# This file is adapted from `Ipopt.jl/ext/IpoptMathOptInterfaceExt/utils.jl`.

@enum(
    _FunctionType,
    _kFunctionTypeVariableIndex,
    _kFunctionTypeScalarAffine,
    _kFunctionTypeScalarQuadratic,
)

function _function_type_to_func(::Type{T}, k::_FunctionType) where {T}
    if k == _kFunctionTypeVariableIndex
        return MOI.VariableIndex
    elseif k == _kFunctionTypeScalarAffine
        return MOI.ScalarAffineFunction{T}
    else
        @assert k == _kFunctionTypeScalarQuadratic
        return MOI.ScalarQuadraticFunction{T}
    end
end

_function_info(::MOI.VariableIndex) = _kFunctionTypeVariableIndex

_function_info(::MOI.ScalarAffineFunction) = _kFunctionTypeScalarAffine

_function_info(::MOI.ScalarQuadraticFunction) = _kFunctionTypeScalarQuadratic

@enum(
    _BoundType,
    _kBoundTypeLessThan,
    _kBoundTypeGreaterThan,
    _kBoundTypeEqualTo,
    _kBoundTypeInterval,
)

_set_info(s::MOI.LessThan) = _kBoundTypeLessThan, -Inf, s.upper

_set_info(s::MOI.GreaterThan) = _kBoundTypeGreaterThan, s.lower, Inf

_set_info(s::MOI.EqualTo) = _kBoundTypeEqualTo, s.value, s.value

_set_info(s::MOI.Interval) = _kBoundTypeInterval, s.lower, s.upper

function _bound_type_to_set(::Type{T}, k::_BoundType) where {T}
    if k == _kBoundTypeEqualTo
        return MOI.EqualTo{T}
    elseif k == _kBoundTypeLessThan
        return MOI.LessThan{T}
    elseif k == _kBoundTypeGreaterThan
        return MOI.GreaterThan{T}
    else
        @assert k == _kBoundTypeInterval
        return MOI.Interval{T}
    end
end

"""
    QPBlockData{T}()

!!! warning
    This API is experimental. Until this message is removed, breaking changes
    may be introduced in any minor or patch release of MathOptInterface.

A data structure holding an affine or quadratic objective and a block of
affine and quadratic constraints, together with methods to evaluate them
following the [`MOI.AbstractNLPEvaluator`](@ref) callback conventions.

This is a helper for solvers that pass affine and quadratic constraints to
the solver through the same callbacks as an [`MOI.AbstractNLPEvaluator`](@ref)
(for example, Ipopt and MadNLP).

The entries of `x` correspond to decision variable columns. When requesting
Jacobian or Hessian structure, an optional second argument gives the range of
decision columns. Only these columns appear in the derivatives.
"""
mutable struct QPBlockData{T}
    objective::Union{MOI.ScalarAffineFunction{T},MOI.ScalarQuadraticFunction{T}}
    objective_function_type::_FunctionType
    constraints::Vector{
        Union{MOI.ScalarAffineFunction{T},MOI.ScalarQuadraticFunction{T}},
    }
    g_L::Vector{T}
    g_U::Vector{T}
    mult_g::Vector{Union{Nothing,T}}
    function_type::Vector{_FunctionType}
    bound_type::Vector{_BoundType}

    function QPBlockData{T}() where {T}
        return new(
            zero(MOI.ScalarQuadraticFunction{T}),
            _kFunctionTypeScalarAffine,
            Union{MOI.ScalarAffineFunction{T},MOI.ScalarQuadraticFunction{T}}[],
            T[],
            T[],
            Union{Nothing,T}[],
            _FunctionType[],
            _BoundType[],
        )
    end
end

function _eval_function(
    f::MOI.ScalarQuadraticFunction{T},
    x::AbstractVector{T},
)::T where {T}
    y = f.constant
    for term in f.affine_terms
        y += term.coefficient * x[term.variable]
    end
    for term in f.quadratic_terms
        v1 = x[term.variable_1]
        v2 = x[term.variable_2]
        if term.variable_1 == term.variable_2
            y += term.coefficient * v1 * v2 / 2
        else
            y += term.coefficient * v1 * v2
        end
    end
    return y
end

function _eval_function(
    f::MOI.ScalarAffineFunction{T},
    x::AbstractVector{T},
)::T where {T}
    y = f.constant
    for term in f.terms
        y += term.coefficient * x[term.variable]
    end
    return y
end

function _eval_dense_gradient(
    ∇f::AbstractVector{T},
    f::MOI.ScalarQuadraticFunction{T},
    x::AbstractVector{T},
)::Nothing where {T}
    for term in f.affine_terms
        if checkbounds(Bool, x, term.variable.value)
            ∇f[term.variable.value] += term.coefficient
        end
    end
    for term in f.quadratic_terms
        if checkbounds(Bool, x, term.variable_1.value)
            v = x[term.variable_2]
            ∇f[term.variable_1.value] += term.coefficient * v
        end
        if term.variable_1 != term.variable_2 &&
           checkbounds(Bool, x, term.variable_2.value)
            v = x[term.variable_1]
            ∇f[term.variable_2.value] += term.coefficient * v
        end
    end
    return
end

function _eval_dense_gradient(
    ∇f::AbstractVector{T},
    f::MOI.ScalarAffineFunction{T},
    x::AbstractVector{T},
)::Nothing where {T}
    for term in f.terms
        if checkbounds(Bool, x, term.variable.value)
            ∇f[term.variable.value] += term.coefficient
        end
    end
    return
end

function _append_sparse_gradient_structure!(
    f::MOI.ScalarQuadraticFunction{T},
    J,
    row,
    columns,
) where {T}
    for term in f.affine_terms
        if term.variable.value in columns
            push!(J, (row, term.variable.value))
        end
    end
    for term in f.quadratic_terms
        if term.variable_1.value in columns
            push!(J, (row, term.variable_1.value))
        end
        if term.variable_1 != term.variable_2 &&
           term.variable_2.value in columns
            push!(J, (row, term.variable_2.value))
        end
    end
    return
end

function _append_sparse_gradient_structure!(
    f::MOI.ScalarAffineFunction{T},
    J,
    row,
    columns,
) where {T}
    for term in f.terms
        if term.variable.value in columns
            push!(J, (row, term.variable.value))
        end
    end
    return
end

function _eval_sparse_gradient(
    ∇f::AbstractVector{T},
    f::MOI.ScalarQuadraticFunction{T},
    x::AbstractVector{T},
)::Int where {T}
    i = 0
    for term in f.affine_terms
        if checkbounds(Bool, x, term.variable.value)
            i += 1
            ∇f[i] = term.coefficient
        end
    end
    for term in f.quadratic_terms
        if checkbounds(Bool, x, term.variable_1.value)
            v = x[term.variable_2]
            i += 1
            ∇f[i] = term.coefficient * v
        end
        if term.variable_1 != term.variable_2 &&
           checkbounds(Bool, x, term.variable_2.value)
            v = x[term.variable_1]
            i += 1
            ∇f[i] = term.coefficient * v
        end
    end
    return i
end

function _eval_sparse_gradient(
    ∇f::AbstractVector{T},
    f::MOI.ScalarAffineFunction{T},
    x::AbstractVector{T},
)::Int where {T}
    i = 0
    for term in f.terms
        if checkbounds(Bool, x, term.variable.value)
            i += 1
            ∇f[i] = term.coefficient
        end
    end
    return i
end

function _append_sparse_hessian_structure!(
    f::MOI.ScalarQuadraticFunction{T},
    H,
    columns,
) where {T}
    for term in f.quadratic_terms
        if !(term.variable_1.value in columns) ||
           !(term.variable_2.value in columns)
            continue
        end
        push!(H, (term.variable_1.value, term.variable_2.value))
    end
    return
end

function _append_sparse_hessian_structure!(
    ::MOI.ScalarAffineFunction,
    H,
    columns,
)
    return nothing
end

function _eval_sparse_hessian(
    ∇²f::AbstractVector{T},
    f::MOI.ScalarQuadraticFunction{T},
    σ::T,
    columns,
)::Int where {T}
    i = 0
    for term in f.quadratic_terms
        if !(term.variable_1.value in columns) ||
           !(term.variable_2.value in columns)
            continue
        end
        i += 1
        ∇²f[i] = term.coefficient * σ
    end
    return i
end

function _eval_sparse_hessian(
    ∇²f::AbstractVector{T},
    f::MOI.ScalarAffineFunction{T},
    σ::T,
    columns,
)::Int where {T}
    return 0
end

Base.length(block::QPBlockData) = length(block.bound_type)

function MOI.set(
    block::QPBlockData{T},
    ::MOI.ObjectiveFunction{F},
    f::F,
) where {T,F<:Union{MOI.VariableIndex,MOI.ScalarAffineFunction{T}}}
    block.objective = convert(MOI.ScalarAffineFunction{T}, f)
    block.objective_function_type = _function_info(f)
    return
end

function MOI.set(
    block::QPBlockData{T},
    ::MOI.ObjectiveFunction{MOI.ScalarQuadraticFunction{T}},
    f::MOI.ScalarQuadraticFunction{T},
) where {T}
    block.objective = f
    block.objective_function_type = _function_info(f)
    return
end

function MOI.get(block::QPBlockData{T}, ::MOI.ObjectiveFunctionType) where {T}
    return _function_type_to_func(T, block.objective_function_type)
end

function MOI.get(block::QPBlockData{T}, ::MOI.ObjectiveFunction{F}) where {T,F}
    return convert(F, block.objective)
end

function MOI.get(
    block::QPBlockData{T},
    ::MOI.ListOfConstraintTypesPresent,
) where {T}
    constraints = Set{Tuple{Type,Type}}()
    for i in 1:length(block)
        F = _function_type_to_func(T, block.function_type[i])
        S = _bound_type_to_set(T, block.bound_type[i])
        push!(constraints, (F, S))
    end
    return collect(constraints)
end

function MOI.is_valid(
    block::QPBlockData{T},
    ci::MOI.ConstraintIndex{F,S},
) where {
    T,
    F<:Union{MOI.ScalarAffineFunction{T},MOI.ScalarQuadraticFunction{T}},
    S<:Union{MOI.LessThan{T},MOI.GreaterThan{T},MOI.EqualTo{T},MOI.Interval{T}},
}
    return 1 <= ci.value <= length(block)
end

function MOI.get(
    block::QPBlockData{T},
    ::MOI.ListOfConstraintIndices{F,S},
) where {
    T,
    F<:Union{MOI.ScalarAffineFunction{T},MOI.ScalarQuadraticFunction{T}},
    S<:Union{MOI.LessThan{T},MOI.GreaterThan{T},MOI.EqualTo{T},MOI.Interval{T}},
}
    ret = MOI.ConstraintIndex{F,S}[]
    for i in 1:length(block)
        if _bound_type_to_set(T, block.bound_type[i]) != S
            continue
        elseif _function_type_to_func(T, block.function_type[i]) != F
            continue
        end
        push!(ret, MOI.ConstraintIndex{F,S}(i))
    end
    return ret
end

function MOI.get(
    block::QPBlockData{T},
    ::MOI.NumberOfConstraints{F,S},
) where {
    T,
    F<:Union{MOI.ScalarAffineFunction{T},MOI.ScalarQuadraticFunction{T}},
    S<:Union{MOI.LessThan{T},MOI.GreaterThan{T},MOI.EqualTo{T},MOI.Interval{T}},
}
    return length(MOI.get(block, MOI.ListOfConstraintIndices{F,S}()))
end

function MOI.add_constraint(
    block::QPBlockData{T},
    f::Union{MOI.ScalarAffineFunction{T},MOI.ScalarQuadraticFunction{T}},
    s::Union{MOI.LessThan{T},MOI.GreaterThan{T},MOI.EqualTo{T},MOI.Interval{T}},
) where {T}
    push!(block.constraints, f)
    bound_type, l, u = _set_info(s)
    push!(block.g_L, l)
    push!(block.g_U, u)
    push!(block.mult_g, nothing)
    push!(block.bound_type, bound_type)
    push!(block.function_type, _function_info(f))
    return MOI.ConstraintIndex{typeof(f),typeof(s)}(length(block.bound_type))
end

function MOI.get(
    block::QPBlockData{T},
    ::MOI.ConstraintFunction,
    c::MOI.ConstraintIndex{F,S},
) where {T,F,S}
    return convert(F, block.constraints[c.value])
end

function MOI.get(
    block::QPBlockData{T},
    ::MOI.ConstraintSet,
    c::MOI.ConstraintIndex{F,S},
) where {T,F,S}
    row = c.value
    if block.bound_type[row] == _kBoundTypeEqualTo
        return MOI.EqualTo(block.g_L[row])::S
    elseif block.bound_type[row] == _kBoundTypeLessThan
        return MOI.LessThan(block.g_U[row])::S
    elseif block.bound_type[row] == _kBoundTypeGreaterThan
        return MOI.GreaterThan(block.g_L[row])::S
    else
        @assert block.bound_type[row] == _kBoundTypeInterval
        return MOI.Interval(block.g_L[row], block.g_U[row])::S
    end
end

function MOI.set(
    block::QPBlockData{T},
    ::MOI.ConstraintSet,
    c::MOI.ConstraintIndex{F,MOI.LessThan{T}},
    set::MOI.LessThan{T},
) where {T,F}
    block.g_U[c.value] = set.upper
    return
end

function MOI.set(
    block::QPBlockData{T},
    ::MOI.ConstraintSet,
    c::MOI.ConstraintIndex{F,MOI.GreaterThan{T}},
    set::MOI.GreaterThan{T},
) where {T,F}
    block.g_L[c.value] = set.lower
    return
end

function MOI.set(
    block::QPBlockData{T},
    ::MOI.ConstraintSet,
    c::MOI.ConstraintIndex{F,MOI.EqualTo{T}},
    set::MOI.EqualTo{T},
) where {T,F}
    block.g_L[c.value] = set.value
    block.g_U[c.value] = set.value
    return
end

function MOI.set(
    block::QPBlockData{T},
    ::MOI.ConstraintSet,
    c::MOI.ConstraintIndex{F,MOI.Interval{T}},
    set::MOI.Interval{T},
) where {T,F}
    block.g_L[c.value] = set.lower
    block.g_U[c.value] = set.upper
    return
end

function MOI.get(
    block::QPBlockData{T},
    ::MOI.ConstraintDualStart,
    c::MOI.ConstraintIndex{F,S},
) where {T,F,S}
    return block.mult_g[c.value]
end

function MOI.set(
    block::QPBlockData{T},
    ::MOI.ConstraintDualStart,
    c::MOI.ConstraintIndex{F,S},
    value,
) where {T,F,S}
    block.mult_g[c.value] = value
    return
end

function MOI.eval_objective(
    block::QPBlockData{T},
    x::AbstractVector{T},
) where {T}
    values = _variable_values(x)
    return _eval_function(block.objective, values)
end

function MOI.eval_objective_gradient(
    block::QPBlockData{T},
    ∇f::AbstractVector{T},
    x::AbstractVector{T},
) where {T}
    values = _variable_values(x)
    ∇f .= zero(T)
    _eval_dense_gradient(∇f, block.objective, values)
    return
end

function MOI.eval_constraint(
    block::QPBlockData{T},
    g::AbstractVector{T},
    x::AbstractVector{T},
) where {T}
    values = _variable_values(x)
    for (i, constraint) in enumerate(block.constraints)
        g[i] = _eval_function(constraint, values)
    end
    return
end

function MOI.jacobian_structure(
    block::QPBlockData,
    columns = Base.OneTo(typemax(Int)),
)
    J = Tuple{Int,Int}[]
    for (row, constraint) in enumerate(block.constraints)
        _append_sparse_gradient_structure!(constraint, J, row, columns)
    end
    return J
end

function MOI.eval_constraint_jacobian(
    block::QPBlockData{T},
    J::AbstractVector{T},
    x::AbstractVector{T},
) where {T}
    values = _variable_values(x)
    i = 0
    for constraint in block.constraints
        ∇f = view(J, (i+1):length(J))
        i += _eval_sparse_gradient(∇f, constraint, values)
    end
    return
end

function MOI.hessian_lagrangian_structure(
    block::QPBlockData,
    columns = Base.OneTo(typemax(Int)),
)
    H = Tuple{Int,Int}[]
    _append_sparse_hessian_structure!(block.objective, H, columns)
    for constraint in block.constraints
        _append_sparse_hessian_structure!(constraint, H, columns)
    end
    return H
end

function MOI.eval_hessian_lagrangian(
    block::QPBlockData{T},
    H::AbstractVector{T},
    x::AbstractVector{T},
    σ::T,
    μ::AbstractVector{T},
) where {T}
    i = _eval_sparse_hessian(H, block.objective, σ, axes(x, 1))
    for (row, constraint) in enumerate(block.constraints)
        ∇²f = view(H, (i+1):length(H))
        i += _eval_sparse_hessian(∇²f, constraint, μ[row], axes(x, 1))
    end
    return
end

# The product functions below ACCUMULATE into their output vector, so that
# the contributions of several blocks (for example, the QP block, the
# vector-nonlinear-oracle constraints, and an `MOI.AbstractNLPEvaluator`) can
# be composed into the same output. This is why they are not methods of the
# corresponding `MOI.eval_...` functions, whose contract is to store the
# result: `QPBlockData` is not an `MOI.AbstractNLPEvaluator`, so it does not
# have to define the same interface as evaluators.

function _add_Jv_product(
    f::MOI.ScalarAffineFunction{T},
    y::AbstractVector{T},
    x::AbstractVector{T},
    w::AbstractVector{T},
    i::Int,
)::Nothing where {T}
    for term in f.terms
        if checkbounds(Bool, x, term.variable.value)
            y[i] += term.coefficient * w[term.variable.value]
        end
    end
    return
end

function _add_Jv_product(
    f::MOI.ScalarQuadraticFunction{T},
    y::AbstractVector{T},
    x::AbstractVector{T},
    w::AbstractVector{T},
    i::Int,
)::Nothing where {T}
    for term in f.affine_terms
        if checkbounds(Bool, x, term.variable.value)
            y[i] += term.coefficient * w[term.variable.value]
        end
    end
    for term in f.quadratic_terms
        if checkbounds(Bool, x, term.variable_1.value)
            v = x[term.variable_2]
            y[i] += term.coefficient * v * w[term.variable_1.value]
        end
        if term.variable_1 != term.variable_2 &&
           checkbounds(Bool, x, term.variable_2.value)
            v = x[term.variable_1]
            y[i] += term.coefficient * v * w[term.variable_2.value]
        end
    end
    return
end

function _add_Jtv_product(
    f::MOI.ScalarAffineFunction{T},
    y::AbstractVector{T},
    x::AbstractVector{T},
    w::AbstractVector{T},
    i::Int,
)::Nothing where {T}
    for term in f.terms
        if checkbounds(Bool, x, term.variable.value)
            y[term.variable.value] += term.coefficient * w[i]
        end
    end
    return
end

function _add_Jtv_product(
    f::MOI.ScalarQuadraticFunction{T},
    y::AbstractVector{T},
    x::AbstractVector{T},
    w::AbstractVector{T},
    i::Int,
)::Nothing where {T}
    for term in f.affine_terms
        if checkbounds(Bool, x, term.variable.value)
            y[term.variable.value] += term.coefficient * w[i]
        end
    end
    for term in f.quadratic_terms
        if checkbounds(Bool, x, term.variable_1.value)
            v = x[term.variable_2]
            y[term.variable_1.value] += term.coefficient * v * w[i]
        end
        if term.variable_1 != term.variable_2 &&
           checkbounds(Bool, x, term.variable_2.value)
            v = x[term.variable_1]
            y[term.variable_2.value] += term.coefficient * v * w[i]
        end
    end
    return
end

function _add_Hv_product(
    f::MOI.ScalarQuadraticFunction{T},
    H::AbstractVector{T},
    x::AbstractVector{T},
    v::AbstractVector{T},
    λ::T,
)::Nothing where {T}
    for term in f.quadratic_terms
        if !checkbounds(Bool, x, term.variable_1.value) ||
           !checkbounds(Bool, x, term.variable_2.value)
            continue
        end
        i, j = term.variable_1.value, term.variable_2.value
        H[i] += λ * term.coefficient * v[j]
        if i != j
            H[j] += λ * term.coefficient * v[i]
        end
    end
    return
end

function _add_Hv_product(
    ::MOI.ScalarAffineFunction{T},
    H::AbstractVector{T},
    x::AbstractVector{T},
    v::AbstractVector{T},
    λ::T,
) where {T}
    return nothing
end

# These are used to add the QP contribution on top of the NL contribution.

"""
    _add_constraint_jacobian_product(
        block::QPBlockData{T},
        y::AbstractVector{T},
        x::AbstractVector{T},
        w::AbstractVector{T},
    )::Nothing where {T}

Add to `y` the product of the Jacobian of the constraints of `block` at `x`
with `w`.

Unlike [`MOI.eval_constraint_jacobian_product`](@ref), this function
accumulates into `y` instead of storing the result, so that the contributions
of several blocks can be composed: the caller is responsible for zeroing `y`
before the first contribution.
"""
function _add_constraint_jacobian_product(
    block::QPBlockData{T},
    y::AbstractVector{T},
    x::AbstractVector{T},
    w::AbstractVector{T},
) where {T}
    values = _variable_values(x)
    for (i, constraint) in enumerate(block.constraints)
        _add_Jv_product(constraint, y, values, w, i)
    end
    return
end

"""
    _add_constraint_jacobian_transpose_product(
        block::QPBlockData{T},
        y::AbstractVector{T},
        x::AbstractVector{T},
        w::AbstractVector{T},
    )::Nothing where {T}

Add to `y` the product of the transpose of the Jacobian of the constraints of
`block` at `x` with `w`.

Unlike [`MOI.eval_constraint_jacobian_transpose_product`](@ref), this
function accumulates into `y` instead of storing the result, so that the
contributions of several blocks can be composed: the caller is responsible
for zeroing `y` before the first contribution.
"""
function _add_constraint_jacobian_transpose_product(
    block::QPBlockData{T},
    y::AbstractVector{T},
    x::AbstractVector{T},
    w::AbstractVector{T},
) where {T}
    values = _variable_values(x)
    for (i, constraint) in enumerate(block.constraints)
        _add_Jtv_product(constraint, y, values, w, i)
    end
    return
end

"""
    _add_hessian_lagrangian_product(
        block::QPBlockData{T},
        H::AbstractVector{T},
        x::AbstractVector{T},
        v::AbstractVector{T},
        σ::T,
        μ::AbstractVector{T},
    )::Nothing where {T}

Add to `H` the product of the Hessian of the Lagrangian of `block` at `x`,
with objective weight `σ` and constraint weights `μ`, with `v`.

Unlike [`MOI.eval_hessian_lagrangian_product`](@ref), this function
accumulates into `H` instead of storing the result, so that the contributions
of several blocks can be composed: the caller is responsible for zeroing `H`
before the first contribution.
"""
function _add_hessian_lagrangian_product(
    block::QPBlockData{T},
    H::AbstractVector{T},
    x::AbstractVector{T},
    v::AbstractVector{T},
    σ::T,
    μ::AbstractVector{T},
) where {T}
    _add_Hv_product(block.objective, H, x, v, σ)
    for (i, constraint) in enumerate(block.constraints)
        _add_Hv_product(constraint, H, x, v, μ[i])
    end
    return
end
