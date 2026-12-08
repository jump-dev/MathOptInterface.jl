# Copyright (c) 2017: Miles Lubin and contributors
# Copyright (c) 2017: Google Inc.
#
# Use of this source code is governed by an MIT-style license that can be found
# in the LICENSE.md file or at https://opensource.org/licenses/MIT.

# Where the objective of a `ModelWithQuad` currently lives.
@enum(_ObjectiveSink, _NONE, _QUAD, _INNER)

const _QPFunction{T} =
    Union{MOI.ScalarAffineFunction{T},MOI.ScalarQuadraticFunction{T}}

const _QPSet{T} =
    Union{MOI.LessThan{T},MOI.GreaterThan{T},MOI.EqualTo{T},MOI.Interval{T}}

"""
    ModelWithQuad{T,M}(
        qp::QPBlockData{T},
        inner::M;
        objective_sink::_ObjectiveSink = _NONE,
    ) where {T,M}

!!! warning
    This API is experimental. Until this message is removed, breaking changes
    may be introduced in any minor or patch release of MathOptInterface.

A model layer that owns the variables of the model, stores affine and
quadratic objectives and constraints in a [`QPBlockData`](@ref), and uses
the `inner` model, typically a [`Model`](@ref), for nonlinear functions.

`ModelWithQuad(inner)` and `ModelWithQuad{T}(inner)` create an empty
[`QPBlockData`](@ref), with `T` defaulting to `Float64`.

Add variables with `MOI.add_variable`: the layer guarantees that the variable
indices are `1:n`, like `MOI.Utilities.MatrixOfConstraints`. Add parameters
with `MOI.add_constrained_variable(model, ::MOI.Parameter)`. The inner model
owns these parameters and must give them indices distinct from the decision
variable columns `1:n`. Both blocks read their current values through MOI.

Add constraints with [`add_constraint`](@ref) or `MOI.add_constraint`, and
set the objective with [`set_objective`](@ref): affine and quadratic
functions are routed to the QP block, everything else to the inner model.
`objective_sink` records where the objective currently lives (`_NONE`,
`_QUAD` or `_INNER`).

Create the corresponding evaluator, [`EvaluatorWithQuad`](@ref), with
`Evaluator(model, backend)`, or construct it directly from an inner
`MOI.AbstractNLPEvaluator`. The rows of the QP block come first, followed by
the rows of the inner evaluator.
"""
mutable struct ModelWithQuad{T,M} <: MOI.ModelLike
    variables::MOI.Utilities.VariablesContainer{T}
    # The variables and the parameters, in the order they were added, as
    # `MOI.ListOfVariableIndices` requires.
    list_of_variable_indices::Vector{MOI.VariableIndex}
    qp::QPBlockData{T}
    inner::M
    objective_sink::_ObjectiveSink

    function ModelWithQuad{T}(
        qp::QPBlockData{T},
        inner::M;
        objective_sink::_ObjectiveSink = _NONE,
    ) where {T,M}
        return new{T,M}(
            MOI.Utilities.VariablesContainer{T}(),
            MOI.VariableIndex[],
            qp,
            inner,
            objective_sink,
        )
    end
end

function MOI.supports_incremental_interface(model::ModelWithQuad)
    return MOI.supports_incremental_interface(model.inner)
end

function MOI.copy_to(dest::ModelWithQuad, src::MOI.ModelLike)
    return MOI.Utilities.default_copy_to(dest, src)
end

function MOI.supports(model::ModelWithQuad, attr::MOI.AbstractModelAttribute)
    return MOI.supports(model.inner, attr)
end

# Both layers forward these model attributes unless they own the data.
# Other getters use MOI's fallbacks on the layer being queried.
const _InnerModelAttribute = Union{
    MOI.ConstraintBridgingCost,
    MOI.ListOfConstraintAttributesSet,
    MOI.ListOfConstraintIndices,
    MOI.ListOfModelAttributesSet,
    MOI.ListOfVariableAttributesSet,
    MOI.Name,
    MOI.NumberOfConstraints,
    MOI.ObjectiveSense,
    MOI.UserDefinedFunction,
    MOI.VariableBridgingCost,
}

function MOI.get(model::ModelWithQuad, attr::_InnerModelAttribute)
    return MOI.get(model.inner, attr)
end

# The QP layer handles these types without using any inner bridges.
function MOI.get(
    model::ModelWithQuad{T},
    attr::Union{
        MOI.VariableBridgingCost{MOI.Reals},
        MOI.VariableBridgingCost{<:_QPSet{T}},
        MOI.ConstraintBridgingCost{
            <:Union{MOI.VariableIndex,_QPFunction{T}},
            <:_QPSet{T},
        },
    },
) where {T}
    return MOI.get_fallback(model, attr)
end

function MOI.get(
    model::ModelWithQuad{T},
    attr::MOI.CanonicalConstraintFunction,
    ci::MOI.ConstraintIndex{F,S},
) where {T,F<:Union{MOI.VariableIndex,_QPFunction{T}},S<:_QPSet{T}}
    return MOI.get_fallback(model, attr, ci)
end

function MOI.set(model::ModelWithQuad, attr::MOI.AbstractModelAttribute, value)
    return MOI.set(model.inner, attr, value)
end

function MOI.supports(
    model::ModelWithQuad,
    attr::MOI.AbstractConstraintAttribute,
    CI::Type{<:MOI.ConstraintIndex},
)
    return MOI.supports(model.inner, attr, CI)
end

function MOI.is_empty(model::ModelWithQuad)
    return isempty(model.list_of_variable_indices) &&
           iszero(length(model.qp)) &&
           model.objective_sink == _NONE &&
           MOI.is_empty(model.inner)
end

function MOI.empty!(model::ModelWithQuad{T}) where {T}
    MOI.empty!(model.variables)
    empty!(model.list_of_variable_indices)
    MOI.empty!(model.inner)
    model.qp = QPBlockData{T}()
    model.objective_sink = _NONE
    return
end

function ModelWithQuad{T}(inner) where {T}
    return ModelWithQuad{T}(QPBlockData{T}(), inner)
end

ModelWithQuad(inner) = ModelWithQuad{Float64}(inner)

# The variables and the parameters.

function MOI.add_variable(model::ModelWithQuad)
    x = MOI.add_variable(model.variables)
    push!(model.list_of_variable_indices, x)
    return x
end

function MOI.supports_constraint(
    ::ModelWithQuad{T},
    ::Type{MOI.VariableIndex},
    ::Type{<:_QPSet{T}},
) where {T}
    return true
end

function MOI.supports(
    ::ModelWithQuad{T},
    ::MOI.ConstraintDualStart,
    ::Type{<:MOI.ConstraintIndex{F,S}},
) where {T,F<:_QPFunction{T},S<:_QPSet{T}}
    return true
end

function MOI.add_constraint(
    model::ModelWithQuad,
    x::MOI.VariableIndex,
    set::_QPSet,
)
    return MOI.add_constraint(model.variables, x, set)
end

function MOI.is_valid(
    model::ModelWithQuad,
    ci::MOI.ConstraintIndex{MOI.VariableIndex,<:_QPSet},
)
    return MOI.is_valid(model.variables, ci)
end

function MOI.get(
    model::ModelWithQuad,
    attr::Union{
        MOI.NumberOfConstraints{MOI.VariableIndex,<:_QPSet},
        MOI.ListOfConstraintIndices{MOI.VariableIndex,<:_QPSet},
    },
)
    return MOI.get(model.variables, attr)
end

function MOI.get(
    model::ModelWithQuad,
    attr::Union{MOI.ConstraintFunction,MOI.ConstraintSet},
    ci::MOI.ConstraintIndex{MOI.VariableIndex,<:_QPSet},
)
    return MOI.get(model.variables, attr, ci)
end

function MOI.set(
    model::ModelWithQuad,
    attr::MOI.ConstraintSet,
    ci::MOI.ConstraintIndex{MOI.VariableIndex,S},
    set::S,
) where {S<:_QPSet}
    return MOI.set(model.variables, attr, ci, set)
end

function MOI.delete(
    model::ModelWithQuad{T},
    ci::MOI.ConstraintIndex{MOI.VariableIndex,<:_QPSet{T}},
) where {T}
    return MOI.delete(model.variables, ci)
end

function MOI.add_constrained_variable(
    model::ModelWithQuad{T},
    set::MOI.Parameter{T},
) where {T}
    x, ci = MOI.add_constrained_variable(model.inner, set)
    push!(model.list_of_variable_indices, x)
    return x, ci
end

function MOI.supports_add_constrained_variable(
    model::ModelWithQuad{T},
    S::Type{MOI.Parameter{T}},
) where {T}
    return MOI.supports_add_constrained_variable(model.inner, S)
end

function MOI.get(model::ModelWithQuad, ::MOI.NumberOfVariables)
    return length(model.list_of_variable_indices)
end

function MOI.get(model::ModelWithQuad, ::MOI.ListOfVariableIndices)
    return model.list_of_variable_indices
end

function MOI.is_valid(model::ModelWithQuad{T}, x::MOI.VariableIndex) where {T}
    return MOI.is_valid(model.variables, x) ||
           MOI.is_valid(model.inner, _ParameterConstraint{T}(x.value))
end

function MOI.supports_constraint(
    model::ModelWithQuad,
    F::Type{<:MOI.AbstractFunction},
    S::Type{<:MOI.AbstractSet},
)
    return MOI.supports_constraint(model.inner, F, S)
end

function MOI.add_constraint(
    model::ModelWithQuad,
    func::MOI.AbstractFunction,
    set::MOI.AbstractSet,
)
    return MOI.add_constraint(model.inner, func, set)
end

function MOI.is_valid(model::ModelWithQuad, ci::MOI.ConstraintIndex)
    return MOI.is_valid(model.inner, ci)
end

function MOI.get(
    model::ModelWithQuad,
    attr::MOI.AbstractConstraintAttribute,
    ci::MOI.ConstraintIndex,
)
    return MOI.get(model.inner, attr, ci)
end

function MOI.set(
    model::ModelWithQuad,
    attr::MOI.AbstractConstraintAttribute,
    ci::MOI.ConstraintIndex,
    value,
)
    return MOI.set(model.inner, attr, ci, value)
end

"""
    Base.length(model::ModelWithQuad)

The number of affine and quadratic constraint rows of `model`, which come
before the rows of the inner model in the corresponding evaluator.
"""
Base.length(model::ModelWithQuad) = length(model.qp)

MOI.Utilities.variable_bounds(model::ModelWithQuad) = model.variables
function MOI.Utilities.rows(
    ::ModelWithQuad{T},
    ci::MOI.ConstraintIndex{F,S},
) where {T,F<:_QPFunction{T},S<:_QPSet{T}}
    return ci.value
end

function MOI.Utilities.rows(model::ModelWithQuad, ci::MOI.ConstraintIndex)
    return length(model.qp) .+ MOI.Utilities.rows(model.inner, ci)
end

function MOI.Utilities.constraint_bounds(model::ModelWithQuad{T}) where {T}
    inner = MOI.Utilities.constraint_bounds(model.inner)
    return MOI.Utilities.Hyperrectangle(
        vcat(model.qp.g_L, inner.lower),
        vcat(model.qp.g_U, inner.upper),
    )
end

function constraint_dual_starts(model::ModelWithQuad)
    return vcat(model.qp.mult_g, constraint_dual_starts(model.inner))
end

# Methods forwarded to the inner model.

function add_parameter(model::ModelWithQuad, value::Real)
    return add_parameter(model.inner, value)
end

add_expression(model::ModelWithQuad, expr) = add_expression(model.inner, expr)

Base.getindex(model::ModelWithQuad, index::ExpressionIndex) = model.inner[index]

function register_operator(
    model::ModelWithQuad,
    op::Symbol,
    nargs::Int,
    f::Function...,
)
    return register_operator(model.inner, op, nargs, f...)
end

function MOI.is_valid(model::ModelWithQuad, index::ConstraintIndex)
    return MOI.is_valid(model.inner, index)
end

function MOI.get(
    model::ModelWithQuad,
    attr::MOI.ListOfSupportedNonlinearOperators,
)
    return MOI.get(model.inner, attr)
end

function _check_variable_indices(model::ModelWithQuad, x::MOI.VariableIndex)
    return MOI.throw_if_not_valid(model, x)
end

function _check_variable_indices(
    model::ModelWithQuad,
    f::MOI.ScalarAffineFunction,
)
    for term in f.terms
        MOI.throw_if_not_valid(model, term.variable)
    end
    return
end

function _check_variable_indices(
    model::ModelWithQuad,
    f::MOI.ScalarQuadraticFunction,
)
    for term in f.affine_terms
        MOI.throw_if_not_valid(model, term.variable)
    end
    for term in f.quadratic_terms
        MOI.throw_if_not_valid(model, term.variable_1)
        MOI.throw_if_not_valid(model, term.variable_2)
    end
    return
end

# The objective.

function set_objective(
    model::ModelWithQuad{T},
    obj::Union{
        MOI.VariableIndex,
        MOI.ScalarAffineFunction{T},
        MOI.ScalarQuadraticFunction{T},
    },
) where {T}
    _check_variable_indices(model, obj)
    MOI.set(model.qp, MOI.ObjectiveFunction{typeof(obj)}(), obj)
    set_objective(model.inner, nothing)
    model.objective_sink = _QUAD
    if MOI.get(model, MOI.ObjectiveSense()) == MOI.FEASIBILITY_SENSE
        MOI.set(model, MOI.ObjectiveSense(), MOI.MIN_SENSE)
    end
    return
end

function set_objective(model::ModelWithQuad{T}, obj) where {T}
    F = MOI.ScalarAffineFunction{T}
    MOI.set(model.qp, MOI.ObjectiveFunction{F}(), zero(F))
    if obj === nothing || !(obj isa MOI.AbstractFunction)
        set_objective(model.inner, nothing)
        obj === nothing || set_objective(model.inner, obj)
    else
        MOI.set(model.inner, MOI.ObjectiveFunction{typeof(obj)}(), obj)
    end
    model.objective_sink = obj === nothing ? _NONE : _INNER
    if obj !== nothing &&
       MOI.get(model, MOI.ObjectiveSense()) == MOI.FEASIBILITY_SENSE
        MOI.set(model, MOI.ObjectiveSense(), MOI.MIN_SENSE)
    end
    return
end

function MOI.supports(
    ::ModelWithQuad{T},
    ::MOI.ObjectiveFunction{F},
) where {
    T,
    F<:Union{
        MOI.VariableIndex,
        MOI.ScalarAffineFunction{T},
        MOI.ScalarQuadraticFunction{T},
    },
}
    return true
end

function MOI.set(
    model::ModelWithQuad,
    ::MOI.ObjectiveFunction{F},
    f::F,
) where {F}
    sense = MOI.get(model, MOI.ObjectiveSense())
    set_objective(model, f)
    MOI.set(model, MOI.ObjectiveSense(), sense)
    return
end

function MOI.get(model::ModelWithQuad, attr::MOI.ObjectiveFunctionType)
    if model.objective_sink == _QUAD
        return MOI.get(model.qp, attr)
    elseif model.objective_sink == _INNER
        return MOI.get(model.inner, attr)
    end
    return MOI.get(model.qp, attr)
end

function MOI.get(model::ModelWithQuad, attr::MOI.ObjectiveFunction{F}) where {F}
    if model.objective_sink == _INNER
        return MOI.get(model.inner, attr)
    end
    return MOI.get(model.qp, attr)
end

# The affine and quadratic constraints. The MOI attribute methods are
# forwarded to the QP block, which implements them.

function MOI.supports_constraint(
    ::ModelWithQuad{T},
    ::Type{<:_QPFunction{T}},
    ::Type{<:_QPSet{T}},
) where {T}
    return true
end

function add_constraint(
    model::ModelWithQuad{T},
    func::_QPFunction{T},
    set::_QPSet{T},
) where {T}
    return MOI.add_constraint(model, func, set)
end

function add_constraint(model::ModelWithQuad, func, set)
    return add_constraint(model.inner, func, set)
end

function MOI.add_constraint(
    model::ModelWithQuad{T},
    func::_QPFunction{T},
    set::_QPSet{T},
) where {T}
    _check_variable_indices(model, func)
    return MOI.add_constraint(model.qp, func, set)
end

function MOI.get(model::ModelWithQuad, attr::MOI.ListOfConstraintTypesPresent)
    types = MOI.get(model.variables, attr)
    append!(types, MOI.get(model.qp, attr))
    append!(types, MOI.get(model.inner, attr))
    return unique!(types)
end

function MOI.is_valid(
    model::ModelWithQuad{T},
    ci::MOI.ConstraintIndex{F,S},
) where {T,F<:_QPFunction{T},S<:_QPSet{T}}
    return MOI.is_valid(model.qp, ci)
end

function MOI.get(
    model::ModelWithQuad{T},
    attr::Union{MOI.ListOfConstraintIndices{F,S},MOI.NumberOfConstraints{F,S}},
) where {T,F<:_QPFunction{T},S<:_QPSet{T}}
    return MOI.get(model.qp, attr)
end

function MOI.get(
    model::ModelWithQuad{T},
    attr::Union{
        MOI.ConstraintFunction,
        MOI.ConstraintSet,
        MOI.ConstraintDualStart,
    },
    ci::MOI.ConstraintIndex{F,S},
) where {T,F<:_QPFunction{T},S<:_QPSet{T}}
    return MOI.get(model.qp, attr, ci)
end

function MOI.set(
    model::ModelWithQuad{T},
    attr::MOI.ConstraintSet,
    ci::MOI.ConstraintIndex{F,S},
    set::S,
) where {T,F<:_QPFunction{T},S<:_QPSet{T}}
    return MOI.set(model.qp, attr, ci, set)
end

function MOI.set(
    model::ModelWithQuad{T},
    attr::MOI.ConstraintDualStart,
    ci::MOI.ConstraintIndex{F,S},
    value,
) where {T,F<:_QPFunction{T},S<:_QPSet{T}}
    return MOI.set(model.qp, attr, ci, value)
end
