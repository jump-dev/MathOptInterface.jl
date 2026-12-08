# Copyright (c) 2017: Miles Lubin and contributors
# Copyright (c) 2017: Google Inc.
#
# Use of this source code is governed by an MIT-style license that can be found
# in the LICENSE.md file or at https://opensource.org/licenses/MIT.

module TestNonlinearModelWithQuad

using Test
import MathOptInterface as MOI

import MathOptInterface.Nonlinear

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

struct CustomNonlinearModel <: MOI.ModelLike
    values::Dict{Int64,Float64}
end

const ParameterConstraint =
    MOI.ConstraintIndex{MOI.VariableIndex,MOI.Parameter{Float64}}

function MOI.add_constrained_variable(
    model::CustomNonlinearModel,
    set::MOI.Parameter{Float64},
)
    i = -length(model.values) - 1
    model.values[i] = set.value
    return MOI.VariableIndex(i), ParameterConstraint(i)
end

function MOI.is_valid(model::CustomNonlinearModel, ci::ParameterConstraint)
    return haskey(model.values, ci.value)
end

function MOI.get(
    model::CustomNonlinearModel,
    ::MOI.ConstraintSet,
    ci::ParameterConstraint,
)
    return MOI.Parameter(model.values[ci.value])
end

function MOI.set(
    model::CustomNonlinearModel,
    ::MOI.ConstraintSet,
    ci::ParameterConstraint,
    set::MOI.Parameter{Float64},
)
    model.values[ci.value] = set.value
    return
end

function MOI.empty!(model::CustomNonlinearModel)
    empty!(model.values)
    return
end

Nonlinear.set_objective(::CustomNonlinearModel, ::Nothing) = nothing

MOI.get(::CustomNonlinearModel, ::MOI.ObjectiveSense) = MOI.MIN_SENSE

function test_custom_backend_parameters()
    inner = CustomNonlinearModel(Dict{Int64,Float64}())
    oracles = Nonlinear.ModelWithOracles(inner)
    model = Nonlinear.ModelWithQuad(oracles)
    for value in (2.0, 5.0)
        x = MOI.add_variable(model)
        p, cp = MOI.add_constrained_variable(model, MOI.Parameter(value))
        evaluator = Nonlinear.EvaluatorWithQuad(
            model,
            Nonlinear.Evaluator(
                Nonlinear.Model(),
                Nonlinear.SparseReverseMode(),
                [x],
            ),
        )
        point = Nonlinear._VariableValues(view([0.0, 3.0], 2:2), oracles)
        @test size(point) == (1,)
        @test collect(point) == [3.0]
        @test point[x] == 3.0
        @test point[p] == value
        @test_throws BoundsError point[p.value]
        @test p == MOI.VariableIndex(-1)
        @test MOI.is_valid(model, p)
        @test MOI.is_valid(model, cp)
        f = 1.0 * p * x + 1.0 * p * p
        MOI.add_constraint(model, f, MOI.EqualTo(0.0))
        Nonlinear.set_objective(model, f)
        MOI.initialize(evaluator, [:Grad, :Jac, :Hess])
        @test MOI.eval_objective(evaluator, [3.0]) == 3.0 * value + value^2
        @test MOI.jacobian_structure(evaluator) == [(1, 1)]
        @test isempty(MOI.hessian_lagrangian_structure(evaluator))
        MOI.set(model, MOI.ConstraintSet(), cp, MOI.Parameter(7.0))
        @test MOI.eval_objective(evaluator, [3.0]) == 70.0
        grad = zeros(1)
        MOI.eval_objective_gradient(evaluator, grad, [3.0])
        @test grad == [7.0]
        MOI.empty!(model)
        @test !MOI.is_valid(model, p)
        @test !MOI.is_valid(model, cp)
    end
    return
end

# A model with, in row order:
#   row 1 (quad layer, linear):    2x + 3y <= 4
#   row 2 (quad layer, quadratic): x^2 + xy + y in [0, 1]
#   row 3 (inner nlp):             sin(x) <= 0.5
# and the objective x^2 in the quad layer.
function _test_model()
    model = Nonlinear.ModelWithQuad(Nonlinear.Model())
    x = MOI.add_variable(model)
    y = MOI.add_variable(model)
    @test (x, y) == (MOI.VariableIndex(1), MOI.VariableIndex(2))
    @test MOI.is_valid(model, x) && !MOI.is_valid(model, MOI.VariableIndex(3))
    Nonlinear.set_objective(
        model,
        MOI.ScalarQuadraticFunction(
            [MOI.ScalarQuadraticTerm(2.0, x, x)],
            MOI.ScalarAffineTerm{Float64}[],
            0.0,
        ),
    )
    c1 = MOI.add_constraint(
        model,
        MOI.ScalarAffineFunction(
            [MOI.ScalarAffineTerm(2.0, x), MOI.ScalarAffineTerm(3.0, y)],
            0.0,
        ),
        MOI.LessThan(4.0),
    )
    @test c1 isa MOI.ConstraintIndex{
        MOI.ScalarAffineFunction{Float64},
        MOI.LessThan{Float64},
    }
    c2 = Nonlinear.add_constraint(
        model,
        MOI.ScalarQuadraticFunction(
            [
                MOI.ScalarQuadraticTerm(2.0, x, x),
                MOI.ScalarQuadraticTerm(1.0, x, y),
            ],
            [MOI.ScalarAffineTerm(1.0, y)],
            0.0,
        ),
        MOI.Interval(0.0, 1.0),
    )
    c3 = Nonlinear.add_constraint(model, :(sin($x)), MOI.LessThan(0.5))
    @test c3 isa Nonlinear.ConstraintIndex
    @test length(model) == 2
    return model, x, y
end

function test_evaluator_with_quad()
    model, x, y = _test_model()
    d = Nonlinear.Evaluator(model, Nonlinear.SparseReverseMode())
    @test d isa Nonlinear.EvaluatorWithQuad
    @test d.inner isa Nonlinear.Evaluator
    @test MOI.features_available(d) == [:Grad, :Jac, :JacVec, :Hess, :HessVec]
    MOI.initialize(d, [:Grad, :Jac, :Hess])
    xv = [1.0, 2.0]  # x = 1, y = 2
    @test MOI.eval_objective(d, xv) == 1.0
    grad = fill(NaN, 2)
    MOI.eval_objective_gradient(d, grad, xv)
    @test grad == [2.0, 0.0]
    g = fill(NaN, 3)
    MOI.eval_constraint(d, g, xv)
    @test g ≈ [8.0, 5.0, sin(1.0)]
    # Jacobian: accumulate the sparse entries into a dense matrix.
    J_structure = MOI.jacobian_structure(d)
    J_values = fill(NaN, length(J_structure))
    MOI.eval_constraint_jacobian(d, J_values, xv)
    J = zeros(3, 2)
    for ((row, col), value) in zip(J_structure, J_values)
        J[row, col] += value
    end
    @test J ≈ [
        2.0 3.0
        4.0 2.0
        cos(1.0) 0.0
    ]
    # Hessian of the Lagrangian: accumulate into a dense matrix.
    H_structure = MOI.hessian_lagrangian_structure(d)
    σ, μ = 2.0, [10.0, 100.0, 1_000.0]
    H_values = fill(NaN, length(H_structure))
    MOI.eval_hessian_lagrangian(d, H_values, xv, σ, μ)
    H = zeros(2, 2)
    for ((row, col), value) in zip(H_structure, H_values)
        H[row, col] += value
    end
    # σ * ∇²(x^2) + μ₂ * ∇²(x^2 + xy) + μ₃ * ∇²(sin(x))
    @test H[1, 1] ≈ 2σ + 2 * μ[2] - sin(1.0) * μ[3]
    @test H[1, 2] + H[2, 1] ≈ μ[2]
    @test H[2, 2] ≈ 0.0
    block = MOI.NLPBlockData(d)
    @test block.has_objective
    @test block.constraint_bounds == [
        MOI.NLPBoundsPair(-Inf, 4.0),
        MOI.NLPBoundsPair(0.0, 1.0),
        MOI.NLPBoundsPair(-Inf, 0.5),
    ]
    return
end

function test_evaluator_products()
    model, x, y = _test_model()
    d = Nonlinear.Evaluator(model, Nonlinear.SparseReverseMode())
    MOI.initialize(d, [:Grad, :Jac, :JacVec, :Hess, :HessVec])
    xv = [1.0, 2.0]
    # Dense Jacobian from the sparse callback, as the reference.
    J_structure = MOI.jacobian_structure(d)
    J_values = fill(NaN, length(J_structure))
    MOI.eval_constraint_jacobian(d, J_values, xv)
    J = zeros(3, 2)
    for ((row, col), value) in zip(J_structure, J_values)
        J[row, col] += value
    end
    w = [1.0, -2.0]
    Jv = fill(NaN, 3)
    MOI.eval_constraint_jacobian_product(d, Jv, xv, w)
    @test Jv ≈ J * w
    u = [1.0, -1.0, 2.0]
    Jtv = fill(NaN, 2)
    MOI.eval_constraint_jacobian_transpose_product(d, Jtv, xv, u)
    @test Jtv ≈ J' * u
    # Dense Hessian of the Lagrangian, as the reference.
    H_structure = MOI.hessian_lagrangian_structure(d)
    σ, μ = 2.0, [10.0, 100.0, 1_000.0]
    H_values = fill(NaN, length(H_structure))
    MOI.eval_hessian_lagrangian(d, H_values, xv, σ, μ)
    H = zeros(2, 2)
    for ((row, col), value) in zip(H_structure, H_values)
        H[row, col] += value
        if row != col
            H[col, row] += value
        end
    end
    v = [1.0, -3.0]
    Hv = fill(NaN, 2)
    MOI.eval_hessian_lagrangian_product(d, Hv, xv, v, σ, μ)
    @test Hv ≈ H * v
    return
end

struct EmptyInnerEvaluator <: MOI.AbstractNLPEvaluator end

function test_objective_sink_switching()
    model = Nonlinear.ModelWithQuad(Nonlinear.Model())
    x = MOI.add_variable(model)
    wrapped = Nonlinear.EvaluatorWithQuad(model, EmptyInnerEvaluator())
    @test !MOI.NLPBlockData(wrapped).has_objective
    @test model.objective_sink == Nonlinear._NONE
    f = MOI.ScalarQuadraticFunction(
        [MOI.ScalarQuadraticTerm(2.0, x, x)],
        MOI.ScalarAffineTerm{Float64}[],
        0.0,
    )
    Nonlinear.set_objective(model, f)
    @test model.objective_sink == Nonlinear._QUAD
    @test MOI.get(model, MOI.ObjectiveFunctionType()) ==
          MOI.ScalarQuadraticFunction{Float64}
    @test MOI.get(model, MOI.ObjectiveFunction{typeof(f)}()) ≈ f
    d = Nonlinear.Evaluator(model, Nonlinear.SparseReverseMode())
    MOI.initialize(d, [:Grad, :Jac, :Hess])
    @test MOI.eval_objective(d, [3.0]) == 9.0
    @test MOI.NLPBlockData(d).has_objective
    # Switch to a nonlinear objective: the quadratic objective must be
    # cleared, including its Hessian entries.
    Nonlinear.set_objective(model, :(sin($x)))
    @test model.objective_sink == Nonlinear._INNER
    @test MOI.NLPBlockData(wrapped).has_objective
    d = Nonlinear.Evaluator(model, Nonlinear.SparseReverseMode())
    MOI.initialize(d, [:Grad, :Jac, :Hess])
    @test MOI.eval_objective(d, [3.0]) == sin(3.0)
    grad = fill(NaN, 1)
    MOI.eval_objective_gradient(d, grad, [3.0])
    @test grad ≈ [cos(3.0)]
    @test MOI.NLPBlockData(d).has_objective
    H_structure = MOI.hessian_lagrangian_structure(d)
    H = fill(NaN, length(H_structure))
    MOI.eval_hessian_lagrangian(d, H, [3.0], 1.0, Float64[])
    @test sum(H) ≈ -sin(3.0)
    # Switch to a linear objective, and then remove it.
    g = MOI.ScalarAffineFunction([MOI.ScalarAffineTerm(2.0, x)], 1.0)
    Nonlinear.set_objective(model, g)
    @test model.objective_sink == Nonlinear._QUAD
    d = Nonlinear.Evaluator(model, Nonlinear.SparseReverseMode())
    MOI.initialize(d, [:Grad, :Jac])
    @test MOI.eval_objective(d, [3.0]) == 7.0
    grad = fill(NaN, 1)
    MOI.eval_objective_gradient(d, grad, [3.0])
    @test grad == [2.0]
    Nonlinear.set_objective(model, nothing)
    @test model.objective_sink == Nonlinear._NONE
    d = Nonlinear.Evaluator(model, Nonlinear.SparseReverseMode())
    MOI.initialize(d, [:Grad, :Jac])
    @test MOI.eval_objective(d, [3.0]) == 0.0
    grad = fill(NaN, 1)
    MOI.eval_objective_gradient(d, grad, [3.0])
    @test grad == [0.0]
    @test !MOI.NLPBlockData(d).has_objective
    return
end

function test_quad_parameters()
    model = Nonlinear.ModelWithQuad(Nonlinear.Model())
    x = MOI.add_variable(model)
    p, cp = MOI.add_constrained_variable(model, MOI.Parameter(5.0))
    @test MOI.is_valid(model, p) && MOI.is_valid(model, cp)
    @test MOI.get(model, MOI.ConstraintFunction(), cp) == p
    @test MOI.get(model, MOI.ConstraintSet(), cp) == MOI.Parameter(5.0)
    F, S = MOI.VariableIndex, MOI.Parameter{Float64}
    @test MOI.get(model, MOI.NumberOfConstraints{F,S}()) == 1
    @test MOI.get(model, MOI.ListOfConstraintIndices{F,S}()) == [cp]
    @test MOI.get(model.inner, MOI.NumberOfVariables()) == 1
    @test MOI.get(model.inner, MOI.ListOfVariableIndices()) == [p]
    @test MOI.is_valid(model.inner, p)
    @test !MOI.is_valid(model.inner, x)
    invalid = typeof(cp)(x.value)
    @test !MOI.is_valid(model, invalid)
    @test_throws MOI.InvalidIndex(invalid) MOI.get(
        model,
        MOI.ConstraintSet(),
        invalid,
    )
    @test_throws MOI.InvalidIndex(invalid) MOI.get(
        model,
        MOI.ConstraintFunction(),
        invalid,
    )
    @test_throws MOI.InvalidIndex(invalid) MOI.set(
        model,
        MOI.ConstraintSet(),
        invalid,
        MOI.Parameter(1.0),
    )
    # `ListOfVariableIndices` is in the order of creation, parameters
    # included.
    @test MOI.get(model, MOI.NumberOfVariables()) == 2
    @test MOI.get(model, MOI.ListOfVariableIndices()) == [x, p]
    let model = Nonlinear.ModelWithQuad(Nonlinear.Model())
        q, _ = MOI.add_constrained_variable(model, MOI.Parameter(1.0))
        z = MOI.add_variable(model)
        @test MOI.get(model, MOI.ListOfVariableIndices()) == [q, z]
    end
    Nonlinear.add_constraint(
        model,
        MOI.ScalarAffineFunction(
            [MOI.ScalarAffineTerm(2.0, x), MOI.ScalarAffineTerm(3.0, p)],
            0.0,
        ),
        MOI.LessThan(10.0),
    )
    Nonlinear.add_constraint(
        model,
        MOI.ScalarQuadraticFunction(
            [MOI.ScalarQuadraticTerm(1.0, p, x)],
            MOI.ScalarAffineTerm{Float64}[],
            0.0,
        ),
        MOI.LessThan(10.0),
    )
    d = Nonlinear.Evaluator(model, Nonlinear.SparseReverseMode())
    MOI.initialize(d, [:Grad, :Jac, :Hess])
    g = fill(NaN, 2)
    MOI.eval_constraint(d, g, [1.0])
    @test g == [2.0 * 1.0 + 3.0 * 5.0, 5.0 * 1.0]
    # Parameters never appear in the Jacobian or Hessian structure.
    @test MOI.jacobian_structure(d) == [(1, 1), (2, 1)]
    J = fill(NaN, 2)
    MOI.eval_constraint_jacobian(d, J, [1.0])
    @test J == [2.0, 5.0]
    @test isempty(MOI.hessian_lagrangian_structure(d))
    # Updating the parameter value must be visible without re-initializing.
    MOI.set(model, MOI.ConstraintSet(), cp, MOI.Parameter(7.0))
    MOI.eval_constraint(d, g, [1.0])
    @test g == [2.0 * 1.0 + 3.0 * 7.0, 7.0 * 1.0]
    # The Hessian and the products skip the terms with a parameter: the
    # second constraint, `p * x`, has no entry.
    @test isempty(MOI.hessian_lagrangian_structure(d))
    H = Float64[]
    MOI.eval_hessian_lagrangian(d, H, [1.0], 1.0, [1.0, 1.0])
    Jv = fill(NaN, 2)
    MOI.eval_constraint_jacobian_product(d, Jv, [1.0], [1.5])
    @test Jv == [2.0 * 1.5, 7.0 * 1.5]
    Jtv = fill(NaN, 1)
    MOI.eval_constraint_jacobian_transpose_product(d, Jtv, [1.0], [1.0, 1.0])
    @test Jtv == [2.0 + 7.0]
    Hv = fill(NaN, 1)
    MOI.eval_hessian_lagrangian_product(d, Hv, [1.0], [1.5], 1.0, [1.0, 1.0])
    @test Hv == [0.0]
    # The inner model parses parameters inside embedded affine and quadratic
    # functions without modifying the input.
    aff = MOI.ScalarAffineFunction(
        [MOI.ScalarAffineTerm(3.0, p), MOI.ScalarAffineTerm(1.0, x)],
        0.0,
    )
    snf = MOI.ScalarNonlinearFunction(:sqrt, Any[aff])
    Nonlinear.add_constraint(model, snf, MOI.LessThan(10.0))
    @test only(snf.args) === aff
    # An affine subfunction containing only decision variables.
    Nonlinear.add_constraint(
        model,
        MOI.ScalarNonlinearFunction(
            :sqrt,
            Any[MOI.ScalarAffineFunction([MOI.ScalarAffineTerm(1.0, x)], 0.0)],
        ),
        MOI.LessThan(10.0),
    )
    # Quadratic subfunctions with and without parameters.
    q_p = MOI.ScalarQuadraticFunction(
        [MOI.ScalarQuadraticTerm(2.0, p, x)],
        MOI.ScalarAffineTerm{Float64}[],
        0.0,
    )
    Nonlinear.add_constraint(
        model,
        MOI.ScalarNonlinearFunction(:sqrt, Any[q_p]),
        MOI.LessThan(30.0),
    )
    q_x = MOI.ScalarQuadraticFunction(
        [MOI.ScalarQuadraticTerm(2.0, x, x)],
        MOI.ScalarAffineTerm{Float64}[],
        0.0,
    )
    Nonlinear.add_constraint(
        model,
        MOI.ScalarNonlinearFunction(:sqrt, Any[q_x]),
        MOI.LessThan(30.0),
    )
    # A nonlinear constraint and objective mentioning the parameter and the
    # variable directly.
    Nonlinear.add_constraint(
        model,
        MOI.ScalarNonlinearFunction(:+, Any[x, p]),
        MOI.LessThan(20.0),
    )
    Nonlinear.set_objective(model, MOI.ScalarNonlinearFunction(:*, Any[p, x]))
    d = Nonlinear.Evaluator(model, Nonlinear.SparseReverseMode())
    MOI.initialize(d, [:Grad, :Jac])
    g = fill(NaN, 7)
    MOI.eval_constraint(d, g, [1.0])
    @test g ≈ [
        2.0 + 3.0 * 7.0,
        7.0,
        sqrt(3.0 * 7.0 + 1.0),
        1.0,
        sqrt(2.0 * 7.0),
        1.0,
        1.0 + 7.0,
    ]
    @test MOI.eval_objective(d, [1.5]) == 7.0 * 1.5
    return
end

function test_standalone_qp_block()
    qp = Nonlinear.QPBlockData{Float32}()
    x = MOI.VariableIndex(1)
    f = 2.0f0 * x * x
    MOI.set(qp, MOI.ObjectiveFunction{typeof(f)}(), f)
    @test MOI.eval_objective(qp, Float32[3]) == 18.0f0
    @test MOI.hessian_lagrangian_structure(qp) == [(1, 1)]
    return
end

function test_unsupported_objective_preserves_qp_objective()
    model = Nonlinear.ModelWithQuad(Nonlinear.Model())
    x = MOI.add_variable(model)
    attr = MOI.ObjectiveFunction{MOI.ScalarAffineFunction{Float64}}()
    f = 2.0 * x
    MOI.set(model, attr, f)
    unsupported = MOI.ObjectiveFunction{MOI.ScalarAffineFunction{Int}}()
    @test_throws MOI.UnsupportedAttribute(unsupported) MOI.set(
        model,
        unsupported,
        2 * x,
    )
    @test MOI.get(model, attr) ≈ f
    return
end

function test_invalid_qp_variable_indices()
    model = Nonlinear.ModelWithQuad(Nonlinear.Model())
    x = MOI.add_variable(model)
    p, _ = MOI.add_constrained_variable(model, MOI.Parameter(2.0))
    invalid_x = MOI.VariableIndex(x.value + 1)
    invalid_p = MOI.VariableIndex(p.value + 1)
    attr = MOI.ObjectiveFunction{MOI.VariableIndex}()
    MOI.set(model, attr, x)
    @test_throws MOI.InvalidIndex(invalid_x) MOI.set(model, attr, invalid_x)
    for (invalid, f) in (
        (invalid_x, 1.0 * invalid_x),
        (invalid_x, 1.0 * x * x + invalid_x),
        (invalid_p, 1.0 * invalid_p * x),
        (invalid_p, 1.0 * x * invalid_p),
    )
        err = MOI.InvalidIndex(invalid)
        @test_throws err MOI.add_constraint(model, f, MOI.LessThan(1.0))
        @test_throws err Nonlinear.add_constraint(model, f, MOI.LessThan(1.0))
        @test_throws err MOI.set(model, MOI.ObjectiveFunction{typeof(f)}(), f)
    end
    @test isempty(MOI.Utilities.constraint_bounds(model).lower)
    @test MOI.get(model, attr) == x
    return
end

function test_attribute_forwarding()
    model = Nonlinear.ModelWithQuad(Nonlinear.Model())
    x = MOI.add_variable(model)
    F, S = MOI.ScalarAffineFunction{Float64}, MOI.GreaterThan{Float64}
    f = MOI.ScalarAffineFunction([MOI.ScalarAffineTerm(1.0, x)], 0.0)
    ci = MOI.add_constraint(model, f, MOI.GreaterThan(1.0))
    @test MOI.is_valid(model, ci)
    @test !MOI.is_valid(model, typeof(ci)(ci.value + 1))
    @test MOI.get(model, MOI.NumberOfConstraints{F,S}()) == 1
    @test MOI.get(model, MOI.ListOfConstraintIndices{F,S}()) == [ci]
    @test (F, S) in MOI.get(model, MOI.ListOfConstraintTypesPresent())
    @test MOI.get(model, MOI.ConstraintFunction(), ci) ≈ f
    @test MOI.get(model, MOI.ConstraintSet(), ci) == MOI.GreaterThan(1.0)
    MOI.set(model, MOI.ConstraintSet(), ci, MOI.GreaterThan(2.0))
    @test MOI.get(model, MOI.ConstraintSet(), ci) == MOI.GreaterThan(2.0)
    @test MOI.get(model, MOI.ConstraintDualStart(), ci) === nothing
    MOI.set(model, MOI.ConstraintDualStart(), ci, 1.5)
    @test MOI.get(model, MOI.ConstraintDualStart(), ci) == 1.5
    # Nonlinear-model forwarding
    p = Nonlinear.add_parameter(model, 2.0)
    @test p isa Nonlinear.ParameterIndex
    ex = Nonlinear.add_expression(model, :($p * $x))
    @test model[ex] isa Nonlinear.Expression
    Nonlinear.register_operator(model, :my_square, 1, z -> z^2)
    ops = MOI.get(model, MOI.ListOfSupportedNonlinearOperators())
    @test :my_square in ops
    c = Nonlinear.add_constraint(model, :(my_square($ex)), MOI.LessThan(1.0))
    @test MOI.is_valid(model, c)
    d = Nonlinear.Evaluator(model, Nonlinear.SparseReverseMode())
    MOI.initialize(d, [:Grad, :Jac])
    g = fill(NaN, 2)
    MOI.eval_constraint(d, g, [3.0])
    @test g == [3.0, 36.0]
    return
end

function test_qp_attribute_types()
    model = Nonlinear.ModelWithQuad(Nonlinear.Model())
    x = MOI.add_variable(model)
    y = MOI.add_variable(model)
    Nonlinear.set_objective(model, x)
    @test MOI.get(model, MOI.ObjectiveFunctionType()) == MOI.VariableIndex
    @test MOI.get(model, MOI.ObjectiveFunction{MOI.VariableIndex}()) == x
    F = MOI.ScalarAffineFunction{Float64}
    f = MOI.ScalarAffineFunction([MOI.ScalarAffineTerm(1.0, x)], 0.0)
    q = MOI.ScalarQuadraticFunction(
        [MOI.ScalarQuadraticTerm(2.0, x, y)],
        MOI.ScalarAffineTerm{Float64}[],
        0.0,
    )
    c1 = MOI.add_constraint(model, f, MOI.LessThan(1.0))
    c2 = MOI.add_constraint(model, f, MOI.EqualTo(2.0))
    c3 = MOI.add_constraint(model, f, MOI.Interval(3.0, 4.0))
    c4 = MOI.add_constraint(model, q, MOI.GreaterThan(5.0))
    @test MOI.get(model, MOI.ConstraintSet(), c1) == MOI.LessThan(1.0)
    @test MOI.get(model, MOI.ConstraintSet(), c2) == MOI.EqualTo(2.0)
    @test MOI.get(model, MOI.ConstraintSet(), c3) == MOI.Interval(3.0, 4.0)
    @test MOI.get(model, MOI.ConstraintSet(), c4) == MOI.GreaterThan(5.0)
    for (S, ci) in [
        (MOI.LessThan{Float64}, c1),
        (MOI.EqualTo{Float64}, c2),
        (MOI.Interval{Float64}, c3),
    ]
        @test MOI.get(model, MOI.ListOfConstraintIndices{F,S}()) == [ci]
        @test MOI.get(model, MOI.NumberOfConstraints{F,S}()) == 1
    end
    Q = MOI.ScalarQuadraticFunction{Float64}
    S = MOI.GreaterThan{Float64}
    c5 = MOI.add_constraint(model, f, MOI.GreaterThan(6.0))
    @test MOI.get(model, MOI.ListOfConstraintIndices{Q,S}()) == [c4]
    @test MOI.get(model, MOI.ListOfConstraintIndices{F,S}()) == [c5]
    # The gradient of a quadratic objective with affine and off-diagonal
    # terms.
    g = MOI.ScalarQuadraticFunction(
        [
            MOI.ScalarQuadraticTerm(2.0, x, x),
            MOI.ScalarQuadraticTerm(1.0, x, y),
        ],
        [MOI.ScalarAffineTerm(3.0, x)],
        0.0,
    )
    Nonlinear.set_objective(model, g)
    d = Nonlinear.Evaluator(model, Nonlinear.SparseReverseMode())
    MOI.initialize(d, [:Grad, :Jac])
    xv = [1.0, 2.0]
    @test MOI.eval_objective(d, xv) == 1.0 + 2.0 + 3.0
    grad = fill(NaN, 2)
    MOI.eval_objective_gradient(d, grad, xv)
    @test grad == [2.0 * 1.0 + 2.0 + 3.0, 1.0]
    return
end

function test_quad_only_with_empty_inner()
    @test MOI.supports_incremental_interface(Nonlinear.Model())
    model = Nonlinear.ModelWithQuad(Nonlinear.Model())
    @test MOI.supports_incremental_interface(model)
    x = MOI.add_variable(model)
    Nonlinear.add_constraint(
        model,
        MOI.ScalarAffineFunction([MOI.ScalarAffineTerm(1.0, x)], 0.0),
        MOI.GreaterThan(1.0),
    )
    d = Nonlinear.Evaluator(model, Nonlinear.SparseReverseMode())
    MOI.initialize(d, [:Grad, :Jac, :Hess])
    g = fill(NaN, 1)
    MOI.eval_constraint(d, g, [1.5])
    @test g == [1.5]
    @test isempty(MOI.hessian_lagrangian_structure(d))
    @test MOI.NLPBlockData(d).constraint_bounds == [MOI.NLPBoundsPair(1.0, Inf)]
    return
end

function test_copy_to()
    src = MOI.Utilities.Model{Float64}()
    x, y = MOI.add_variables(src, 2)
    p, _ = MOI.add_constrained_variable(src, MOI.Parameter(2.0))
    MOI.add_constraint(src, x, MOI.GreaterThan(-1.0))
    MOI.add_constraint(src, y, MOI.Interval(0.0, 3.0))
    f = 1.0 * x * x + 1.0 * p * y
    c_quad = MOI.add_constraint(src, f, MOI.LessThan(4.0))
    g = MOI.ScalarNonlinearFunction(:sin, Any[y])
    c_nl = MOI.add_constraint(src, g, MOI.EqualTo(0.5))
    obj = MOI.ScalarNonlinearFunction(:exp, Any[x])
    MOI.set(src, MOI.ObjectiveFunction{MOI.ScalarNonlinearFunction}(), obj)
    MOI.set(src, MOI.ObjectiveSense(), MOI.MIN_SENSE)
    dest = Nonlinear.model(Nonlinear.SparseReverseMode())
    index_map = MOI.copy_to(dest, src)
    @test index_map[x] == MOI.VariableIndex(1)
    @test index_map[y] == MOI.VariableIndex(2)
    @test MOI.is_valid(dest, index_map[p])
    @test MOI.is_valid(dest, index_map[c_quad])
    @test MOI.is_valid(dest, index_map[c_nl])
    bounds = MOI.Utilities.variable_bounds(dest)
    @test bounds.lower == [-1.0, 0.0]
    @test bounds.upper == [Inf, 3.0]
    vars = [index_map[x], index_map[y]]
    d = Nonlinear.Evaluator(dest, Nonlinear.SparseReverseMode(), vars)
    MOI.initialize(d, [:Grad, :Jac])
    xv = [1.5, 0.25]
    @test MOI.eval_objective(d, xv) ≈ exp(1.5)
    cons = fill(NaN, 2)
    MOI.eval_constraint(d, cons, xv)
    @test cons ≈ [1.5^2 + 2.0 * 0.25, sin(0.25)]
    @test MOI.NLPBlockData(d).constraint_bounds ==
          [MOI.NLPBoundsPair(-Inf, 4.0), MOI.NLPBoundsPair(0.5, 0.5)]
    # Copying into a non-empty model replaces its content.
    MOI.set(
        src,
        MOI.ConstraintSet(),
        MOI.ConstraintIndex{MOI.VariableIndex,MOI.Parameter{Float64}}(p.value),
        MOI.Parameter(3.0),
    )
    index_map = MOI.copy_to(dest, src)
    @test MOI.get(dest, MOI.NumberOfVariables()) == 3
    vars = [index_map[x], index_map[y]]
    d = Nonlinear.Evaluator(dest, Nonlinear.SparseReverseMode(), vars)
    MOI.initialize(d, [:Grad, :Jac])
    MOI.eval_constraint(d, cons, xv)
    @test cons ≈ [1.5^2 + 3.0 * 0.25, sin(0.25)]
    @test length(MOI.NLPBlockData(d).constraint_bounds) == 2
    return
end

function test_moi_bounds_and_objectives()
    model = Nonlinear.model(Nonlinear.SparseReverseMode())
    @test MOI.supports_incremental_interface(model)
    @test MOI.supports(model, MOI.ObjectiveSense())
    @test MOI.get(model, MOI.ObjectiveFunctionType()) ==
          MOI.ScalarAffineFunction{Float64}
    x = MOI.add_variable(model)
    @test MOI.supports_constraint(
        model,
        MOI.VariableIndex,
        MOI.LessThan{Float64},
    )
    b = MOI.add_constraint(model, x, MOI.LessThan(10.0))
    @test MOI.is_valid(model, b)
    @test MOI.get(model, MOI.ConstraintFunction(), b) == x
    @test MOI.get(model, MOI.ConstraintSet(), b) == MOI.LessThan(10.0)
    MOI.set(model, MOI.ConstraintSet(), b, MOI.LessThan(20.0))
    @test MOI.Utilities.variable_bounds(model).upper == [20.0]
    @test MOI.get(
        model,
        MOI.NumberOfConstraints{MOI.VariableIndex,MOI.LessThan{Float64}}(),
    ) == 1
    @test MOI.get(
        model,
        MOI.ListOfConstraintIndices{MOI.VariableIndex,MOI.LessThan{Float64}}(),
    ) == [b]
    @test MOI.supports_add_constrained_variable(model, MOI.Parameter{Float64})
    MOI.add_constrained_variable(model, MOI.Parameter(2.0))
    @test (MOI.VariableIndex, MOI.Parameter{Float64}) in
          MOI.get(model, MOI.ListOfConstraintTypesPresent())
    f = MOI.ScalarNonlinearFunction(:sin, Any[x])
    c = MOI.add_constraint(model, f, MOI.LessThan(1.0))
    @test MOI.is_valid(model, c)
    @test MOI.supports(model, MOI.ConstraintDualStart(), typeof(c))
    # Forwarded to the inner `Nonlinear.Model`, which does not keep `f`
    @test_throws(
        MOI.GetAttributeNotAllowed,
        MOI.get(model, MOI.ConstraintFunction(), c),
    )
    MOI.set(model, MOI.ObjectiveFunction{typeof(f)}(), f)
    @test MOI.get(model, MOI.ObjectiveFunctionType()) == typeof(f)
    @test_throws(
        MOI.GetAttributeNotAllowed,
        MOI.get(model, MOI.ObjectiveFunction{typeof(f)}()),
    )
    for F in (
        MOI.VariableIndex,
        MOI.ScalarAffineFunction{Float64},
        MOI.ScalarQuadraticFunction{Float64},
    )
        @test MOI.supports(model, MOI.ObjectiveFunction{F}())
    end
    affine = MOI.ScalarAffineFunction([MOI.ScalarAffineTerm(2.0, x)], 0.0)
    for set in (MOI.LessThan(3.0), MOI.EqualTo(4.0), MOI.Interval(5.0, 6.0))
        @test MOI.supports_constraint(model, typeof(affine), typeof(set))
        ci = MOI.add_constraint(model, affine, set)
        @test MOI.supports(model, MOI.ConstraintDualStart(), typeof(ci))
        MOI.set(model, MOI.ConstraintSet(), ci, set)
        @test MOI.get(model, MOI.ConstraintSet(), ci) == set
        MOI.set(model, MOI.ConstraintDualStart(), ci, 2.0)
    end
    @test Nonlinear.constraint_dual_starts(model) == [2.0, 2.0, 2.0, nothing]
    oracles = Nonlinear.ModelWithOracles(model)
    lower = MOI.add_constraint(model, x, MOI.GreaterThan(3.0))
    MOI.delete(oracles, b)
    @test !MOI.is_valid(model, b)
    @test MOI.is_valid(model, lower)
    @test MOI.is_valid(model, x)
    bounds = MOI.Utilities.variable_bounds(oracles)
    @test bounds === model.variables
    @test bounds.lower == [3.0]
    @test bounds.upper == [Inf]
    @test_throws MOI.InvalidIndex(b) MOI.delete(model, b)
    return
end

function test_enums()
    @test instances(Nonlinear._ObjectiveSink) ==
          (Nonlinear._NONE, Nonlinear._QUAD, Nonlinear._INNER)
    @test map(
        k -> Nonlinear._function_type_to_func(Float64, k),
        instances(Nonlinear._FunctionType),
    ) == (
        MOI.VariableIndex,
        MOI.ScalarAffineFunction{Float64},
        MOI.ScalarQuadraticFunction{Float64},
    )
    @test map(
        k -> Nonlinear._bound_type_to_set(Float64, k),
        instances(Nonlinear._BoundType),
    ) == (
        MOI.LessThan{Float64},
        MOI.GreaterThan{Float64},
        MOI.EqualTo{Float64},
        MOI.Interval{Float64},
    )
    return
end

function test_is_empty_and_default_objective()
    model = Nonlinear.ModelWithQuad(Nonlinear.Model())
    @test MOI.is_empty(model)
    F = MOI.ScalarAffineFunction{Float64}
    @test MOI.get(model, MOI.ObjectiveFunctionType()) == F
    @test MOI.get(model, MOI.ObjectiveFunction{F}()) ≈ zero(F)
    MOI.add_constraint(model, zero(F), MOI.EqualTo(0.0))
    @test !MOI.is_empty(model)
    model = Nonlinear.ModelWithQuad(Nonlinear.Model())
    MOI.add_constrained_variable(model, MOI.Parameter(1.0))
    @test !MOI.is_empty(model)
    model = Nonlinear.ModelWithQuad(Nonlinear.Model())
    MOI.set(model, MOI.ObjectiveFunction{F}(), zero(F))
    @test !MOI.is_empty(model)
    return
end

function test_moi_add_constraint_parses_parameters()
    model = Nonlinear.ModelWithQuad(Nonlinear.Model())
    x = MOI.add_variable(model)
    p, _ = MOI.add_constrained_variable(model, MOI.Parameter(2.0))
    f = MOI.ScalarNonlinearFunction(:-, Any[x, 1.0*p])
    MOI.add_constraint(model, f, MOI.LessThan(0.0))
    d = Nonlinear.Evaluator(model, Nonlinear.SparseReverseMode())
    MOI.initialize(d, [:Jac])
    g = zeros(1)
    MOI.eval_constraint(d, g, [3.0])
    @test g == [1.0]
    return
end

end  # module

TestNonlinearModelWithQuad.runtests()
