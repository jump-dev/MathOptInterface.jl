# Copyright (c) 2017: Miles Lubin and contributors
# Copyright (c) 2017: Google Inc.
#
# Use of this source code is governed by an MIT-style license that can be found
# in the LICENSE.md file or at https://opensource.org/licenses/MIT.

module TestNonlinearModelWithOracles

using Test
import MathOptInterface as MOI

function _oracle()
    return MOI.VectorNonlinearOracle(;
        dimension = 1,
        l = [0.0],
        u = [4.0],
        eval_f = (y, x) -> (y[1] = x[1]^2),
        jacobian_structure = [(1, 1)],
        eval_jacobian = (J, x) -> (J[1] = 2x[1]),
        hessian_lagrangian_structure = [(1, 1)],
        eval_hessian_lagrangian = (H, x, μ) -> (H[1] = 2μ[1]),
    )
end

function test_moi_model_stack()
    inner = MOI.Nonlinear.Model()
    oracles = MOI.Nonlinear.ModelWithOracles(inner)
    model = MOI.Nonlinear.ModelWithQuad(oracles)
    @test model isa MOI.ModelLike
    @test oracles isa MOI.ModelLike
    @test inner isa MOI.ModelLike
    x = MOI.add_variable(model)
    q = MOI.add_constraint(
        model,
        MOI.ScalarAffineFunction([MOI.ScalarAffineTerm(1.0, x)], 0.0),
        MOI.LessThan(2.0),
    )
    set = _oracle()
    c = MOI.add_constraint(model, MOI.VectorOfVariables([x]), set)
    @test MOI.supports_constraint(model, MOI.VectorOfVariables, typeof(set))
    @test MOI.get(model, MOI.ConstraintSet(), c) === set
    @test MOI.Utilities.rows(model, q) == 1
    @test MOI.Utilities.rows(model, c) == 2:2
    bounds = MOI.Utilities.constraint_bounds(model)
    @test bounds == MOI.Utilities.Hyperrectangle([-Inf, 0.0], [2.0, 4.0])
    variable_bounds = MOI.Utilities.variable_bounds(model)
    @test variable_bounds === model.variables
    @test variable_bounds.lower == [-Inf]
    @test variable_bounds.upper == [Inf]
    MOI.set(model, MOI.LagrangeMultiplierStart(), c, [0.5])
    @test MOI.get(model, MOI.LagrangeMultiplierStart(), c) == [0.5]
    f = MOI.ScalarQuadraticFunction(
        [MOI.ScalarQuadraticTerm(2.0, x, x)],
        MOI.ScalarAffineTerm{Float64}[],
        0.0,
    )
    MOI.set(model, MOI.ObjectiveFunction{typeof(f)}(), f)
    MOI.set(model, MOI.ObjectiveSense(), MOI.MAX_SENSE)
    evaluator =
        MOI.Nonlinear.Evaluator(model, MOI.Nonlinear.SparseReverseMode(), [x])
    MOI.initialize(evaluator, [:Grad, :Jac, :Hess])
    @test MOI.eval_objective(evaluator, [2.0]) == -4.0
    g = zeros(2)
    MOI.eval_constraint(evaluator, g, [2.0])
    @test g == [2.0, 4.0]
end

struct _InnerAttribute <: MOI.AbstractModelAttribute end

function test_model_attribute_getters()
    for layer in (MOI.Nonlinear.ModelWithQuad, MOI.Nonlinear.ModelWithOracles)
        inner = MOI.Utilities.UniversalFallback(MOI.Utilities.Model{Float64}())
        MOI.set(inner, _InnerAttribute(), 42)
        @test MOI.get(inner, _InnerAttribute()) == 42
        model = layer(inner)
        @test_throws MOI.GetAttributeNotAllowed{_InnerAttribute} MOI.get(
            model,
            _InnerAttribute(),
        )
        MOI.set(model, MOI.Name(), "model")
        @test MOI.get(model, MOI.Name()) == "model"
        udf = MOI.UserDefinedFunction(:f, 1)
        MOI.set(model, udf, (sin,))
        @test MOI.get(model, udf) === (sin,)
        @test MOI.Name() in MOI.get(model, MOI.ListOfModelAttributesSet())
        @test isempty(MOI.get(model, MOI.ListOfVariableAttributesSet()))
        attr = MOI.ListOfConstraintAttributesSet{
            MOI.VariableIndex,
            MOI.LessThan{Float64},
        }()
        @test isempty(MOI.get(model, attr))
    end
    return
end

function test_derived_attributes()
    NL = MOI.Nonlinear
    for model in (
        NL.ModelWithQuad(NL.ModelWithOracles(NL.Model())),
        NL.ModelWithOracles(NL.ModelWithQuad(NL.Model())),
    )
        x = MOI.add_variable(model)
        MOI.set(model, MOI.ObjectiveFunction{MOI.VariableIndex}(), x)
        @test MOI.get(model, MOI.ObjectiveFunctionType()) == MOI.VariableIndex
        @test MOI.get(model, MOI.ObjectiveFunction{MOI.VariableIndex}()) == x
        @test MOI.get(model, MOI.NumberOfVariables()) == 1
        attr = MOI.ListOfVariablesWithAttributeSet(MOI.VariablePrimalStart())
        @test MOI.get(model, attr) == [x]
        affine =
            MOI.ScalarAffineFunction(MOI.ScalarAffineTerm.([1.0, 2.0], x), 0.0)
        oracle = _oracle()
        for (f, s) in (
            (x, MOI.GreaterThan(0.0)),
            (affine, MOI.LessThan(2.0)),
            (1.0 * x * x, MOI.EqualTo(1.0)),
            (MOI.VectorOfVariables([x]), oracle),
        )
            F, S = typeof(f), typeof(s)
            c = MOI.add_constraint(model, f, s)
            @test MOI.get(model, MOI.NumberOfConstraints{F,S}()) == 1
            @test MOI.get(model, MOI.ConstraintBridgingCost{F,S}()) == 0.0
            indices =
                MOI.ListOfConstraintsWithAttributeSet{F,S}(MOI.ConstraintSet())
            @test MOI.get(model, indices) == [c]
            canonical = MOI.get(model, MOI.CanonicalConstraintFunction(), c)
            @test MOI.Utilities.is_canonical(canonical)
            @test canonical ≈ f
        end
        for S in (MOI.Reals, MOI.GreaterThan{Float64}, typeof(oracle))
            @test MOI.get(model, MOI.VariableBridgingCost{S}()) == 0.0
        end
    end
    return
end

function test_inner_bridging_cost()
    NL = MOI.Nonlinear
    inner =
        MOI.Bridges.Constraint.Scalarize{Float64}(NL.ModelWithQuad(NL.Model()))
    model = NL.ModelWithQuad(NL.ModelWithOracles(inner))
    attr = MOI.ConstraintBridgingCost{
        MOI.VectorAffineFunction{Float64},
        MOI.Nonnegatives,
    }()
    @test MOI.get(model, attr) == MOI.get(inner, attr) > 0.0
    return
end

function test_default_backend_model()
    model = MOI.Nonlinear.model(MOI.Nonlinear.SparseReverseMode())
    @test model isa MOI.Nonlinear.ModelWithQuad
    @test model.inner isa MOI.Nonlinear.ModelWithOracles
    @test model.inner.inner isa MOI.Nonlinear.Model
    return
end

function test_derivatives_and_offsets()
    model = MOI.Nonlinear.ModelWithOracles(MOI.Nonlinear.Model())
    x, y = MOI.VariableIndex.(1:2)
    f = MOI.ScalarNonlinearFunction(:*, Any[x, y])
    MOI.set(model, MOI.ObjectiveFunction{typeof(f)}(), f)
    MOI.set(model, MOI.ObjectiveSense(), MOI.MIN_SENSE)
    c = MOI.add_constraint(model, f, MOI.EqualTo(6.0))
    a = MOI.add_constraint(model, MOI.VectorOfVariables([y]), _oracle())
    b = MOI.add_constraint(model, MOI.VectorOfVariables([x]), _oracle())
    @test MOI.Utilities.rows(model, a) == 1:1
    @test MOI.Utilities.rows(model, b) == 2:2
    @test MOI.Utilities.rows(model, c) == 3
    @test MOI.is_valid(model, a)
    @test !MOI.is_valid(model, typeof(a)(0))
    @test !MOI.is_valid(model, typeof(a)(3))
    @test MOI.is_valid(model, c)
    @test MOI.get(model, MOI.ConstraintFunction(), a) ==
          MOI.VectorOfVariables([y])
    @test MOI.get(
        model,
        MOI.NumberOfConstraints{MOI.VectorOfVariables,typeof(_oracle())}(),
    ) == 2
    @test MOI.get(
        model,
        MOI.ListOfConstraintIndices{MOI.VectorOfVariables,typeof(_oracle())}(),
    ) == [a, b]
    @test length(MOI.get(model, MOI.ListOfConstraintTypesPresent())) == 2
    @test MOI.supports(model, MOI.LagrangeMultiplierStart(), typeof(a))
    @test MOI.supports(model, MOI.ConstraintDualStart(), typeof(c))
    MOI.set(model, MOI.LagrangeMultiplierStart(), b, [4.0])
    MOI.set(model, MOI.ConstraintDualStart(), c, 5.0)
    @test MOI.get(model, MOI.ConstraintDualStart(), c) == 5.0
    @test MOI.Nonlinear.constraint_dual_starts(model) == [nothing, 4.0, 5.0]
    @test_throws DimensionMismatch MOI.add_constraint(
        model,
        MOI.VectorOfVariables([x, y]),
        _oracle(),
    )
    d = MOI.Nonlinear.Evaluator(
        model,
        MOI.Nonlinear.SparseReverseMode(),
        [y, x],
    )
    features = [:Grad, :Jac, :JacVec, :Hess, :HessVec]
    @test MOI.features_available(d) == features
    MOI.initialize(d, features)
    # Reinitialization must discard old column maps and scratch buffers.
    MOI.initialize(d, features)
    point = [3.0, 2.0]
    @test MOI.eval_objective(d, point) == 6.0
    grad = zeros(2)
    MOI.eval_objective_gradient(d, grad, point)
    @test grad == [2.0, 3.0]
    g = zeros(3)
    MOI.eval_constraint(d, g, point)
    @test g == [9.0, 4.0, 6.0]
    structure = MOI.jacobian_structure(d)
    values = zeros(length(structure))
    MOI.eval_constraint_jacobian(d, values, point)
    J = zeros(3, 2)
    for ((i, j), v) in zip(structure, values)
        J[i, j] += v
    end
    @test J == [6.0 0.0; 0.0 4.0; 2.0 3.0]
    w = [5.0, 7.0]
    Jw = fill(NaN, 3)
    MOI.eval_constraint_jacobian_product(d, Jw, point, w)
    @test Jw ≈ J * w
    u = [5.0, 7.0, 11.0]
    Jtu = fill(NaN, 2)
    MOI.eval_constraint_jacobian_transpose_product(d, Jtu, point, u)
    @test Jtu ≈ J' * u
    structure = MOI.hessian_lagrangian_structure(d)
    values = zeros(length(structure))
    MOI.eval_hessian_lagrangian(d, values, point, 7.0, [11.0, 13.0, 17.0])
    H = zeros(2, 2)
    for ((i, j), v) in zip(structure, values)
        H[i, j] += v
        if i != j
            H[j, i] += v
        end
    end
    @test H == [22.0 24.0; 24.0 26.0]
    Hw = fill(NaN, 2)
    MOI.eval_hessian_lagrangian_product(
        d,
        Hw,
        point,
        w,
        7.0,
        [11.0, 13.0, 17.0],
    )
    @test Hw ≈ H * w
    @test !MOI.is_empty(model)
    MOI.empty!(model)
    @test MOI.is_empty(model)
    @test isempty(MOI.get(model, MOI.ListOfConstraintTypesPresent()))
    return
end

function test_hessian_product_off_diagonal()
    model = MOI.Nonlinear.ModelWithOracles(MOI.Nonlinear.Model())
    x, y = MOI.VariableIndex.(1:2)
    # x * y^2, whose Hessian has the off-diagonal entry (2, 1)
    set = MOI.VectorNonlinearOracle(;
        dimension = 2,
        l = [0.0],
        u = [1.0],
        eval_f = (g, z) -> (g[1] = z[1] * z[2]^2),
        jacobian_structure = [(1, 1), (1, 2)],
        eval_jacobian = (J, z) -> (J[1] = z[2]^2; J[2] = 2z[1] * z[2]),
        hessian_lagrangian_structure = [(2, 1), (2, 2)],
        eval_hessian_lagrangian = (H, z, μ) ->
            (H[1] = 2μ[1] * z[2]; H[2] = 2μ[1] * z[1]),
    )
    MOI.add_constraint(model, MOI.VectorOfVariables([x, y]), set)
    d = MOI.Nonlinear.Evaluator(
        model,
        MOI.Nonlinear.SparseReverseMode(),
        [y, x],
    )
    MOI.initialize(d, [:Hess, :HessVec])
    point, μ = [3.0, 2.0], [5.0]
    structure = MOI.hessian_lagrangian_structure(d)
    values = zeros(length(structure))
    MOI.eval_hessian_lagrangian(d, values, point, 1.0, μ)
    H = zeros(2, 2)
    for ((i, j), v) in zip(structure, values)
        H[i, j] += v
        if i != j
            H[j, i] += v
        end
    end
    @test H == [20.0 30.0; 30.0 0.0]
    w = [5.0, 7.0]
    Hw = zeros(2)
    MOI.eval_hessian_lagrangian_product(d, Hw, point, w, 1.0, μ)
    @test Hw ≈ H * w
    return
end

function test_feature_filtering()
    model = MOI.Nonlinear.ModelWithOracles(MOI.Nonlinear.Model())
    x = MOI.VariableIndex(1)
    d = MOI.Nonlinear.Evaluator(model, MOI.Nonlinear.SparseReverseMode(), [x])
    @test MOI.features_available(d) == [:Grad, :Jac, :JacVec, :Hess, :HessVec]
    s = MOI.VectorNonlinearOracle(;
        dimension = 1,
        l = [0.0],
        u = [1.0],
        eval_f = (g, x) -> (g[1] = x[1]),
        jacobian_structure = [(1, 1)],
        eval_jacobian = (J, x) -> (J[1] = 1.0),
    )
    MOI.add_constraint(model, MOI.VectorOfVariables([x]), s)
    @test MOI.features_available(d) == [:Grad, :Jac, :JacVec]
    return
end

function test_copy_to()
    src = MOI.Utilities.Model{Float64}()
    x = MOI.add_variable(src)
    MOI.add_constraint(src, x, MOI.LessThan(2.0))
    set = MOI.VectorNonlinearOracle(;
        dimension = 1,
        l = [0.0],
        u = [1.0],
        eval_f = (g, x) -> (g[1] = x[1]^2),
        jacobian_structure = [(1, 1)],
        eval_jacobian = (J, x) -> (J[1] = 2 * x[1]),
    )
    c = MOI.add_constraint(src, MOI.VectorOfVariables([x]), set)
    # The oracle layer is outermost, as when it wraps a custom backend model.
    inner = MOI.Nonlinear.ModelWithQuad(MOI.Nonlinear.Model())
    dest = MOI.Nonlinear.ModelWithOracles(inner)
    index_map = MOI.copy_to(dest, src)
    @test MOI.is_valid(dest, index_map[c])
    @test MOI.Utilities.variable_bounds(dest).upper == [2.0]
    d = MOI.Nonlinear.Evaluator(
        dest,
        MOI.Nonlinear.SparseReverseMode(),
        [index_map[x]],
    )
    MOI.initialize(d, [:Jac])
    g = fill(NaN, 1)
    MOI.eval_constraint(d, g, [3.0])
    @test g == [9.0]
    return
end

function test_forwarding()
    inner = MOI.Utilities.Model{Float64}()
    model = MOI.Nonlinear.ModelWithOracles(inner)
    @test MOI.supports_incremental_interface(model)
    @test MOI.supports(model, MOI.ObjectiveSense())
    @test MOI.supports_add_constrained_variable(model, MOI.GreaterThan{Float64})
    x = MOI.add_variable(model)
    y, c = MOI.add_constrained_variable(model, MOI.GreaterThan(0.0))
    @test MOI.is_valid(model, x)
    @test MOI.is_valid(model, y)
    MOI.set(model, MOI.VariableName(), x, "x")
    @test MOI.get(model, MOI.VariableName(), x) == "x"
    @test MOI.supports_constraint(
        model,
        MOI.VariableIndex,
        MOI.GreaterThan{Float64},
    )
    @test MOI.get(model, MOI.ConstraintSet(), c) == MOI.GreaterThan(0.0)
    @test isempty(
        MOI.get(
            model,
            MOI.ListOfConstraintAttributesSet{
                MOI.VariableIndex,
                MOI.GreaterThan{Float64},
            }(),
        ),
    )
    return
end

function test_legacy_forwarding()
    model = MOI.Nonlinear.ModelWithOracles(MOI.Nonlinear.Model())
    x = MOI.VariableIndex(1)
    p = MOI.Nonlinear.add_parameter(model, 2.0)
    ex = MOI.Nonlinear.add_expression(model, :($p * $x))
    @test model[ex] isa MOI.Nonlinear.Expression
    MOI.Nonlinear.register_operator(model, :square, 1, z -> z^2)
    @test :square in MOI.get(model, MOI.ListOfSupportedNonlinearOperators())
    MOI.Nonlinear.add_constraint(model, :(square($ex)), MOI.LessThan(20.0))
    MOI.Nonlinear.set_objective(model, :(square($x)))
    quad = MOI.Nonlinear.ModelWithQuad(model)
    MOI.add_variable(quad)
    MOI.Nonlinear.set_objective(quad, :(square($x)))
    d = MOI.Nonlinear.Evaluator(quad, MOI.Nonlinear.SparseReverseMode(), [x])
    @test MOI.NLPBlockData(d).has_objective
    return
end

for name in names(@__MODULE__; all = true)
    if startswith(string(name), "test_")
        @testset "$name" begin
            getfield(@__MODULE__, name)()
        end
    end
end

end  # module
