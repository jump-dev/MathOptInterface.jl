# Copyright (c) 2017: Miles Lubin and contributors
# Copyright (c) 2017: Google Inc.
#
# Use of this source code is governed by an MIT-style license that can be found
# in the LICENSE.md file or at https://opensource.org/licenses/MIT.

module TestMatrixOfConstraints

using Test

import MathOptInterface as MOI
import LinearAlgebra
import SparseArrays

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

MOI.Utilities.@product_of_sets(
    ScalarSets,
    MOI.EqualTo{T},
    MOI.GreaterThan{T},
    MOI.LessThan{T},
    MOI.Interval{T},
)

function _new_ScalarSets()
    return MOI.Utilities.GenericOptimizer{
        Float64,
        MOI.Utilities.ObjectiveContainer{Float64},
        MOI.Utilities.VariablesContainer{Float64},
        MOI.Utilities.MatrixOfConstraints{
            Float64,
            MOI.Utilities.MutableSparseMatrixCSC{
                Float64,
                Int,
                MOI.Utilities.ZeroBasedIndexing,
            },
            MOI.Utilities.Hyperrectangle{Float64},
            ScalarSets{Float64},
        },
    }()
end

MOI.Utilities.@product_of_sets(
    VectorSets,
    MOI.Nonnegatives,
    MOI.Nonpositives,
    MOI.SecondOrderCone,
)

function _new_VectorSets(V = VectorSets)
    return MOI.Utilities.GenericOptimizer{
        Int,
        MOI.Utilities.ObjectiveContainer{Int},
        MOI.Utilities.FreeVariables,
        MOI.Utilities.MatrixOfConstraints{
            Int,
            MOI.Utilities.MutableSparseMatrixCSC{
                Int,
                Int,
                MOI.Utilities.OneBasedIndexing,
            },
            Vector{Int},
            V{Int},
        },
    }()
end

function test_ScalarSets_basic()
    model = _new_ScalarSets()
    @test MOI.is_empty(model)
    src = MOI.Utilities.Model{Float64}()
    MOI.Utilities.loadfromstring!(
        src,
        """
        variables: x, y
        minobjective: x + y
        x >= 1.0
        y == 2.1
        c: x + 2.0 * y <= 3.0
        """,
    )
    index_map = MOI.copy_to(model, src)
    @test MOI.is_empty(model) == false
    for (k, v) in index_map
        @test MOI.is_valid(src, k)
        @test MOI.is_valid(model, v)
    end
    @test length(MOI.get(src, MOI.ListOfConstraintTypesPresent())) == 3
    MOI.empty!(model)
    @test MOI.is_empty(model)
    return
end

function test_VectorSets_basic()
    model = _new_VectorSets()
    @test MOI.is_empty(model)
    src = MOI.Utilities.Model{Int}()
    x = MOI.add_variables(src, 2)
    c = MOI.add_constraint(
        src,
        MOI.VectorAffineFunction{Int}(
            MOI.VectorAffineTerm.(1, MOI.ScalarAffineTerm.(1, x)),
            [1, 3],
        ),
        MOI.SecondOrderCone(2),
    )
    index_map = MOI.copy_to(model, src)
    @test MOI.is_empty(model) == false
    for (k, v) in index_map
        @test MOI.is_valid(src, k)
        @test MOI.is_valid(model, v)
    end
    @test length(MOI.get(model, MOI.ListOfConstraintTypesPresent())) == 1
    @test MOI.get(model, MOI.NumberOfVariables()) == 2
    @test MOI.get(model, MOI.ListOfVariableIndices()) == MOI.VariableIndex.(1:2)
    MOI.empty!(model)
    @test MOI.is_empty(model)
    return
end

function test_ScalarSets_supports_constraint()
    model = _new_ScalarSets()
    @test MOI.supports_constraint(
        model,
        MOI.ScalarAffineFunction{Float64},
        MOI.LessThan{Float64},
    )
    @test !MOI.supports_constraint(
        model,
        MOI.VectorAffineFunction{Float64},
        MOI.Nonnegatives,
    )
    return
end

function test_VectorSets_supports_constraint()
    model = _new_VectorSets()
    @test !MOI.supports_constraint(
        model,
        MOI.ScalarAffineFunction{Float64},
        MOI.LessThan{Float64},
    )
    @test MOI.supports_constraint(
        model,
        MOI.VectorAffineFunction{Int},
        MOI.Nonnegatives,
    )
    return
end

function test_delete()
    model = _new_ScalarSets()
    x = MOI.add_variable(model)
    @test_throws MOI.DeleteNotAllowed MOI.delete(model, x)
    @test_throws MOI.DeleteNotAllowed MOI.delete(model, [x])
    return
end

function test_ScalarSets_get_ConstraintFunction()
    model = _new_ScalarSets()
    src = MOI.Utilities.Model{Float64}()
    MOI.Utilities.loadfromstring!(
        src,
        """
        variables: x, y
        minobjective: x + y
        c: x + 2.0 * y <= 3.0
        """,
    )
    index_map = MOI.copy_to(model, src)
    c = MOI.get(model, MOI.ConstraintIndex, "c")
    c_f = MOI.get(model, MOI.ConstraintFunction(), c)
    @test MOI.Utilities.map_indices(c_f) do x
        return index_map[x]
    end ≈ MOI.get(src, MOI.ConstraintFunction(), index_map[c])
    return
end

function test_VectorSets_get_ConstraintFunction()
    model = _new_VectorSets()
    src = MOI.Utilities.Model{Int}()
    x = MOI.add_variables(src, 2)
    c = MOI.add_constraint(
        src,
        MOI.VectorAffineFunction{Int}(
            MOI.VectorAffineTerm.(1, MOI.ScalarAffineTerm.(1, x)),
            [1, 3],
        ),
        MOI.SecondOrderCone(2),
    )
    index_map = MOI.copy_to(model, src)
    c_f = MOI.get(model, MOI.ConstraintFunction(), c)
    @test MOI.Utilities.map_indices(c_f) do x
        return index_map[x]
    end ≈ MOI.get(src, MOI.ConstraintFunction(), index_map[c])
    return
end

function test_ScalarSets_get_ConstraintSet()
    model = _new_ScalarSets()
    src = MOI.Utilities.Model{Float64}()
    MOI.Utilities.loadfromstring!(
        src,
        """
        variables: x, y
        minobjective: x + y
        c: 2.0 * x + y >= 4.0
        """,
    )
    index_map = MOI.copy_to(model, src)
    c = MOI.get(model, MOI.ConstraintIndex, "c")
    c_set = MOI.get(model, MOI.ConstraintSet(), c)
    @test c_set == MOI.get(src, MOI.ConstraintSet(), index_map[c])
    return
end

function test_VectorSets_get_ConstraintSet()
    model = _new_VectorSets()
    src = MOI.Utilities.Model{Int}()
    x = MOI.add_variables(src, 2)
    c = MOI.add_constraint(
        src,
        MOI.VectorAffineFunction{Int}(
            MOI.VectorAffineTerm.(1, MOI.ScalarAffineTerm.(1, x)),
            [1, 3],
        ),
        MOI.SecondOrderCone(2),
    )
    index_map = MOI.copy_to(model, src)
    c_set = MOI.get(model, MOI.ConstraintSet(), c)
    @test c_set == MOI.get(src, MOI.ConstraintSet(), index_map[c])
    return
end

function test_add_after_final_touch()
    model = _new_ScalarSets()
    @test MOI.is_empty(model)
    src = MOI.Utilities.Model{Float64}()
    MOI.Utilities.loadfromstring!(
        src,
        """
        variables: x, y
        minobjective: x + y
        x >= 1.0
        y == 2.1
        c: x + 2.0 * y <= 3.0
        """,
    )
    index_map = MOI.copy_to(model, src)
    x = MOI.get(src, MOI.VariableIndex, "x")
    @test_throws(
        MOI.AddConstraintNotAllowed,
        MOI.add_constraint(
            model,
            MOI.ScalarAffineFunction(
                [MOI.ScalarAffineTerm(1.0, index_map[x])],
                0.0,
            ),
            MOI.LessThan(2.0),
        ),
    )
    return
end

function test_UnsupportedConstraint()
    model = _new_ScalarSets()
    src = MOI.Utilities.Model{Float64}()
    MOI.Utilities.loadfromstring!(
        src,
        """
        variables: x, y
        c: [x, y] in Nonnegatives(2)
        """,
    )
    @test_throws MOI.UnsupportedConstraint MOI.copy_to(model, src)
    return
end

function test_ScalarSets()
    optimizer = MOI.Utilities.GenericOptimizer{
        Float64,
        MOI.Utilities.ObjectiveContainer{Float64},
        MOI.Utilities.VariablesContainer{Float64},
        MOI.Utilities.MatrixOfConstraints{
            Float64,
            MOI.Utilities.MutableSparseMatrixCSC{
                Float64,
                Int,
                MOI.Utilities.ZeroBasedIndexing,
            },
            MOI.Utilities.Hyperrectangle{Float64},
            ScalarSets{Float64},
        },
    }()
    MOI.Test.runtests(
        optimizer,
        MOI.Test.Config(exclude = Any[MOI.optimize!]),
        include = ["test_model_", "test_objective_", "test_variable_"],
        exclude = [
            "test_model_ScalarFunctionConstantNotZero",
            "test_model_default_DualStatus",
            "test_model_default_PrimalStatus",
            "test_model_default_TerminationStatus",
        ],
    )
    return
end

function test_modify()
    model = MOI.Utilities.GenericOptimizer{
        Int,
        MOI.Utilities.ObjectiveContainer{Int},
        MOI.Utilities.VariablesContainer{Int},
        MOI.Utilities.MatrixOfConstraints{
            Int,
            MOI.Utilities.MutableSparseMatrixCSC{
                Int,
                Int,
                MOI.Utilities.OneBasedIndexing,
            },
            MOI.Utilities.Hyperrectangle{Int},
            ScalarSets{Int},
        },
    }()
    x = MOI.add_variable(model)
    func = 2x
    set = MOI.EqualTo(1)
    c = MOI.add_constraint(model, func, set)
    MOI.Utilities.final_touch(model, nothing)
    @test_throws MOI.DeleteNotAllowed(c) MOI.delete(model, c)
    err = MOI.AddConstraintNotAllowed{typeof(func),typeof(set)}(
        MOI.Utilities._MATRIXOFCONSTRAINTS_MODIFY_NOT_ALLOWED_ERROR_MESSAGE,
    )
    @test_throws err MOI.add_constraint(model, func, set)
    return
end

MOI.Utilities.@struct_of_constraints_by_set_types(
    ZerosOrNot,
    MOI.Zeros,
    Union{MOI.Nonnegatives,MOI.Nonpositives},
)

MOI.Utilities.@product_of_sets(Zeros, MOI.Zeros)

function test_multicone()
    T = Int
    Indexing = MOI.Utilities.OneBasedIndexing
    model = MOI.Utilities.GenericOptimizer{
        T,
        MOI.Utilities.ObjectiveContainer{T},
        MOI.Utilities.VariablesContainer{T},
        ZerosOrNot{T}{
            MOI.Utilities.MatrixOfConstraints{
                T,
                MOI.Utilities.MutableSparseMatrixCSC{T,Int,Indexing},
                Vector{T},
                Zeros{T},
            },
            MOI.Utilities.MatrixOfConstraints{
                T,
                MOI.Utilities.MutableSparseMatrixCSC{T,Int,Indexing},
                Vector{T},
                VectorSets{T},
            },
        },
    }()
    x = MOI.add_variable(model)
    y = MOI.add_variable(model)
    MOI.add_constraint(
        model,
        MOI.Utilities.vectorize([T(5) * x + T(2)]),
        MOI.Zeros(1),
    )
    MOI.add_constraint(
        model,
        MOI.Utilities.vectorize([T(3) * y + T(1)]),
        MOI.Nonnegatives(1),
    )
    MOI.add_constraint(
        model,
        MOI.Utilities.vectorize([T(6), T(7) * x, T(4)]),
        MOI.Nonpositives(1),
    )
    MOI.Utilities.final_touch(model, nothing)
    @test convert(
        SparseArrays.SparseMatrixCSC{T,Int},
        model.constraints.moi_zeros.coefficients,
    ) == [T(5) zero(T)]
    @test model.constraints.moi_zeros.constants == T[2]
    @test convert(
        SparseArrays.SparseMatrixCSC{T,Int},
        model.constraints.moi_nonnegatives.coefficients,
    ) == [zero(T) T(3); zero(T) zero(T); T(7) zero(T); zero(T) zero(T)]
    @test model.constraints.moi_nonnegatives.constants == T[1, 6, 0, 4]
    return
end

MOI.Utilities.@product_of_sets(
    MatrixSets,
    MOI.PositiveSemidefiniteConeTriangle,
    MOI.PositiveSemidefiniteConeSquare,
    MOI.LogDetConeTriangle,
    MOI.LogDetConeSquare,
    MOI.RootDetConeTriangle,
    MOI.RootDetConeSquare,
)

function test_matrix_sets(::Type{T} = Int) where {T}
    model = MOI.Utilities.GenericOptimizer{
        T,
        MOI.Utilities.ObjectiveContainer{T},
        MOI.Utilities.VariablesContainer{T},
        MOI.Utilities.MatrixOfConstraints{
            T,
            MOI.Utilities.MutableSparseMatrixCSC{
                T,
                T,
                MOI.Utilities.OneBasedIndexing,
            },
            Vector{T},
            MatrixSets{T},
        },
    }()
    function test_set(set)
        MOI.empty!(model)
        func = MOI.Utilities.zero_with_output_dimension(
            MOI.VectorAffineFunction{T},
            MOI.dimension(set),
        )
        ci = MOI.add_constraint(model, func, set)
        MOI.Utilities.final_touch(model, nothing)
        @test MOI.get(model, MOI.ConstraintSet(), ci) == set
    end
    test_set(MOI.PositiveSemidefiniteConeTriangle(2))
    test_set(MOI.PositiveSemidefiniteConeSquare(2))
    test_set(MOI.LogDetConeTriangle(2))
    test_set(MOI.LogDetConeSquare(2))
    test_set(MOI.RootDetConeTriangle(2))
    test_set(MOI.RootDetConeSquare(2))
    return
end

MOI.Utilities.@product_of_sets(
    PowerSets,
    MOI.PowerCone{T},
    MOI.DualPowerCone{T},
)

function test_power_cone_error()
    model = MOI.Utilities.Model{Float64}()
    x = MOI.add_variables(model, 3)
    f = MOI.Utilities.operate(vcat, Float64, 1.0 .* x...)
    s = MOI.PowerCone(0.2)
    MOI.add_constraint(model, f, s)
    cache = MOI.Utilities.GenericOptimizer{
        Float64,
        MOI.Utilities.ObjectiveContainer{Float64},
        MOI.Utilities.VariablesContainer{Float64},
        MOI.Utilities.MatrixOfConstraints{
            Float64,
            MOI.Utilities.MutableSparseMatrixCSC{
                Float64,
                Int,
                MOI.Utilities.OneBasedIndexing,
            },
            Vector{Float64},
            PowerSets{Float64},
        },
    }()
    @test_throws(
        ErrorException(
            "`$(typeof(s))` cannot be used with `Vector` as the set type in " *
            "MatrixOfConstraints",
        ),
        MOI.copy_to(cache, model),
    )
    return
end

function test_dual_power_cone_error()
    model = MOI.Utilities.Model{Float64}()
    x = MOI.add_variables(model, 3)
    f = MOI.Utilities.operate(vcat, Float64, 1.0 .* x...)
    s = MOI.DualPowerCone(0.2)
    MOI.add_constraint(model, f, s)
    cache = MOI.Utilities.GenericOptimizer{
        Float64,
        MOI.Utilities.ObjectiveContainer{Float64},
        MOI.Utilities.VariablesContainer{Float64},
        MOI.Utilities.MatrixOfConstraints{
            Float64,
            MOI.Utilities.MutableSparseMatrixCSC{
                Float64,
                Int,
                MOI.Utilities.OneBasedIndexing,
            },
            Vector{Float64},
            PowerSets{Float64},
        },
    }()
    @test_throws(
        ErrorException(
            "`$(typeof(s))` cannot be used with `Vector` as the set type in " *
            "MatrixOfConstraints",
        ),
        MOI.copy_to(cache, model),
    )
    return
end

struct _SetConstants{T}
    b::Vector{T}
    power_coefficients::Dict{Int,T}
    _SetConstants{T}() where {T} = new{T}(T[], Dict{Int,T}())
end

function Base.empty!(x::_SetConstants)
    empty!(x.b)
    empty!(x.power_coefficients)
    return x
end

Base.resize!(x::_SetConstants, n) = resize!(x.b, n)

function MOI.Utilities.load_constants(x::_SetConstants, offset, f)
    MOI.Utilities.load_constants(x.b, offset, f)
    return
end

function MOI.Utilities.load_constants(
    x::_SetConstants{T},
    offset,
    set::Union{MOI.PowerCone{T},MOI.DualPowerCone{T}},
) where {T}
    x.power_coefficients[offset+1] = set.exponent
    return
end

function MOI.Utilities.function_constants(x::_SetConstants, rows)
    return MOI.Utilities.function_constants(x.b, rows)
end

function MOI.Utilities.set_from_constants(x::_SetConstants, S, rows)
    return MOI.Utilities.set_from_constants(x.b, S, rows)
end

function MOI.Utilities.set_from_constants(
    x::_SetConstants{T},
    ::Type{S},
    rows,
) where {T,S<:Union{MOI.PowerCone{T},MOI.DualPowerCone{T}}}
    @assert length(rows) == 3
    return S(x.power_coefficients[first(rows)])
end

function test_dual_power_cone()
    model = MOI.Utilities.Model{Float64}()
    x = MOI.add_variables(model, 3)
    f = MOI.Utilities.operate(vcat, Float64, 1.0 .* x...)
    p_cone = MOI.PowerCone(0.1)
    p_ref = MOI.add_constraint(model, f, p_cone)
    d_cone = MOI.DualPowerCone(0.2)
    d_ref = MOI.add_constraint(model, f, d_cone)
    cache = MOI.Utilities.GenericOptimizer{
        Float64,
        MOI.Utilities.ObjectiveContainer{Float64},
        MOI.Utilities.VariablesContainer{Float64},
        MOI.Utilities.MatrixOfConstraints{
            Float64,
            MOI.Utilities.MutableSparseMatrixCSC{
                Float64,
                Int,
                MOI.Utilities.OneBasedIndexing,
            },
            _SetConstants{Float64},
            PowerSets{Float64},
        },
    }()
    map = MOI.copy_to(cache, model)
    @test MOI.get(cache, MOI.ConstraintSet(), map[p_ref]) == p_cone
    @test MOI.get(cache, MOI.ConstraintSet(), map[d_ref]) == d_cone
    return
end

function test_duplicate()
    model = _new_ScalarSets()
    x = MOI.add_variable(model)
    c = MOI.add_constraint(model, 1.0x + 2.0x, MOI.EqualTo(-1.0))
    MOI.Utilities.final_touch(model, nothing)
    @test MOI.get(model, MOI.ConstraintFunction(), c) ≈ 3.0x
    @test MOI.get(model, MOI.ConstraintSet(), c) == MOI.EqualTo(-1.0)
    return
end

function test_set_with_dimension()
    for S in (MOI.ExponentialCone, MOI.DualExponentialCone)
        @test MOI.Utilities.set_with_dimension(S, 3) == S()
        @test_throws AssertionError MOI.Utilities.set_with_dimension(S, 2)
        @test_throws AssertionError MOI.Utilities.set_with_dimension(S, 4)
    end
    S = MOI.PositiveSemidefiniteConeTriangle
    set = MOI.Utilities.set_with_dimension(MOI.Scaled{S}, 3)
    @test MOI.side_dimension(set) == 2
    S = MOI.HermitianPositiveSemidefiniteConeTriangle
    set = MOI.Utilities.set_with_dimension(MOI.Scaled{S}, 4)
    @test MOI.side_dimension(set) == 2
    return
end

MOI.Utilities.@product_of_sets(EmptyProductOfSets)

function test_empty_product_of_sets(T = Int)
    model = _new_VectorSets(EmptyProductOfSets)
    x = MOI.add_variable(model)
    MOI.Utilities.final_touch(model, nothing)
    A = convert(
        SparseArrays.SparseMatrixCSC{T,Int},
        model.constraints.coefficients,
    )
    @test size(A) == (0, 1)
    return
end

function test_set_types_fallback()
    @test_throws MethodError MOI.Utilities.set_types(1)
    return
end

function test_modify_scalar_coefficient_change()
    model = MOI.Utilities.GenericOptimizer{
        Int,
        MOI.Utilities.ObjectiveContainer{Int},
        MOI.Utilities.VariablesContainer{Int},
        MOI.Utilities.MatrixOfConstraints{
            Int,
            MOI.Utilities.MutableSparseMatrixCSC{
                Int,
                Int,
                MOI.Utilities.OneBasedIndexing,
            },
            MOI.Utilities.Hyperrectangle{Int},
            ScalarSets{Int},
        },
    }()
    x = MOI.add_variable(model)
    y = MOI.add_variable(model)
    func = 2x + 3y
    set = MOI.EqualTo(1)
    c = MOI.add_constraint(model, func, set)
    MOI.Utilities.final_touch(model, nothing)
    f = MOI.get(model, MOI.ConstraintFunction(), c)
    @test f ≈ 2x + 3y
    MOI.modify(model, c, MOI.ScalarCoefficientChange(x, 5))
    f = MOI.get(model, MOI.ConstraintFunction(), c)
    @test f ≈ 5x + 3y
    MOI.modify(model, c, MOI.ScalarCoefficientChange(y, 0))
    f = MOI.get(model, MOI.ConstraintFunction(), c)
    @test MOI.Utilities.is_canonical(f)
    @test f ≈ 5x + 0y
    return
end

function test_modify_scalar_coefficient_change_zero_based()
    model = MOI.Utilities.GenericOptimizer{
        Float64,
        MOI.Utilities.ObjectiveContainer{Float64},
        MOI.Utilities.VariablesContainer{Float64},
        MOI.Utilities.MatrixOfConstraints{
            Float64,
            MOI.Utilities.MutableSparseMatrixCSC{
                Float64,
                Int,
                MOI.Utilities.ZeroBasedIndexing,
            },
            MOI.Utilities.Hyperrectangle{Float64},
            ScalarSets{Float64},
        },
    }()
    src = MOI.Utilities.Model{Float64}()
    MOI.Utilities.loadfromstring!(
        src,
        """
        variables: x, y
        minobjective: x + y
        c: x + 2.0 * y <= 3.0
        """,
    )
    index_map = MOI.copy_to(model, src)
    c = MOI.get(model, MOI.ConstraintIndex, "c")
    x = index_map[MOI.get(src, MOI.VariableIndex, "x")]
    y = index_map[MOI.get(src, MOI.VariableIndex, "y")]
    f = MOI.get(model, MOI.ConstraintFunction(), c)
    @test f ≈ 1.0x + 2.0y
    MOI.modify(model, c, MOI.ScalarCoefficientChange(x, 4.0))
    f = MOI.get(model, MOI.ConstraintFunction(), c)
    @test f ≈ 4.0x + 2.0y
    return
end

function test_modify_scalar_coefficient_change_no_entry()
    model = MOI.Utilities.GenericOptimizer{
        Int,
        MOI.Utilities.ObjectiveContainer{Int},
        MOI.Utilities.VariablesContainer{Int},
        MOI.Utilities.MatrixOfConstraints{
            Int,
            MOI.Utilities.MutableSparseMatrixCSC{
                Int,
                Int,
                MOI.Utilities.OneBasedIndexing,
            },
            MOI.Utilities.Hyperrectangle{Int},
            ScalarSets{Int},
        },
    }()
    x = MOI.add_variable(model)
    y = MOI.add_variable(model)
    func = 2x
    set = MOI.EqualTo(1)
    c = MOI.add_constraint(model, func, set)
    MOI.Utilities.final_touch(model, nothing)
    MOI.modify(model, c, MOI.ScalarCoefficientChange(y, 0))
    change = MOI.ScalarCoefficientChange(y, 3)
    @test_throws(
        MOI.ModifyConstraintNotAllowed(
            c,
            change,
            "cannot set a new non-zero coefficient because no entry " *
            "exists in the sparse matrix of `MatrixOfConstraints`",
        ),
        MOI.modify(model, c, change),
    )
    return
end

function test_modify_vectorsets()
    model = _new_VectorSets()
    src = MOI.Utilities.Model{Int}()
    x = MOI.add_variables(src, 2)
    c = MOI.add_constraint(
        src,
        MOI.VectorAffineFunction{Int}(
            MOI.VectorAffineTerm.(1, MOI.ScalarAffineTerm.(1, x)),
            [1, 3],
        ),
        MOI.SecondOrderCone(2),
    )
    index_map = MOI.copy_to(model, src)
    f_c = MOI.get(model, MOI.ConstraintFunction(), index_map[c])
    @test f_c.constants == [1, 3]
    MOI.modify(model, index_map[c], MOI.VectorConstantChange([4, 5]))
    f_c = MOI.get(model, MOI.ConstraintFunction(), index_map[c])
    @test f_c.constants == [4, 5]
    return
end

function test_modify_constants_bounds_error()
    model = _new_VectorSets()
    src = MOI.Utilities.Model{Int}()
    x = MOI.add_variables(src, 2)
    c = MOI.add_constraint(
        src,
        MOI.VectorAffineFunction{Int}(
            MOI.VectorAffineTerm.(1, MOI.ScalarAffineTerm.(1, x)),
            [1, 3],
        ),
        MOI.SecondOrderCone(2),
    )
    index_map = MOI.copy_to(model, src)
    resize!(model.constraints.constants, 0)
    @test_throws(
        BoundsError,
        MOI.modify(
            model.constraints,
            index_map[c],
            MOI.VectorConstantChange([4, 5]),
        ),
    )
    return
end

function test_modify_set_constants()
    model = MOI.Utilities.Model{Float64}()
    x = MOI.add_variables(model, 3)
    f = MOI.Utilities.operate(vcat, Float64, 1.0 .* x...)
    p_cone = MOI.PowerCone(0.1)
    p_ref = MOI.add_constraint(model, f, p_cone)
    d_cone = MOI.DualPowerCone(0.2)
    d_ref = MOI.add_constraint(model, f, d_cone)
    cache = MOI.Utilities.GenericOptimizer{
        Float64,
        MOI.Utilities.ObjectiveContainer{Float64},
        MOI.Utilities.VariablesContainer{Float64},
        MOI.Utilities.MatrixOfConstraints{
            Float64,
            MOI.Utilities.MutableSparseMatrixCSC{
                Float64,
                Int,
                MOI.Utilities.OneBasedIndexing,
            },
            _SetConstants{Float64},
            PowerSets{Float64},
        },
    }()
    index_map = MOI.copy_to(cache, model)
    ci = index_map[p_ref]
    change = MOI.VectorConstantChange([4.0, 5.0, 6.0])
    constants_type = typeof(cache.constraints.constants)
    @test_throws(
        MOI.ModifyConstraintNotAllowed(
            ci,
            change,
            "`modify_constants` is not implemented for `$constants_type`",
        ),
        MOI.modify(cache, ci, change),
    )
    return
end

function test_modify_multirow_change()
    model = _new_VectorSets()
    src = MOI.Utilities.Model{Int}()
    x = MOI.add_variables(src, 2)
    terms = [
        MOI.VectorAffineTerm(1, MOI.ScalarAffineTerm(2, x[1])),
        MOI.VectorAffineTerm(1, MOI.ScalarAffineTerm(3, x[2])),
        MOI.VectorAffineTerm(2, MOI.ScalarAffineTerm(4, x[1])),
        MOI.VectorAffineTerm(2, MOI.ScalarAffineTerm(5, x[2])),
    ]
    func = MOI.VectorAffineFunction(terms, [0, 0])
    c = MOI.add_constraint(src, func, MOI.Nonnegatives(2))
    index_map = MOI.copy_to(model, src)
    ci = index_map[c]
    f = MOI.get(model, MOI.ConstraintFunction(), ci)
    @test length(f.terms) == 4
    x1 = index_map[x[1]]
    x2 = index_map[x[2]]
    MOI.modify(model, ci, MOI.MultirowChange(x1, [(1, 7), (2, 8)]))
    f = MOI.get(model, MOI.ConstraintFunction(), ci)
    coefs = Dict(
        (t.output_index, t.scalar_term.variable) =>
            t.scalar_term.coefficient for t in f.terms
    )
    @test coefs[(1, x1)] == 7
    @test coefs[(2, x1)] == 8
    @test coefs[(1, x2)] == 3
    @test coefs[(2, x2)] == 5
    return
end

function test_modify_multirow_change_single_row()
    model = _new_VectorSets()
    src = MOI.Utilities.Model{Int}()
    x = MOI.add_variables(src, 2)
    terms = [
        MOI.VectorAffineTerm(1, MOI.ScalarAffineTerm(2, x[1])),
        MOI.VectorAffineTerm(1, MOI.ScalarAffineTerm(3, x[2])),
        MOI.VectorAffineTerm(2, MOI.ScalarAffineTerm(4, x[1])),
        MOI.VectorAffineTerm(2, MOI.ScalarAffineTerm(5, x[2])),
    ]
    func = MOI.VectorAffineFunction(terms, [0, 0])
    c = MOI.add_constraint(src, func, MOI.Nonnegatives(2))
    index_map = MOI.copy_to(model, src)
    ci = index_map[c]
    x2 = index_map[x[2]]
    MOI.modify(model, ci, MOI.MultirowChange(x2, [(2, 9)]))
    f = MOI.get(model, MOI.ConstraintFunction(), ci)
    coefs = Dict(
        (t.output_index, t.scalar_term.variable) =>
            t.scalar_term.coefficient for t in f.terms
    )
    x1 = index_map[x[1]]
    @test coefs[(1, x1)] == 2
    @test coefs[(2, x1)] == 4
    @test coefs[(1, x2)] == 3
    @test coefs[(2, x2)] == 9
    return
end

function test_modify_multirow_change_to_zero()
    model = _new_VectorSets()
    src = MOI.Utilities.Model{Int}()
    x = MOI.add_variables(src, 2)
    terms = [
        MOI.VectorAffineTerm(1, MOI.ScalarAffineTerm(2, x[1])),
        MOI.VectorAffineTerm(1, MOI.ScalarAffineTerm(3, x[2])),
        MOI.VectorAffineTerm(2, MOI.ScalarAffineTerm(4, x[1])),
        MOI.VectorAffineTerm(2, MOI.ScalarAffineTerm(5, x[2])),
    ]
    func = MOI.VectorAffineFunction(terms, [0, 0])
    c = MOI.add_constraint(src, func, MOI.Nonnegatives(2))
    index_map = MOI.copy_to(model, src)
    ci = index_map[c]
    x1 = index_map[x[1]]
    x2 = index_map[x[2]]
    MOI.modify(model, ci, MOI.MultirowChange(x1, [(1, 0)]))
    f = MOI.get(model, MOI.ConstraintFunction(), ci)
    @test MOI.Utilities.is_canonical(f)
    @test length(f.terms) == 3
    coefs = Dict(
        (t.output_index, t.scalar_term.variable) =>
            t.scalar_term.coefficient for t in f.terms
    )
    @test !haskey(coefs, (1, x1))
    @test coefs[(2, x1)] == 4
    @test coefs[(1, x2)] == 3
    @test coefs[(2, x2)] == 5
    return
end

function test_modify_multirow_change_no_entry()
    model = _new_VectorSets()
    src = MOI.Utilities.Model{Int}()
    x = MOI.add_variables(src, 3)
    terms = [
        MOI.VectorAffineTerm(1, MOI.ScalarAffineTerm(2, x[1])),
        MOI.VectorAffineTerm(2, MOI.ScalarAffineTerm(4, x[1])),
    ]
    func = MOI.VectorAffineFunction(terms, [0, 0])
    c = MOI.add_constraint(src, func, MOI.Nonnegatives(2))
    index_map = MOI.copy_to(model, src)
    ci = index_map[c]
    x3 = index_map[x[3]]
    MOI.modify(model, ci, MOI.MultirowChange(x3, [(1, 0)]))
    change = MOI.MultirowChange(x3, [(1, 5)])
    @test_throws(
        MOI.ModifyConstraintNotAllowed(
            ci,
            change,
            "cannot set a new non-zero coefficient because no entry " *
            "exists in the sparse matrix of `MatrixOfConstraints`",
        ),
        MOI.modify(model, ci, change),
    )
    return
end

function test_unsupported_constraint()
    model = _new_ScalarSets()
    x = MOI.VariableIndex(1)
    @test_throws(
        MOI.UnsupportedConstraint{MOI.VariableIndex,MOI.ZeroOne}(),
        MOI.add_constraint(model.constraints, x, MOI.ZeroOne()),
    )
    src = MOI.Utilities.Model{Float64}()
    index_map = MOI.Utilities.IndexMap()
    @test_throws(
        MOI.UnsupportedConstraint{MOI.VariableIndex,MOI.ZeroOne}(),
        MOI.Utilities._allocate_constraints(
            model.constraints,
            src,
            index_map,
            MOI.VariableIndex,
            MOI.ZeroOne,
        ),
    )
    MOI.Utilities.final_touch(model, index_map)
    @test_throws AssertionError MOI.Utilities.final_touch(model, index_map)
    MOI.Utilities.final_touch(model, nothing)
    return
end

MOI.Utilities.@product_of_sets(_EqualTos, MOI.EqualTo{T},)

function _equality_constraints(
    A::AbstractMatrix{T},
    b::AbstractVector{T},
) where {T}
    sets = _EqualTos{T}()
    for _ in eachindex(b)
        MOI.Utilities.add_set(
            sets,
            MOI.Utilities.set_index(sets, MOI.EqualTo{T}),
        )
    end
    MOI.Utilities.final_touch(sets)
    constants = MOI.Utilities.Hyperrectangle(b, b)
    model = MOI.Utilities.MatrixOfConstraints{T}(A, constants, sets)
    model.final_touch = true
    return model
end

function test_constraint_bounds()
    model = _equality_constraints([1.0 2.0; 3.0 4.0], [5.0, 6.0])
    @test MOI.Utilities.constraint_bounds(model) === model.constants
    return
end

# Inspired from MatrixOfConstraints
function test_lp_standard_form()
    s = """
    variables: x1, x2
    minobjective: 7x1 + 8x2
    cx1: x1 >= 0.0
    cx2: x2 >= 0.0
    c1::Complex{Float64}: (1 - 3im) * x1       == 5.0 - im
    c2::Complex{Float64}: (3 + 2im) * x1 + 4x2 == 6.0 + im
    """
    expected = MOI.Utilities.UniversalFallback(MOI.Utilities.Model{Float64}())
    MOI.Utilities.loadfromstring!(expected, s)
    var_names = ["x1", "x2"]
    con_names = ["c1", "c2"]
    A = SparseArrays.sparse([1.0 - 3im 0.0; 3.0 + 2im 4.0])
    b = [5.0 - im, 6.0 + im]
    for _A in [
        A,
        LinearAlgebra.transpose(copy(LinearAlgebra.transpose(A))),
        (copy(A'))',
    ]
        form = MOI.Utilities.GenericModel{Float64}(
            expected.model.objective,
            expected.model.variables,
            _equality_constraints(_A, b),
        )
        model = MOI.Utilities.UniversalFallback(MOI.Utilities.Model{Float64}())
        MOI.copy_to(MOI.Bridges.Constraint.Scalarize{ComplexF64}(model), form)
        MOI.set(model, MOI.VariableName(), MOI.VariableIndex.(1:2), var_names)
        F, S = MOI.ScalarAffineFunction{ComplexF64}, MOI.EqualTo{ComplexF64}
        ci = MOI.ConstraintIndex{F,S}.(1:2)
        MOI.set(model, MOI.ConstraintName(), ci, con_names)
        MOI.Test.util_test_models_equal(model, expected, var_names, con_names)
    end
    return
end

MOI.Utilities.@product_of_sets(
    _ConeSets,
    MOI.Zeros,
    MOI.Nonnegatives,
    MOI.SecondOrderCone,
)

function _coefficient_types(::Type{T}, ::Type{I}) where {T,I}
    P = MOI.Utilities.MutableSparseMatrixCSC{T,Int,I}
    return [P, LinearAlgebra.Transpose{T,P}, LinearAlgebra.Adjoint{T,P}]
end

function _to_sparse(A::MOI.Utilities.MutableSparseMatrixCSC{T}) where {T}
    return convert(SparseArrays.SparseMatrixCSC{T,Int}, A)
end

function _to_sparse(A::LinearAlgebra.Transpose)
    return copy(LinearAlgebra.transpose(_to_sparse(parent(A))))
end

function _to_sparse(A::LinearAlgebra.Adjoint)
    return copy(LinearAlgebra.adjoint(_to_sparse(parent(A))))
end

function _new_cone_model(::Type{T}, ::Type{AT}) where {T,AT}
    return MOI.Utilities.GenericOptimizer{
        T,
        MOI.Utilities.ObjectiveContainer{T},
        MOI.Utilities.FreeVariables,
        MOI.Utilities.MatrixOfConstraints{T,AT,Vector{T},_ConeSets{T}},
    }()
end

function _test_transposed_copy_to(::Type{T}, ::Type{I}) where {T,I}
    src = MOI.Utilities.UniversalFallback(MOI.Utilities.Model{real(T)}())
    x, y, z = MOI.add_variables(src, 3)
    # Rows with no terms at the start, in the middle and at the end of
    # functions, terms not sorted by output index, and set types added in a
    # different order than the rows of `_ConeSets`.
    funcs_sets = [
        (
            MOI.VectorAffineFunction(
                [
                    MOI.VectorAffineTerm(3, MOI.ScalarAffineTerm(T(5), y)),
                    MOI.VectorAffineTerm(1, MOI.ScalarAffineTerm(T(3), z)),
                    MOI.VectorAffineTerm(1, MOI.ScalarAffineTerm(T(2), x)),
                ],
                T[1, 4, 0],
            ),
            MOI.Nonnegatives(3),
        ),
        (
            MOI.VectorAffineFunction(
                [
                    MOI.VectorAffineTerm(2, MOI.ScalarAffineTerm(T(1), x)),
                    MOI.VectorAffineTerm(3, MOI.ScalarAffineTerm(T(1), y)),
                    MOI.VectorAffineTerm(3, MOI.ScalarAffineTerm(T(1), z)),
                ],
                T[7, 0, 0],
            ),
            MOI.SecondOrderCone(3),
        ),
        (
            MOI.VectorAffineFunction(
                [MOI.VectorAffineTerm(1, MOI.ScalarAffineTerm(-T(1), x))],
                T[1],
            ),
            MOI.Zeros(1),
        ),
        (
            MOI.VectorAffineFunction(
                [MOI.VectorAffineTerm(1, MOI.ScalarAffineTerm(T(6), z))],
                T[0],
            ),
            MOI.Nonnegatives(1),
        ),
    ]
    cis = [MOI.add_constraint(src, f, s) for (f, s) in funcs_sets]
    expected = nothing
    for AT in _coefficient_types(T, I)
        model = _new_cone_model(T, AT)
        @test model.constraints.coefficients isa AT
        index_map = MOI.copy_to(model, src)
        A = _to_sparse(model.constraints.coefficients)
        @test size(A) == (8, 3)
        if expected === nothing
            expected = A
        else
            @test A == expected
        end
        for (ci, (f, _)) in zip(cis, funcs_sets)
            g = MOI.get(model, MOI.ConstraintFunction(), index_map[ci])
            @test g ≈ MOI.Utilities.map_indices(index_map, f)
        end
        MOI.empty!(model)
        @test MOI.is_empty(model)
        @test size(_to_sparse(model.constraints.coefficients)) == (0, 0)
    end
    return
end

function test_transposed_copy_to()
    for I in [MOI.Utilities.OneBasedIndexing, MOI.Utilities.ZeroBasedIndexing]
        _test_transposed_copy_to(Int, I)
        _test_transposed_copy_to(Complex{Int}, I)
    end
    return
end

function test_transposed_modify()
    T = Complex{Int}
    for AT in _coefficient_types(T, MOI.Utilities.OneBasedIndexing)
        model = MOI.Utilities.GenericOptimizer{
            T,
            MOI.Utilities.ObjectiveContainer{T},
            MOI.Utilities.FreeVariables,
            MOI.Utilities.MatrixOfConstraints{
                T,
                AT,
                MOI.Utilities.Hyperrectangle{T},
                _EqualTos{T},
            },
        }()
        x = MOI.add_variable(model)
        y = MOI.add_variable(model)
        z = MOI.add_variable(model)
        c = MOI.add_constraint(
            model,
            (2 + im) * x + T(3) * y,
            MOI.EqualTo(T(1)),
        )
        d = MOI.add_constraint(model, T(1) * z, MOI.EqualTo(T(1)))
        MOI.Utilities.final_touch(model, nothing)
        MOI.modify(model, c, MOI.ScalarCoefficientChange(x, 5 - 2im))
        @test MOI.get(model, MOI.ConstraintFunction(), c) ≈
              (5 - 2im) * x + T(3) * y
        @test _to_sparse(model.constraints.coefficients) == [5-2im 3 0; 0 0 1]
        MOI.modify(model, c, MOI.ScalarCoefficientChange(y, T(0)))
        @test MOI.get(model, MOI.ConstraintFunction(), c) ≈ (5 - 2im) * x
        @test_throws(
            MOI.ModifyConstraintNotAllowed,
            MOI.modify(model, d, MOI.ScalarCoefficientChange(x, T(1))),
        )
    end
    return
end

function test_transposed_load_terms_unsorted_index_map()
    P = MOI.Utilities.MutableSparseMatrixCSC{
        Int,
        Int,
        MOI.Utilities.OneBasedIndexing,
    }
    A = MOI.Utilities._new_coefficients(LinearAlgebra.Transpose{Int,P})
    x = MOI.VariableIndex.(1:3)
    MOI.empty!(A)
    MOI.Utilities.add_columns(A, 2)
    MOI.Utilities.add_column(A)
    MOI.Utilities.set_number_of_rows(A, 2)
    index_map = Dict(x[1] => x[3], x[2] => x[2], x[3] => x[1])
    func = MOI.VectorAffineFunction(
        MOI.VectorAffineTerm.([1, 1, 2], MOI.ScalarAffineTerm.([1, 2, 3], x)),
        [0, 0],
    )
    MOI.Utilities.allocate_terms(A, index_map, func)
    @test_throws ErrorException MOI.Utilities.load_terms(A, index_map, func, 1)
    MOI.Utilities.load_terms(A, index_map, func, 0)
    MOI.Utilities.final_touch(A)
    @test parent(A).rowval == [2, 3, 1]
    @test parent(A).nzval == [2, 1, 3]
    @test _to_sparse(A) == [0 2 1; 3 0 0]
    return
end

end

TestMatrixOfConstraints.runtests()
