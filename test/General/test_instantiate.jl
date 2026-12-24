# Copyright (c) 2017: Miles Lubin and contributors
# Copyright (c) 2017: Google Inc.
#
# Use of this source code is governed by an MIT-style license that can be found
# in the LICENSE.md file or at https://opensource.org/licenses/MIT.

module TestInstantiate

using Test
import MathOptInterface as MOI

function runtests()
    for name in names(@__MODULE__; all = true)
        if startswith("$name", "test_")
            @testset "$(name)" begin
                getfield(@__MODULE__, name)()
            end
        end
    end
end

struct DummyOptimizer <: MOI.AbstractOptimizer end

MOI.is_empty(::DummyOptimizer) = true

function MOI.default_cache(::DummyOptimizer, ::Type{T}) where {T}
    return MOI.Utilities.Model{T}()
end

function _test_instantiate(T)
    function f()
        return MOI.Utilities.MockOptimizer(
            MOI.Utilities.UniversalFallback(MOI.Utilities.Model{T}()),
        )
    end
    optimizer_constructor =
        MOI.OptimizerWithAttributes(f, MOI.Silent() => true, "a" => 1, "b" => 2)
    optimizer = MOI.instantiate(optimizer_constructor)
    @test optimizer isa MOI.Utilities.MockOptimizer{
        MOI.Utilities.UniversalFallback{MOI.Utilities.Model{T}},
        Float64,
    }
    @test MOI.get(optimizer, MOI.Silent())
    optimizer = MOI.instantiate(optimizer_constructor, with_bridge_type = T)
    @test optimizer isa MOI.Bridges.LazyBridgeOptimizer{
        MOI.Utilities.MockOptimizer{
            MOI.Utilities.UniversalFallback{MOI.Utilities.Model{T}},
            Float64,
        },
    }
    @test MOI.get(optimizer, MOI.Silent())
    @test MOI.get(optimizer, MOI.RawOptimizerAttribute("a")) == 1
    @test MOI.get(optimizer, MOI.RawOptimizerAttribute("b")) == 2

    optimizer_constructor = MOI.OptimizerWithAttributes(DummyOptimizer, [])
    optimizer = MOI.instantiate(optimizer_constructor)
    @test optimizer isa DummyOptimizer
    optimizer = MOI.instantiate(optimizer_constructor, with_bridge_type = T)
    @test optimizer isa MOI.Bridges.LazyBridgeOptimizer{
        MOI.Utilities.CachingOptimizer{DummyOptimizer,MOI.Utilities.Model{T}},
    }
    err = ErrorException(
        "The provided `optimizer_constructor` returned a non-empty optimizer.",
    )
    function g()
        model = f()
        MOI.add_variable(model)
        return model
    end
    @test_throws err MOI.instantiate(g)
    @test_throws err MOI.instantiate(g, with_bridge_type = T)
    optimizer_constructor = MOI.OptimizerWithAttributes(g)
    @test_throws err MOI.instantiate(optimizer_constructor)
    @test_throws err MOI.instantiate(
        optimizer_constructor,
        with_bridge_type = T,
    )

    err = ErrorException(MOI._INSTANTIATE_NOT_CALLABLE_MESSAGE)
    @test_throws err MOI.OptimizerWithAttributes(1)
    @test_throws err MOI.OptimizerWithAttributes(1, MOI.Silent() => true)
    @test_throws err MOI.instantiate(1)
    @test_throws err MOI.instantiate(1, with_bridge_type = T)

    err = ErrorException(
        "The provided `optimizer_constructor` returned an object of type " *
        "$Int. Expected a MathOptInterface.ModelLike.",
    )
    h() = 1
    @test_throws err MOI.instantiate(h)
    @test_throws err MOI.instantiate(h, with_bridge_type = T)
    optimizer_constructor = MOI.OptimizerWithAttributes(h)
    @test_throws err MOI.instantiate(optimizer_constructor)
    @test_throws err MOI.instantiate(
        optimizer_constructor,
        with_bridge_type = T,
    )
end

function test_instantiate_Float64()
    _test_instantiate(Float64)
    return
end

function test_instantiate_Int()
    _test_instantiate(Int)
    return
end

function test_get_set_Optimizer_with_attributes()
    opt = MOI.OptimizerWithAttributes() do
        return MOI.Utilities.UniversalFallback(MOI.Utilities.Model{Float64}())
    end
    @test MOI.get(opt, MOI.Silent()) === nothing
    MOI.set(opt, MOI.Silent(), true)
    @test MOI.get(opt, MOI.Silent()) == true
    @test MOI.get(opt, MOI.RawOptimizerAttribute("a")) === nothing
    MOI.set(opt, MOI.RawOptimizerAttribute("a"), 1.0)
    @test MOI.get(opt, MOI.RawOptimizerAttribute("a")) == 1.0
    MOI.set(opt, MOI.RawOptimizerAttribute("a"), 2.0)
    @test MOI.get(opt, MOI.RawOptimizerAttribute("a")) == 2.0
    return
end

function test_instantiate_with_cache_type()
    function f(::Type{T}) where {T}
        return MOI.Utilities.MockOptimizer(
            MOI.Utilities.UniversalFallback(MOI.Utilities.Model{T}()),
        )
    end
    function inner_type(::Type{T}) where {T}
        return MOI.Utilities.UniversalFallback{MOI.Utilities.Model{T}}
    end
    function mock_type(::Type{T}) where {T}
        return MOI.Utilities.MockOptimizer{inner_type(T),Float64}
    end
    for T in (Int, Float64)
        mock, inner = mock_type(T), inner_type(T)
        # Check with no arguments provided
        model = MOI.instantiate(() -> f(T))
        @test typeof(model) == mock
        # Check with only with_bridge_type
        model = MOI.instantiate(() -> f(T); with_bridge_type = T)
        @test typeof(model) == MOI.Bridges.LazyBridgeOptimizer{mock}
        # Check with only with_cache_type
        model = MOI.instantiate(() -> f(T); with_cache_type = T)
        @test typeof(model) == MOI.Utilities.CachingOptimizer{mock,inner}
        # Check with both with_cache_type and with_bridge_type
        model = MOI.instantiate(; with_cache_type = T, with_bridge_type = T) do
            return f(T)
        end
        @test typeof(model) == MOI.Bridges.LazyBridgeOptimizer{
            MOI.Utilities.CachingOptimizer{mock,inner},
        }
    end
    @test_throws(
        ErrorException(
            "If both provided, `with_bridge_type` and `with_cache_type` must " *
            "be the same type. Got `with_bridge_type = $Float64` and " *
            "`with_cache_type = $Int`",
        ),
        MOI.instantiate(; with_cache_type = Int, with_bridge_type = Float64) do
            return f(Int)
        end
    )
    return
end

# Loading the inner optimizer in one shot does not require incremental support.
struct BatchLayer <: MOI.AbstractOptimizer
    inner::MOI.ModelLike
end

MOI.requires_incremental_interface(::Type{BatchLayer}) = false

MOI.is_empty(model::BatchLayer) = MOI.is_empty(model.inner)

function test_layers()
    Caching = MOI.Utilities.CachingOptimizer
    for T in (Float32, Float64)
        Bridge = MOI.Bridges.Optimizer{T}
        @test MOI.requires_incremental_interface(Bridge)
        @test !MOI.requires_incremental_interface(Caching)
        inner = MOI.layers(BatchLayer, DummyOptimizer)
        stack = MOI.layers(Bridge, Bridge, inner)
        model = MOI.instantiate(stack)
        @test model isa MOI.Bridges.LazyBridgeOptimizer
        @test model.model isa MOI.Bridges.LazyBridgeOptimizer
        cached = model.model.model
        @test cached isa Caching
        @test cached.model_cache isa
              MOI.Utilities.UniversalFallback{MOI.Utilities.Model{T}}
        @test cached.optimizer isa BatchLayer
        @test cached.optimizer.inner isa DummyOptimizer
        @test typeof(
            MOI.instantiate(MOI.layers(Bridge, inner); with_bridge_type = T),
        ) == typeof(model)
        @test typeof(
            MOI.instantiate(
                MOI.layers(Bridge, Bridge, BatchLayer, DummyOptimizer),
            ),
        ) == typeof(model)
        # An explicit cache is also sufficient for the outer bridge.
        model = MOI.instantiate(MOI.layers(Bridge, Caching, DummyOptimizer))
        @test model.model isa Caching{DummyOptimizer,MOI.Utilities.Model{T}}
        model = MOI.instantiate(DummyOptimizer; with_cache_type = T)
        @test model isa Caching{DummyOptimizer,MOI.Utilities.Model{T}}
    end
    return
end

struct BridgedLayer{T} <: MOI.AbstractOptimizer
    inner::MOI.ModelLike
end

MOI.coefficient_type(::Type{BridgedLayer{T}}) where {T<:Number} = T

MOI.is_empty(model::BridgedLayer) = MOI.is_empty(model.inner)
MOI.supports_incremental_interface(::BridgedLayer) = true

function MOI.inner_bridge_type(::Type{BridgedLayer{T}}, ::Type) where {T}
    return T
end

function MOI.inner_bridge_type(
    ::Type{BridgedLayer{Nothing}},
    ::Type{T},
) where {T}
    return T
end

function test_inner_bridge_type()
    B32, B64 = MOI.Bridges.Optimizer{Float32}, MOI.Bridges.Optimizer{Float64}
    L = BridgedLayer{Float32}
    factory = MOI.layers(L, DummyOptimizer)
    raw = MOI.instantiate(factory)
    @test raw.inner.model_cache isa MOI.Utilities.Model{Float32}
    @test raw.inner.optimizer isa DummyOptimizer

    # An attributed, nested factory still receives the outer bridge request.
    nested = MOI.layers(identity, MOI.OptimizerWithAttributes(factory))
    model = MOI.instantiate(nested; with_bridge_type = Float64)
    inner = model.model.inner
    @test inner isa MOI.Bridges.LazyBridgeOptimizer
    @test inner.model isa MOI.Utilities.CachingOptimizer{
        DummyOptimizer,
        MOI.Utilities.Model{Float32},
    }

    # An explicit matching bridge satisfies the request. A different explicit
    # coefficient type keeps its own position in the stack.
    for inner_factory in (
        MOI.layers(B32, DummyOptimizer),
        MOI.OptimizerWithAttributes(MOI.layers(B32, DummyOptimizer)),
    )
        model = MOI.instantiate(MOI.layers(B64, L, inner_factory))
        @test typeof(model.model.inner) === typeof(inner)
    end
    model = MOI.instantiate(MOI.layers(B64, L, B64, DummyOptimizer))
    @test model.model.inner.model isa MOI.Bridges.LazyBridgeOptimizer
    @test model.model.inner.model.model.model_cache isa
          MOI.Utilities.Model{Float64}

    # Each opted-in layer gets its own boundary. A bridge in the middle only
    # enables the trait for the layers below it.
    model = MOI.instantiate(
        MOI.layers(L, B64, L, BridgedLayer{Nothing}, DummyOptimizer),
    )
    @test model.inner.model isa L
    @test model.inner.model.inner.model isa BridgedLayer{Nothing}
    @test typeof(model.inner.model.inner.model.inner) === typeof(inner)
    return
end

function test_without_inner_bridge()
    B32, B64 = MOI.Bridges.Optimizer{Float32}, MOI.Bridges.Optimizer{Float64}
    Layer = BridgedLayer{Float64}
    wrapped = MOI.without_inner_bridge(Layer)
    @test isnothing(MOI.inner_bridge_type(wrapped, Float32))

    # Skipping Layer's Float64 bridge passes Float32 on to the next layer.
    model = MOI.instantiate(
        MOI.layers(B32, wrapped, BridgedLayer{Nothing}, DummyOptimizer),
    )
    @test model.model isa Layer
    @test model.model.inner isa BridgedLayer{Nothing}
    inner = model.model.inner.inner
    @test inner isa MOI.Bridges.LazyBridgeOptimizer
    @test inner.model.model_cache isa MOI.Utilities.Model{Float32}

    # The first Layer still requests B64. The explicit B32 below the second
    # occurrence is also part of the resulting stack.
    model = MOI.instantiate(
        MOI.layers(
            Layer,
            MOI.without_inner_bridge(B64),
            wrapped,
            B32,
            DummyOptimizer,
        );
        with_bridge_type = Float32,
    )
    @test model.model isa Layer
    @test model.model.inner isa MOI.Bridges.LazyBridgeOptimizer
    @test model.model.inner.model isa Layer
    @test typeof(model.model.inner.model.inner) === typeof(inner)
    return
end

function test_layer_factory()
    calls = Ref(0)
    function solver()
        calls[] += 1
        return MOI.Utilities.MockOptimizer()
    end
    factory =
        MOI.layers(identity, MOI.OptimizerWithAttributes(solver, "a" => 1))
    @test calls[] == 0
    a = MOI.instantiate(
        MOI.OptimizerWithAttributes(factory, MOI.Silent() => true),
    )
    b = factory()
    @test calls[] == 2
    @test a !== b
    @test MOI.get(a, MOI.Silent())
    @test MOI.get(b, MOI.RawOptimizerAttribute("a")) == 1
    @test MOI.layers(solver) === solver
    return
end

# This layer modifies the model between solves and needs a mutable cache.
struct ModifyingLayer{T} <: MOI.AbstractOptimizer
    inner::MOI.ModelLike
end

MOI.is_empty(model::ModifyingLayer) = MOI.is_empty(model.inner)

MOI.coefficient_type(::Type{ModifyingLayer{T}}) where {T} = T

function MOI.default_cache(layer::Type{<:ModifyingLayer}, ::MOI.ModelLike)
    return MOI.Utilities.UniversalFallback(
        MOI.Utilities.Model{MOI.coefficient_type(layer)}(),
    )
end

function test_layer_default_cache()
    model = MOI.instantiate(MOI.layers(ModifyingLayer{Float32}, DummyOptimizer))
    @test model.inner.model_cache isa
          MOI.Utilities.UniversalFallback{MOI.Utilities.Model{Float32}}
    @test model.inner.optimizer isa DummyOptimizer
    incremental = MOI.instantiate(
        MOI.layers(ModifyingLayer{Float32}, MOI.Utilities.MockOptimizer),
    )
    @test incremental.inner isa MOI.Utilities.CachingOptimizer
    @test incremental.inner.optimizer isa MOI.Utilities.MockOptimizer
    return
end

function test_without_inner_bridge_layer_construction()
    # CachingOptimizer specializes instantiate(layer, factory).
    Caching = MOI.Utilities.CachingOptimizer
    model = MOI.instantiate(
        MOI.layers(
            BridgedLayer{Float32},
            MOI.without_inner_bridge(Caching),
            DummyOptimizer,
        ),
    ).inner
    @test model isa Caching{DummyOptimizer,MOI.Utilities.Model{Float32}}

    # ModifyingLayer requests a mutable cache even for an incremental solver.
    model = MOI.instantiate(
        MOI.without_inner_bridge(ModifyingLayer{Float32}),
        MOI.Utilities.MockOptimizer,
    )
    @test model isa ModifyingLayer
    @test model.inner.model_cache isa
          MOI.Utilities.UniversalFallback{MOI.Utilities.Model{Float32}}
    return
end

function test_cache_coefficient_type()
    B64 = MOI.Bridges.Optimizer{Float64}
    L32 = MOI.without_inner_bridge(BridgedLayer{Float32})
    @test MOI.coefficient_type(L32) === Float32
    for factory in (
        MOI.layers(L32, DummyOptimizer),
        MOI.layers(L32, MOI.Utilities.CachingOptimizer, DummyOptimizer),
    )
        model = MOI.instantiate(MOI.layers(B64, factory))
        @test model.model.inner.model_cache isa MOI.Utilities.Model{Float32}
    end
    # A missing type is queried only when the layer actually needs a cache.
    @test MOI.instantiate(MOI.layers(identity, MOI.Utilities.Model{Int})) isa
          MOI.Utilities.Model{Int}
    @test !applicable(MOI.coefficient_type, identity)
    @test_throws MethodError MOI.instantiate(
        MOI.layers(identity, DummyOptimizer),
    )
    @test MOI.instantiate(MOI.layers(BatchLayer, DummyOptimizer)).inner isa
          DummyOptimizer
    # Standalone and explicitly placed caches work with untyped layers, too.
    Caching = MOI.Utilities.CachingOptimizer
    for factory in (
        MOI.layers(Caching, DummyOptimizer),
        MOI.layers(identity, Caching, DummyOptimizer),
    )
        @test MOI.instantiate(factory).model_cache isa
              MOI.Utilities.Model{Float64}
    end
    @test MOI.instantiate(Caching, DummyOptimizer).model_cache isa
          MOI.Utilities.Model{Float64}
    return
end

function test_single_bridge_cache_coefficient_type()
    # Exercise every built-in single-bridge constructor, including opt-in
    # bridges and aliases whose coefficient is not the first type parameter.
    for mod in
        (MOI.Bridges.Variable, MOI.Bridges.Constraint, MOI.Bridges.Objective)
        for name in names(mod; all = true)
            if !isdefined(mod, name)
                continue
            end
            layer = getfield(mod, name)
            if layer isa UnionAll &&
               layer <: mod.SingleBridgeOptimizer &&
               layer !== mod.SingleBridgeOptimizer
                @test MOI.coefficient_type(layer{Float32}) === Float32
            end
        end
    end
    layer = MOI.Bridges.Constraint.NumberConversion{Float32}
    model = MOI.instantiate(
        MOI.layers(layer, DummyOptimizer);
        with_bridge_type = Float64,
    )
    @test model.model.model.model_cache isa MOI.Utilities.Model{Float32}
    return
end

function test_adjacent_single_bridge_layers()
    Single = MOI.Bridges.Constraint.GreaterToLess{Float64}
    Full = MOI.Bridges.Optimizer{Float64}
    Solver = MOI.Utilities.Model{Float64}
    @test isnothing(MOI.inner_bridge_type(Single, Float64))
    outer = MOI.instantiate(MOI.layers(Full, Single, Solver))
    @test outer.model.model isa Solver
    both = MOI.instantiate(MOI.layers(Full, Single, Full, Solver))
    @test both.model.model isa MOI.Bridges.LazyBridgeOptimizer{Solver}
    model = MOI.instantiate(
        MOI.layers(
            MOI.Bridges.Constraint.GreaterToLess{Float64},
            MOI.Bridges.Constraint.Vectorize{Float64},
            MOI.Utilities.Model{Float64},
        ),
    )
    x = MOI.add_variable(model)
    ci = MOI.add_constraint(model, 2.0 * x, MOI.GreaterThan(1.0))
    @test MOI.is_valid(model, ci)
    @test MOI.get(model, MOI.ConstraintSet(), ci) == MOI.GreaterThan(1.0)
    @test MOI.get(model.model.model, MOI.ListOfConstraintTypesPresent()) ==
          [(MOI.VectorAffineFunction{Float64}, MOI.Nonpositives)]
    MOI.delete(model, ci)
    @test !MOI.is_valid(model, ci)
    @test isempty(
        MOI.get(model.model.model, MOI.ListOfConstraintTypesPresent()),
    )
    return
end

function test_invalid_layer()
    M = MOI.Utilities.Model{Float64}
    @test_throws ErrorException(
        "The layer constructor `1` must accept an inner model of type `$M`.",
    ) MOI.instantiate(MOI.layers(1, M))
    @test_throws ErrorException(
        "The provided `optimizer_constructor` returned an object of type " *
        "$Int. Expected a MathOptInterface.ModelLike.",
    ) MOI.instantiate(MOI.layers(_ -> 1, M))
    function fill_model(model)
        MOI.add_variable(model)
        return model
    end
    @test_throws ErrorException(
        "The provided `optimizer_constructor` returned a non-empty optimizer.",
    ) MOI.instantiate(MOI.layers(fill_model, M))
    return
end

function test_to_param_OptimizerWithAttributes()
    @test_throws(
        ErrorException(
            "Expected an optimizer attribute or a string, got `1` which is a `$(Int)`.",
        ),
        MOI.OptimizerWithAttributes(MOI.Utilities.Model{Float64}, 1 => 2),
    )
    return
end

end

TestInstantiate.runtests()
