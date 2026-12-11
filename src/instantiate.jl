# Copyright (c) 2017: Miles Lubin and contributors
# Copyright (c) 2017: Google Inc.
#
# Use of this source code is governed by an MIT-style license that can be found
# in the LICENSE.md file or at https://opensource.org/licenses/MIT.

"""
    struct OptimizerWithAttributes
        optimizer_constructor
        params::Vector{Pair{AbstractOptimizerAttribute,<:Any}}
    end

Object grouping an optimizer constructor and a list of optimizer attributes.
Instances are created with [`instantiate`](@ref).
"""
struct OptimizerWithAttributes
    # Function that takes zero arguments and returns a new optimizer.
    # The type of the function could be
    # * `Function`: a function, or
    # * `Type`: a type, or
    # * `UnionAll`: a type with missing parameters.
    optimizer_constructor::Any
    params::Vector{Pair{AbstractOptimizerAttribute,Any}}
end

_to_param(param::Pair{<:AbstractOptimizerAttribute}) = param

function _to_param(param::Pair{String})
    return RawOptimizerAttribute(param.first) => param.second
end

function _to_param(param::Pair)
    return error(
        "Expected an optimizer attribute or a string, got `$(param.first)` which is a `$(typeof(param.first))`.",
    )
end

"""
    OptimizerWithAttributes(optimizer_constructor, params::Pair...)

Create an [`OptimizerWithAttributes`](@ref) with the parameters `params`.
"""
function OptimizerWithAttributes(
    optimizer_constructor,
    args::Vararg{Pair,N},
) where {N}
    if !applicable(optimizer_constructor)
        error(_INSTANTIATE_NOT_CALLABLE_MESSAGE)
    end
    params =
        Pair{AbstractOptimizerAttribute,Any}[_to_param(arg) for arg in args]
    return OptimizerWithAttributes(optimizer_constructor, params)
end

function get(opt::OptimizerWithAttributes, attr::AbstractOptimizerAttribute)
    for (param, value) in opt.params
        if param == attr
            return value
        end
    end
    return nothing
end

function set(
    opt::OptimizerWithAttributes,
    attr::AbstractOptimizerAttribute,
    value,
)
    for (i, (param, _)) in enumerate(opt.params)
        if param == attr
            opt.params[i] = attr => value
            return
        end
    end
    push!(opt.params, attr => value)
    return
end

const _INSTANTIATE_NOT_CALLABLE_MESSAGE =
    "The provided `optimizer_constructor` is invalid. It must be callable with zero " *
    "arguments. For example, \"Ipopt.Optimizer\" or " *
    "\"() -> ECOS.Optimizer()\". It should not be an instantiated optimizer " *
    "like \"Ipopt.Optimizer()\" or \"ECOS.Optimizer()\". " *
    "(Note the difference in parentheses!)"

struct _OptimizerLayer
    layer::Any
    inner::Any
end

"""
    layers(layer, ..., optimizer_constructor)

Return an optimizer factory with layers ordered from outermost to innermost.
The last argument is any factory accepted by [`instantiate`](@ref). By default,
each preceding constructor takes the instantiated inner model as its argument.
Instantiating the same factory twice builds two independent stacks.

By default, insert a [`Utilities.CachingOptimizer`](@ref) if the layer
[`requires_incremental_interface`](@ref) and its inner model returns `false`
for [`supports_incremental_interface`](@ref). The cache uses the requesting
layer's [`coefficient_type`](@ref). A layer can specialize [`default_cache`](@ref)
if it needs additional operations. To force a cache at a particular position,
include `Utilities.CachingOptimizer` there. An explicit cache uses its
immediately enclosing layer's coefficient type, or `Float64` when that layer
does not declare one or the cache is outermost.

A full [`Bridges.Optimizer`](@ref) enables automatic bridges below the layers
that opt in via [`inner_bridge_type`](@ref). JuMP supplies this outer bridge by
default. Without a full bridge, the stack contains only the requested layers
and any necessary caches. Use [`without_inner_bridge`](@ref) to skip an
automatic bridge at a particular layer.

## Examples

JuMP adds its usual outer bridge when it receives a layered factory.

```julia
import ParametricOptInterface as POI
model = JuMP.Model(MOI.layers(POI.Optimizer, HiGHS.Optimizer))
```

Dualization opts in to reformulate its dual cones for SCS.

```julia
model = JuMP.Model(MOI.layers(Dualization.DualOptimizer, SCS.Optimizer))
```

A caller can follow a single bridge with a full bridge to reformulate the
constraints that the single bridge produces.

```julia
factory = MOI.layers(
    MOI.Bridges.Constraint.GreaterToLess{Float64},
    MOI.Bridges.Optimizer{Float64},
    SCS.Optimizer,
)
```
"""
layers(optimizer_constructor) = optimizer_constructor

function layers(layer, inner, rest...)
    return _OptimizerLayer(layer, layers(inner, rest...))
end

(factory::_OptimizerLayer)() = instantiate(factory)

"""
    requires_incremental_interface(layer)

Return whether the layer constructor `layer` needs an inner model that supports
incremental construction. [`layers`](@ref) assumes `true` by default. Layers
that load their inner model using [`copy_to`](@ref) or two-argument
[`optimize!`](@ref) can return `false` to accept a copy-only optimizer. Layers
that need an automatic cache must implement [`coefficient_type`](@ref).

```julia
MOI.requires_incremental_interface(::Type{<:MyBatchLayer}) = false
```
"""
requires_incremental_interface(layer) = true

requires_incremental_interface(::Type{Utilities.CachingOptimizer}) = false

"""
    inner_bridge_type(layer, ::Type{T}) where {T}

Given a full bridge with coefficient type `T` above the layer constructor
`layer`, return the coefficient type `R` for a full bridge immediately below
the layer, or `nothing` (the default) to pass the request to the next layer.
Returning `R` is equivalent to inserting `Bridges.Optimizer{R}` in
[`layers`](@ref). An explicit full bridge of the same type at that position
already satisfies the request.

Opt in when a public operation of the layer needs to produce a formulation
that its inner optimizer may support through bridges, or needs to see a
formulation before a bridge rewrites it. A dualization layer can use its own
coefficient type for the dual cones it constructs.

```julia
MOI.inner_bridge_type(::Type{MyDualOptimizer{R}}, ::Type) where {R} = R
```

The query is used only below a full bridge. Each full bridge supplies its own
coefficient type for subsequent queries. Single bridges and caching optimizers
use the default.
"""
inner_bridge_type(layer, ::Type) = nothing

struct _WithoutInnerBridge
    layer::Any
end

coefficient_type(wrapper::_WithoutInnerBridge) = coefficient_type(wrapper.layer)

"""
    without_inner_bridge(layer)

Use `without_inner_bridge(layer)` in [`layers`](@ref) to skip the automatic
bridge requested by [`inner_bridge_type`](@ref) for this occurrence of `layer`.
Subsequent layers can still request their own bridges, and explicit bridges
keep their positions. [`instantiate`](@ref) uses the original layer constructor
and its usual cache policy.

```julia
factory = MOI.layers(
    DiffOpt.Optimizer,
    MOI.without_inner_bridge(POI.Optimizer),
    Dualization.DualOptimizer,
    HiGHS.Optimizer,
)
model = JuMP.Model(factory)
```
"""
without_inner_bridge(layer) = _WithoutInnerBridge(layer)

# Explicit bridge and cache constructors are recognized when placing layers.
without_inner_bridge(bridge::Type{<:Bridges.Optimizer}) = bridge
without_inner_bridge(cache::Type{Utilities.CachingOptimizer}) = cache

_outer_layer(factory) = nothing
_outer_layer(factory::_OptimizerLayer) = factory.layer
function _outer_layer(factory::OptimizerWithAttributes)
    return _outer_layer(factory.optimizer_constructor)
end

_with_inner_bridges(factory, T) = factory

function _with_inner_bridges(factory::OptimizerWithAttributes, T)
    inner = _with_inner_bridges(factory.optimizer_constructor, T)
    return OptimizerWithAttributes(inner, factory.params)
end

function _with_inner_bridges(factory::_OptimizerLayer, T)
    if factory.layer isa Type{<:Bridges.Optimizer}
        # This bridge will visit its inner layers with its own coefficient type.
        return factory
    end
    R = inner_bridge_type(factory.layer, T)
    inner = factory.inner
    if R === nothing
        inner = _with_inner_bridges(inner, T)
    elseif _outer_layer(inner) !== Bridges.Optimizer{R}
        inner = layers(Bridges.Optimizer{R}, inner)
    end
    return layers(factory.layer, inner)
end

function _check_optimizer(optimizer)
    if !isa(optimizer, ModelLike)
        error(
            "The provided `optimizer_constructor` returned an object of type " *
            "$(typeof(optimizer)). Expected a " *
            "MathOptInterface.ModelLike.",
        )
    end
    if !is_empty(optimizer)
        error(
            "The provided `optimizer_constructor` returned a non-empty optimizer.",
        )
    end
    return optimizer
end

function _instantiate_and_check(
    (@nospecialize optimizer_constructor),
    cache_for,
)
    if !applicable(optimizer_constructor)
        error(_INSTANTIATE_NOT_CALLABLE_MESSAGE)
    end
    return _check_optimizer(optimizer_constructor())
end

function _instantiate_and_check(
    optimizer_constructor::OptimizerWithAttributes,
    cache_for,
)
    optimizer = _instantiate_and_check(
        optimizer_constructor.optimizer_constructor,
        cache_for,
    )
    for param in optimizer_constructor.params
        set(optimizer, param.first, param.second)
    end
    return optimizer
end

coefficient_type(::Type{Bridges.Optimizer{T}}) where {T} = T

function coefficient_type(
    ::Type{
        <:Union{
            Bridges.Variable.SingleBridgeOptimizer{BT},
            Bridges.Constraint.SingleBridgeOptimizer{BT},
            Bridges.Objective.SingleBridgeOptimizer{BT},
        },
    },
) where {BT}
    return coefficient_type(BT)
end

# An explicit cache may also be placed at the top or below an untyped layer.
_explicit_cache_type(::Val{T}) where {T} = T

function _explicit_cache_type(layer)
    if applicable(coefficient_type, layer)
        return coefficient_type(layer)
    end
    return Float64
end

function _instantiate_and_check(factory::_OptimizerLayer, cache_for)
    if factory.layer === Utilities.CachingOptimizer
        inner = _instantiate_and_check(factory.inner, cache_for)
        cache = default_cache(inner, _explicit_cache_type(cache_for))
        return Utilities.CachingOptimizer(cache, inner)
    end
    return instantiate(factory.layer, factory.inner)
end

"""
    instantiate(
        optimizer_constructor;
        with_cache_type::Union{Nothing,Type} = nothing,
        with_bridge_type::Union{Nothing,Type} = nothing,
    )

Create an empty optimizer from a factory by

 * calling `optimizer_constructor.optimizer_constructor()` and setting the
   parameters in `optimizer_constructor.params` if `optimizer_constructor` is a
   [`OptimizerWithAttributes`](@ref)
 * constructing the stack described by [`layers`](@ref), or
 * calling `optimizer_constructor()` if `optimizer_constructor` is callable.

Layers select the type of their automatic caches with [`coefficient_type`](@ref).

## with_cache_type

If `with_cache_type` is not `nothing`, then the optimizer is wrapped in a
[`Utilities.CachingOptimizer`](@ref) to store a cache of the model. This is most
useful if the optimizer you are constructing does not support the incremental
interface (see [`supports_incremental_interface`](@ref)).

## with_bridge_type

If `with_bridge_type` is not `nothing`, the optimizer is wrapped in a
[`Bridges.full_bridge_optimizer`](@ref), enabling all the bridges defined in
the MOI.Bridges submodule with coefficient type `with_bridge_type`. In a
[`layers`](@ref) stack, this also enables [`inner_bridge_type`](@ref).

In addition, if the optimizer created by `optimizer_constructor` does not
support the incremental interface (see [`supports_incremental_interface`](@ref)),
then, irrespective of `with_cache_type`, the optimizer is wrapped in a
[`Utilities.CachingOptimizer`](@ref) to store a cache of the bridged model.

If `with_cache_type` and `with_bridge_type` are both not `nothing`, then they
must be the same type.
"""
function instantiate(
    (@nospecialize optimizer_constructor);
    with_bridge_type::Union{Nothing,Type} = nothing,
    with_cache_type::Union{Nothing,Type} = nothing,
)
    if with_cache_type !== nothing
        if with_bridge_type !== nothing && with_bridge_type != with_cache_type
            error(
                "If both provided, `with_bridge_type` and `with_cache_type` " *
                "must be the same type. Got " *
                "`with_bridge_type = $with_bridge_type` and " *
                "`with_cache_type = $with_cache_type`",
            )
        end
        optimizer_constructor =
            layers(Utilities.CachingOptimizer, optimizer_constructor)
    end
    if with_bridge_type !== nothing
        optimizer_constructor =
            layers(Bridges.Optimizer{with_bridge_type}, optimizer_constructor)
    end
    return _instantiate_and_check(
        optimizer_constructor,
        Val(something(with_cache_type, Float64)),
    )
end

"""
    instantiate(layer, inner_factory)

Construct one layer of a [`layers`](@ref) stack. Instantiate `inner_factory`,
apply the cache selected by [`default_cache`](@ref), and call `layer(inner)`
with the resulting model.

Layers that need the factory itself, for example to create independent
subproblems, can specialize this method on their constructor. Each call must
return a fresh, empty [`ModelLike`](@ref).
"""
function instantiate(layer, (@nospecialize inner_factory))
    if layer isa Type{<:Bridges.Optimizer}
        inner_factory =
            _with_inner_bridges(inner_factory, coefficient_type(layer))
    end
    inner = _instantiate_and_check(inner_factory, layer)
    cache = default_cache(layer, inner)
    if cache !== nothing
        inner = Utilities.CachingOptimizer(cache, inner)
    end
    if !applicable(layer, inner)
        error(
            "The layer constructor `$layer` must accept an inner model " *
            "of type `$(typeof(inner))`.",
        )
    end
    return _check_optimizer(layer(inner))
end

function instantiate(
    wrapper::_WithoutInnerBridge,
    (@nospecialize inner_factory),
)
    return instantiate(wrapper.layer, inner_factory)
end

function instantiate(
    ::Type{Utilities.CachingOptimizer},
    (@nospecialize inner_factory),
)
    return instantiate(inner_factory; with_cache_type = Float64)
end

"""
    default_cache(optimizer::ModelLike, ::Type{T}) where {T}
    default_cache(layer, optimizer::ModelLike)

Return a new instance of the default model type to be used as cache for
`optimizer` in a [`Utilities.CachingOptimizer`](@ref) for holding constraints
of coefficient type `T`. The default is
`Utilities.UniversalFallback(Utilities.Model{T}())`. Solvers that can copy
efficiently from a particular model type may return an instance of that type.

The layer method selects a cache for the boundary between `layer` and
`optimizer`. Return `nothing` when the layer can use `optimizer` directly.
If the layer needs an incremental interface and the optimizer lacks it, the
default implementation returns `default_cache(optimizer, coefficient_type(layer))`.
A layer that changes the sparsity pattern after solving can request a mutable
cache even above an incremental optimizer.
"""
function default_cache(::ModelLike, ::Type{T}) where {T}
    return Utilities.UniversalFallback(Utilities.Model{T}())
end

function default_cache(layer, optimizer::ModelLike)
    if requires_incremental_interface(layer) &&
       !supports_incremental_interface(optimizer)
        return default_cache(optimizer, coefficient_type(layer))
    end
    return nothing
end
