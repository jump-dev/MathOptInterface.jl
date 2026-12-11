# Copyright (c) 2017: Miles Lubin and contributors
# Copyright (c) 2017: Google Inc.
#
# Use of this source code is governed by an MIT-style license that can be found
# in the LICENSE.md file or at https://opensource.org/licenses/MIT.

# IndexMap is defined here because there is a boostrapping problem.
#  * IndexMap requires `Utilities.CleverDicts` and `Utilities.DoubleDicts`, so
#    if it were to be defined in MOI proper, it must be included after
#    Utilities.
#  * However, Utilities requires IndexMap, so it must be defined before
#    Utilities.jl is included.
# To work around this issue, we define `IndexMap` here.

struct IndexMap <: AbstractDict{MOI.Index,MOI.Index}
    var_map::CleverDicts.CleverDict{
        MOI.VariableIndex,
        MOI.VariableIndex,
        typeof(CleverDicts.key_to_index),
        typeof(CleverDicts.index_to_key),
    }
    con_map::DoubleDicts.IndexDoubleDict
    # This field is experimental and may be removed in a future release. Do not
    # access it directly; use `map_indices` instead.
    nl_cache::IdDict{MOI.ScalarNonlinearFunction,MOI.ScalarNonlinearFunction}
end

"""
    IndexMap()

The dictionary-like object returned by [`MOI.copy_to`](@ref).
"""
function IndexMap()
    var_map = CleverDicts.CleverDict{MOI.VariableIndex,MOI.VariableIndex}()
    con_map = DoubleDicts.IndexDoubleDict()
    return IndexMap(var_map, con_map)
end

function IndexMap(var_map, con_map)
    nl_cache = IdDict{MOI.ScalarNonlinearFunction,MOI.ScalarNonlinearFunction}()
    return IndexMap(var_map, con_map, nl_cache)
end

function _identity_constraints_map(
    model,
    map::DoubleDicts.IndexDoubleDictInner{F,S},
) where {F,S}
    for c in MOI.get(model, MOI.ListOfConstraintIndices{F,S}())
        map[c] = c
    end
    return
end

"""
    identity_index_map(model::MOI.ModelLike)

Return an [`IndexMap`](@ref) that maps all variable and constraint indices of
`model` to themselves.
"""
function identity_index_map(model::MOI.ModelLike)
    variables = MOI.get(model, MOI.ListOfVariableIndices())
    map = IndexMap()
    for x in variables
        map[x] = x
    end
    for (F, S) in MOI.get(model, MOI.ListOfConstraintTypesPresent())
        _identity_constraints_map(model, map.con_map[F, S])
    end
    return map
end

Base.getindex(map::IndexMap, key::MOI.VariableIndex) = map.var_map[key]

function Base.getindex(map::IndexMap, key::MOI.ConstraintIndex{F,S}) where {F,S}
    return map.con_map[key]::MOI.ConstraintIndex{F,S}
end

function Base.getindex(map::IndexMap, ::Type{F}, ::Type{S}) where {F,S}
    return map.con_map[F, S]
end

function Base.setindex!(
    map::IndexMap,
    value::MOI.VariableIndex,
    key::MOI.VariableIndex,
)
    return map.var_map[key] = value
end

function Base.setindex!(
    map::IndexMap,
    value::MOI.ConstraintIndex{F,S},
    key::MOI.ConstraintIndex{F,S},
) where {F,S}
    return map.con_map[key] = value
end

Base.delete!(map::IndexMap, x::MOI.VariableIndex) = delete!(map.var_map, x)

Base.delete!(map::IndexMap, c::MOI.ConstraintIndex) = delete!(map.con_map, c)

Base.haskey(map::IndexMap, c::MOI.ConstraintIndex) = haskey(map.con_map, c)

Base.haskey(map::IndexMap, x::MOI.VariableIndex) = haskey(map.var_map, x)

function Base.keys(map::IndexMap)
    return Iterators.flatten((keys(map.var_map), keys(map.con_map)))
end

Base.length(map::IndexMap) = length(map.var_map) + length(map.con_map)

Base.isempty(map::IndexMap) = isempty(map.var_map) && isempty(map.con_map)

function Base.iterate(map::IndexMap, args...)
    return iterate(Base.Iterators.flatten((map.var_map, map.con_map)), args...)
end

# Objects that may contain `MOI.VariableIndex` but no `MOI.ConstraintIndex`.
const _OnlyVariableIndices = Union{
    MOI.VariableIndex,
    MOI.AbstractFunction,
    MOI.AbstractFunctionModification,
}

# The variable map is often the identity, for example, when the destination
# model of `copy_to` creates its variables in the same order as the source
# model. In that case, there is no need to map the variables of `x`.
function map_indices(map::IndexMap, x::X)::X where {X<:_OnlyVariableIndices}
    if CleverDicts.is_identity(map.var_map)
        return x
    end
    return map_indices(Base.Fix1(getindex, map), x)
end

# Common subexpressions, that is, `MOI.ScalarNonlinearFunction` objects that are
# shared between functions, are mapped only once, and the mapped functions
# share the corresponding mapped subexpressions.
function map_indices(map::IndexMap, f::MOI.ScalarNonlinearFunction)
    if CleverDicts.is_identity(map.var_map)
        return f
    end
    return map_indices(Base.Fix1(getindex, map), f, map.nl_cache)
end

function map_indices(map::IndexMap, f::MOI.VectorNonlinearFunction)
    if CleverDicts.is_identity(map.var_map)
        return f
    end
    rows = MOI.ScalarNonlinearFunction[map_indices(map, row) for row in f.rows]
    return MOI.VectorNonlinearFunction(rows)
end
