# Copyright (c) 2017: Miles Lubin and contributors
# Copyright (c) 2017: Google Inc.
#
# Use of this source code is governed by an MIT-style license that can be found
# in the LICENSE.md file or at https://opensource.org/licenses/MIT.

# Julia 1.6 removes Grisu from Base. Previously, we went
#   _print_shortest(io, x) = Base.Grisu.print_shortest(io, x)
# To avoid adding Grisu as a dependency, use the following printing heuristic.
# TODO(odow): consider printing 1.0 as 1.0 instead of 1, that is, without the
# rounding branch.
function _print_shortest(io::IO, x::AbstractFloat)
    if x == -Inf
        print(io, "-inf")
    elseif x == Inf
        print(io, "inf")
    elseif isinteger(x) && (typemin(Int) <= x <= typemax(Int))
        print(io, round(Int, x))
    else
        print(io, x)
    end
    return
end

_print_shortest(io::IO, x::Integer) = print(io, x)

const _START_REG = r"^([\.0-9eE])"
const _NAME_REG = r"([^a-zA-Z0-9\!\"\#\$\%\&\(\)\/\,\.\;\?\@\_\`\'\{\}\|\~])"

function _write_function(
    io::IO,
    ::Model,
    func::MOI.VariableIndex,
    variable_names::Dict{MOI.VariableIndex,String};
    kwargs...,
)
    print(io, variable_names[func])
    return
end

function _write_function(
    io::IO,
    ::Model,
    func::MOI.ScalarAffineFunction,
    variable_names::Dict{MOI.VariableIndex,String};
    print_one::Bool = true,
    slack::Union{Nothing,String} = nothing,
    kwargs...,
)
    is_first_item = true
    if slack !== nothing
        print(io, "-1 ", slack)
        is_first_item = false
    elseif !iszero(func.constant) || isempty(func.terms)
        _print_shortest(io, func.constant)
        is_first_item = false
    end
    for term in func.terms
        if !iszero(term.coefficient)
            if is_first_item
                if print_one || !isone(term.coefficient)
                    _print_shortest(io, term.coefficient)
                end
                is_first_item = false
            else
                print(io, term.coefficient < 0 ? " - " : " + ")
                _print_shortest(io, abs(term.coefficient))
            end
            print(io, " ", variable_names[term.variable])
        end
    end
    return
end

function _write_function(
    io::IO,
    ::Model,
    func::MOI.ScalarQuadraticFunction,
    variable_names::Dict{MOI.VariableIndex,String};
    print_half::Bool = true,
    slack::Union{Nothing,String} = nothing,
    kwargs...,
)
    is_first_item = true
    needs_constant = isempty(func.affine_terms) && isempty(func.quadratic_terms)
    if slack !== nothing
        print(io, "-1 ", slack)
        is_first_item = false
    elseif !iszero(func.constant) || needs_constant
        _print_shortest(io, func.constant)
        is_first_item = false
    end
    for term in func.affine_terms
        if !iszero(term.coefficient)
            if is_first_item
                _print_shortest(io, term.coefficient)
                is_first_item = false
            else
                print(io, term.coefficient < 0 ? " - " : " + ")
                _print_shortest(io, abs(term.coefficient))
            end
            print(io, " ", variable_names[term.variable])
        end
    end
    if length(func.quadratic_terms) > 0
        if is_first_item
            print(io, "[ ")
        else
            print(io, " + [ ")
        end
        is_first_item = true
        for term in func.quadratic_terms
            coefficient = term.coefficient
            if !print_half && term.variable_1 == term.variable_2
                coefficient /= 2
            end
            if print_half && term.variable_1 != term.variable_2
                coefficient *= 2
            end
            if is_first_item
                _print_shortest(io, coefficient)
                is_first_item = false
            else
                print(io, coefficient < 0 ? " - " : " + ")
                _print_shortest(io, abs(coefficient))
            end
            print(io, " ", variable_names[term.variable_1])
            if term.variable_1 == term.variable_2
                print(io, " ^ 2")
            else
                print(io, " * ", variable_names[term.variable_2])
            end
        end
        if print_half
            print(io, " ]/2")
        else
            print(io, " ]")
        end
    end
    return
end

function _write_constraint_suffix(io::IO, set::MOI.LessThan)
    print(io, " <= ")
    _print_shortest(io, set.upper)
    println(io)
    return
end

function _write_constraint_suffix(io::IO, set::MOI.GreaterThan)
    print(io, " >= ")
    _print_shortest(io, set.lower)
    println(io)
    return
end

function _write_constraint_suffix(io::IO, set::MOI.EqualTo)
    print(io, " = ")
    _print_shortest(io, set.value)
    println(io)
    return
end

function _write_row(io, model, func, set, variable_names)
    _write_function(io, model, func, variable_names; print_half = false)
    _write_constraint_suffix(io, set)
    return
end

function _write_constraint(
    io::IO,
    model::Model,
    index::MOI.ConstraintIndex,
    variable_names::Dict{MOI.VariableIndex,String},
)
    print(io, MOI.get(model, MOI.ConstraintName(), index), ": ")
    func = MOI.get(model, MOI.ConstraintFunction(), index)
    set = MOI.get(model, MOI.ConstraintSet(), index)
    _write_row(io, model, func, set, variable_names)
    return
end

function _slack_names(model, options)
    if options.generic_names
        n = MOI.get(model, MOI.NumberOfVariables())
        return ("C$i" for i in Iterators.countfrom(n + 1))
    end
    # Try s, s1, s2, ... . For short name limits, continue with another letter.
    suffixes = Iterators.takewhile(
        i -> iszero(i) || ndigits(i) < options.maximum_length,
        Iterators.countfrom(0),
    )
    # LP names cannot start with e or E.
    prefixes = "sabcdfghijklmnopqrtuvwxyzSABCDFGHIJKLMNOPQRTUVWXYZ_"
    return (
        iszero(i) ? string(c) : string(c, i) for c in prefixes for i in suffixes
    )
end

function _write_constraint(
    io::IO,
    model::Model{T},
    index::MOI.ConstraintIndex{F,MOI.Interval{T}},
    variable_names,
    slack_names,
    slacks,
) where {T,F}
    set = MOI.get(model, MOI.ConstraintSet(), index)
    format = get_options(model).interval_format
    if format != INTERVAL_FORMAT_CHAINED &&
       set.lower == -Inf &&
       set.upper == Inf
        return
    end
    print(io, MOI.get(model, MOI.ConstraintName(), index), ": ")
    f = MOI.get(model, MOI.ConstraintFunction(), index)
    if format == INTERVAL_FORMAT_CHAINED
        _print_shortest(io, set.lower)
        print(io, " <= ")
        _write_row(io, model, f, MOI.LessThan(set.upper), variable_names)
        return
    end
    # Taking a coefficient magnitude or moving a constant can overflow T.
    if T <: Integer
        f = convert(MOI.Utilities.similar_type(F, widen(signed(T))), f)
    end
    if format == INTERVAL_FORMAT_SLACK &&
       set.lower != set.upper &&
       set.lower != -Inf &&
       set.upper != Inf
        slack = popfirst!(slack_names)
        while MOI.get(model, MOI.VariableIndex, slack) !== nothing
            slack = popfirst!(slack_names)
        end
        push!(slacks, slack => set)
        _write_function(io, model, f, variable_names; print_half = false, slack)
        _write_constraint_suffix(io, MOI.EqualTo(-f.constant))
        return
    end
    # LP rows have a numeric right-hand side. Move any constant there before
    # writing the individual bounds.
    if !iszero(f.constant)
        f, set = MOI.Utilities.normalize_constant(f, set)
    end
    row_set = if set.lower == set.upper
        MOI.EqualTo(set.lower)
    elseif set.lower == -Inf
        MOI.LessThan(set.upper)
    elseif set.upper == Inf
        MOI.GreaterThan(set.lower)
    else
        _write_row(io, model, f, MOI.GreaterThan(set.lower), variable_names)
        MOI.LessThan(set.upper)
    end
    _write_row(io, model, f, row_set, variable_names)
    return
end

function _write_sense(io::IO, model::Model)
    if MOI.get(model, MOI.ObjectiveSense()) == MOI.MAX_SENSE
        println(io, "maximize")
    else
        println(io, "minimize")
    end
    return
end

function _write_objective(
    io::IO,
    model::Model,
    variable_names::Dict{MOI.VariableIndex,String},
)
    print(io, "obj: ")
    F = MOI.get(model, MOI.ObjectiveFunctionType())
    f = MOI.get(model, MOI.ObjectiveFunction{F}())
    _write_function(io, model, f, variable_names)
    println(io)
    return
end

function _get_names!(names, model::Model, ::Type{S}, variable_names) where {S}
    for ci in MOI.get(model, MOI.ListOfConstraintIndices{MOI.VariableIndex,S}())
        f = MOI.get(model, MOI.ConstraintFunction(), ci)
        push!(names, variable_names[f])
    end
    return
end

function _write_general(io::IO, model::Model{T}, variable_names) where {T}
    names = String[]
    _get_names!(names, model, MOI.Integer, variable_names)
    _get_names!(names, model, MOI.Semiinteger{T}, variable_names)
    if !isempty(names)
        println(io, "General")
        for name in names
            println(io, name)
        end
    end
    return
end

function _write_binary(io::IO, model::Model, variable_names)
    names = String[]
    _get_names!(names, model, MOI.ZeroOne, variable_names)
    if !isempty(names)
        println(io, "Binary")
        for name in names
            println(io, name)
        end
    end
    return
end

function _write_semi(io::IO, model::Model{T}, variable_names) where {T}
    names = String[]
    _get_names!(names, model, MOI.Semicontinuous{T}, variable_names)
    _get_names!(names, model, MOI.Semiinteger{T}, variable_names)
    if !isempty(names)
        println(io, "Semicontinuous")
        for name in names
            println(io, name)
        end
    end
    return
end

function _write_constraints(
    io,
    model::Model{T},
    S,
    variable_names,
    args...,
) where {T}
    for F in (MOI.ScalarAffineFunction{T}, MOI.ScalarQuadraticFunction{T})
        for index in MOI.get(model, MOI.ListOfConstraintIndices{F,S}())
            _write_constraint(io, model, index, variable_names, args...)
        end
    end
    return
end

function _write_sos_constraints(io, model::Model{T}, variable_names) where {T}
    F = MOI.VectorOfVariables
    sos1_indices = MOI.get(model, MOI.ListOfConstraintIndices{F,MOI.SOS1{T}}())
    sos2_indices = MOI.get(model, MOI.ListOfConstraintIndices{F,MOI.SOS2{T}}())
    if length(sos1_indices) + length(sos2_indices) == 0
        return
    end
    println(io, "SOS")
    for index in sos1_indices
        _write_constraint(io, model, index, variable_names)
    end
    for index in sos2_indices
        _write_constraint(io, model, index, variable_names)
    end
    return
end

_to_string(::Type{<:MOI.SOS1}) = "S1::"
_to_string(::Type{<:MOI.SOS2}) = "S2::"

function _write_constraint(
    io::IO,
    model::Model,
    index::MOI.ConstraintIndex{MOI.VectorOfVariables,S},
    variable_names::Dict{MOI.VariableIndex,String},
) where {S<:Union{MOI.SOS1,MOI.SOS2}}
    f = MOI.get(model, MOI.ConstraintFunction(), index)
    s = MOI.get(model, MOI.ConstraintSet(), index)
    name = MOI.get(model, MOI.ConstraintName(), index)
    if name !== nothing && !isempty(name)
        print(io, name, ": ")
    end
    print(io, _to_string(S))
    for (w, x) in zip(s.weights, f.variables)
        print(io, " ", variable_names[x], ":", w)
    end
    println(io)
    return
end

function _write_indicator_constraints(
    io,
    model::Model{T},
    ::Type{S},
    variable_names,
) where {T,S}
    F = MOI.VectorAffineFunction{T}
    for A in (MOI.ACTIVATE_ON_ONE, MOI.ACTIVATE_ON_ZERO)
        Set = MOI.Indicator{A,S}
        for index in MOI.get(model, MOI.ListOfConstraintIndices{F,Set}())
            _write_constraint(
                io,
                model,
                index,
                variable_names;
                write_name = true,
            )
        end
    end
    F = MOI.VectorOfVariables
    for A in (MOI.ACTIVATE_ON_ONE, MOI.ACTIVATE_ON_ZERO)
        Set = MOI.Indicator{A,S}
        for index in MOI.get(model, MOI.ListOfConstraintIndices{F,Set}())
            _write_constraint(
                io,
                model,
                index,
                variable_names;
                write_name = true,
            )
        end
    end
    return
end

function _write_constraint(
    io::IO,
    model::Model{T},
    index::MOI.ConstraintIndex{F,MOI.Indicator{A,S}},
    variable_names::Dict{MOI.VariableIndex,String};
    write_name::Bool = true,
) where {T,F<:Union{MOI.VectorOfVariables,MOI.VectorAffineFunction{T}},A,S}
    func = MOI.get(model, MOI.ConstraintFunction(), index)
    set = MOI.get(model, MOI.ConstraintSet(), index)
    if write_name
        print(io, MOI.get(model, MOI.ConstraintName(), index), ": ")
    end
    z, f = MOI.Utilities.scalarize(func)
    flag = A == MOI.ACTIVATE_ON_ONE ? 1 : 0
    _write_function(io, model, z, variable_names; print_one = false)
    print(io, " = ", flag, " -> ")
    _write_function(io, model, f, variable_names)
    _write_constraint_suffix(io, set.set)
    return
end

"""
    Base.write(io::IO, model::FileFormats.LP.Model)

Write `model` to `io` in the LP file format.

The `interval_format` option of [`FileFormats.LP.Model`](@ref) determines how
affine and quadratic interval constraints are written.
"""
function Base.write(io::IO, model::Model{T}) where {T}
    options = get_options(model)
    if options.generic_names
        FileFormats.create_generic_names(model)
    else
        FileFormats.create_unique_names(
            model,
            warn = options.warn,
            replacements = [
                s -> match(_START_REG, s) !== nothing ? "_" * s : s,
                s -> replace(s, _NAME_REG => "_"),
                s -> s[1:min(length(s), options.maximum_length)],
            ],
        )
    end
    variable_names = Dict{MOI.VariableIndex,String}(
        index => MOI.get(model, MOI.VariableName(), index) for
        index in MOI.get(model, MOI.ListOfVariableIndices())
    )
    _write_sense(io, model)
    _write_objective(io, model, variable_names)
    println(io, "subject to")
    _write_constraints(io, model, MOI.LessThan{T}, variable_names)
    _write_indicator_constraints(io, model, MOI.LessThan{T}, variable_names)
    _write_constraints(io, model, MOI.GreaterThan{T}, variable_names)
    _write_indicator_constraints(io, model, MOI.GreaterThan{T}, variable_names)
    _write_constraints(io, model, MOI.EqualTo{T}, variable_names)
    _write_indicator_constraints(io, model, MOI.EqualTo{T}, variable_names)
    slack_names = Iterators.Stateful(_slack_names(model, options))
    slacks = Pair{String,MOI.Interval{T}}[]
    _write_constraints(
        io,
        model,
        MOI.Interval{T},
        variable_names,
        slack_names,
        slacks,
    )
    println(io, "Bounds")
    CI = MOI.ConstraintIndex{MOI.VariableIndex,MOI.ZeroOne}
    for x in MOI.get(model, MOI.ListOfVariableIndices())
        lb, ub = _get_bounds(model, T, x)
        if lb == typemin(T) && ub == typemax(T)
            if MOI.is_valid(model, CI(x.value))
                # If a variable is binary, it should not be listed as `free` in
                # the bounds section.
                continue
            end
            print(io, variable_names[x], " free")
        elseif lb == ub
            print(io, variable_names[x], " = ")
            _print_shortest(io, lb)
        elseif lb == typemin(T)
            print(io, "-infinity <= ", variable_names[x], " <= ")
            _print_shortest(io, ub)
        elseif ub == typemax(T)
            print(io, variable_names[x], " >= ")
            _print_shortest(io, lb)
        else
            _print_shortest(io, lb)
            print(io, " <= ", variable_names[x], " <= ")
            _print_shortest(io, ub)
        end
        println(io)
    end
    for (name, set) in slacks
        _print_shortest(io, set.lower)
        print(io, " <= ", name)
        _write_constraint_suffix(io, MOI.LessThan(set.upper))
    end
    _write_general(io, model, variable_names)
    _write_binary(io, model, variable_names)
    _write_semi(io, model, variable_names)
    _write_sos_constraints(io, model, variable_names)
    println(io, "End")
    return
end

function _get_bounds(model, ::Type{T}, x::MOI.VariableIndex) where {T}
    F, SC, SI = MOI.VariableIndex, MOI.Semicontinuous{T}, MOI.Semiinteger{T}
    ci_sc = MOI.ConstraintIndex{F,SC}(x.value)
    if MOI.is_valid(model, ci_sc)
        set = MOI.get(model, MOI.ConstraintSet(), ci_sc)
        return set.lower, set.upper
    end
    ci_si = MOI.ConstraintIndex{F,SI}(x.value)
    if MOI.is_valid(model, ci_si)
        set = MOI.get(model, MOI.ConstraintSet(), ci_si)
        return set.lower, set.upper
    end
    return MOI.Utilities.get_bounds(model, T, x)
end
