# Copyright (c) 2017: Miles Lubin and contributors
# Copyright (c) 2017: Google Inc.
#
# Use of this source code is governed by an MIT-style license that can be found
# in the LICENSE.md file or at https://opensource.org/licenses/MIT.

const TAG = :ReverseAD

"""
    const CHUNK_SIZES::NTuple{6,Int} = (1, 2, 4, 8, 12, 16)

The chunk sizes for which the forward-over-reverse Hessian code is compiled. A
chunk size is the `N` of `ForwardDiff.Partials{N,Float64}`.

Each pass over the expression tree computes up to `MAX_CHUNK` Hessian-vector
products at once. When a pass has fewer products, it is padded with zero seeds
up to the next size in `CHUNK_SIZES`.

The operations on `ForwardDiff.Partials` are elementwise, so LLVM vectorizes
them with SIMD registers. An instruction on a partially used register costs as
much as an instruction on a full one, so the sizes are chosen to fill whole
registers.

The sizes are tuned for AVX2, which almost every x86-64 CPU since 2013
supports. An AVX2 `ymm` register holds 4 `Float64` (256 bits), so the sizes
from 4 upwards are multiples of 4 rather than powers of 2. For example, `N = 10`
needs 2 `ymm` and 1 `xmm`, which is as many instructions as `N = 12`.

Multiples of 4 also fill whole registers on other CPUs. An `xmm` register holds
2 `Float64` (128 bits) and an AVX-512 `zmm` register holds 8 (512 bits). On
64-bit ARM CPUs, such as the Apple M series, the NEON (Advanced SIMD) registers
hold 2 `Float64` (128 bits), like `xmm`. Note that LLVM may prefer 256-bit
vectors even on CPUs with AVX-512.

| `N` | AVX2    | AVX-512           | ARM (NEON)  |
|:----|:--------|:------------------|:------------|
| 1   | scalar  | scalar            | scalar      |
| 2   | 1 `xmm` | 1 `xmm`           | 1 register  |
| 4   | 1 `ymm` | 1 `ymm`           | 2 registers |
| 8   | 2 `ymm` | 1 `zmm`           | 4 registers |
| 12  | 3 `ymm` | 1 `zmm` + 1 `ymm` | 6 registers |
| 16  | 4 `ymm` | 2 `zmm`           | 8 registers |

The size 1 avoids padding for functions with a single color, such as separable
functions whose Hessian is diagonal. The size 2 is kept for CPUs with 128-bit
registers, such as ARM CPUs, where it fills exactly one register.

The list is kept short because the first Hessian evaluation compiles the code
for every size in it. Each extra size adds compilation latency.
"""
const CHUNK_SIZES = (1, 2, 4, 8, 12, 16)

"""
    const MAX_CHUNK::Int = last(CHUNK_SIZES)

The largest chunk size. A function with more colors than `MAX_CHUNK` needs
several passes over its expression tree.

Each pass reads the whole expression tree, whatever the chunk size, so fewer,
wider passes are faster. But the storage per node grows with the chunk size, so
beyond 16 the extra memory traffic cancels out the passes that are saved. A
larger `MAX_CHUNK` would also increase the memory allocated by the evaluator and
the compilation latency.
"""
const MAX_CHUNK = last(CHUNK_SIZES)

"""
    _chunk_size(n::Int)::Int

Return the smallest size in `CHUNK_SIZES` that is at least `n`, or
`MAX_CHUNK` if `n > MAX_CHUNK`.
"""
function _chunk_size(n::Int)
    for c in CHUNK_SIZES
        if n <= c
            return c
        end
    end
    return MAX_CHUNK
end

"""
    _eval_hessian(
        d::NLPEvaluator,
        f::_FunctionStorage,
        H::AbstractVector{Float64},
        λ::Float64,
        offset::Int,
    )::Int

Evaluate the hessian matrix of the function `f` and store the result, scaled by
`λ`, in `H`, beginning at element `offset+1`. This function assumes that
`_reverse_mode(d, x)` has already been called.

Returns the number of non-zeros in the computed Hessian, which will be used to
update the offset for the next call.
"""
function _eval_hessian(
    d::NLPEvaluator,
    ex::_FunctionStorage,
    H::AbstractVector{Float64},
    scale::Float64,
    nzcount::Int,
)::Int
    if ex.linearity == LINEAR
        @assert length(ex.hess_I) == 0
        return 0
    end
    Coloring.prepare_seed_matrix!(ex.seed_matrix, ex.rinfo)
    # Compute hessian-vector products
    num_products = size(ex.seed_matrix, 2) # number of hessian-vector products
    @assert size(ex.seed_matrix, 1) == length(ex.rinfo.local_indices)
    offset = 1
    while offset <= num_products
        # `d.max_chunk` is in `CHUNK_SIZES`, so `_chunk_size(chunk)` is at most
        # `d.max_chunk` and fits in the storage. The last pass is padded only up
        # to the next size in `CHUNK_SIZES`, not up to `d.max_chunk`.
        chunk = min(num_products - offset + 1, d.max_chunk)
        _eval_hessian_chunk(d, ex, offset, chunk, _chunk_size(chunk))
        offset += chunk
    end
    want, got = nzcount + length(ex.hess_I), length(H)
    if want > got
        error(
            "Vector provided for Hessian storage has too few elements. Got " *
            "$got, want $want.",
        )
    end
    # TODO(odow): consider reverting to a view.
    output_slice = _UnsafeVectorView(nzcount, length(ex.hess_I), pointer(H))
    Coloring.recover_from_matmat!(
        output_slice,
        ex.seed_matrix,
        ex.rinfo,
        d.output_ϵ,
    )
    for i in 1:length(output_slice)
        output_slice[i] *= scale
    end
    return length(ex.hess_I)
end

function _eval_hessian_chunk(
    d::NLPEvaluator,
    ex::_FunctionStorage,
    offset::Int,
    chunk::Int,
    chunk_size::Int,
)
    for r in eachindex(ex.rinfo.local_indices)
        # set up directional derivatives
        @inbounds idx = ex.rinfo.local_indices[r]
        # load up ex.seed_matrix[r,k,k+1,...,k+remaining-1] into input_ϵ
        for s in 1:chunk
            # If `chunk < chunk_size`, the unused (padding) components keep
            # their zero seed. Their results are never read.
            d.input_ϵ[(idx-1)*chunk_size+s] = ex.seed_matrix[r, offset+s-1]
            # Ensure the output is clear in preparation for the chunk
            d.output_ϵ[(idx-1)*chunk_size+s] = 0.0
        end
    end
    _hessian_slice_inner(d, ex, chunk_size)
    # collect directional derivatives
    for r in eachindex(ex.rinfo.local_indices)
        @inbounds idx = ex.rinfo.local_indices[r]
        # load output_ϵ into ex.seed_matrix[r,k,k+1,...,k+remaining-1]
        for s in 1:chunk
            ex.seed_matrix[r, offset+s-1] = d.output_ϵ[(idx-1)*chunk_size+s]
            # Reset the input in preparation for the next chunk
            d.input_ϵ[(idx-1)*chunk_size+s] = 0.0
        end
    end
    return
end

# A wrapper function to avoid dynamic dispatch.
function _generate_hessian_slice_inner()
    ids = collect(CHUNK_SIZES)
    exprs = map(ids) do id
        T = ForwardDiff.Partials{id,Float64}
        return :(return _hessian_slice_inner(d, ex, $T))
    end
    return MOI.Nonlinear._create_binary_switch(ids, exprs)
end

@eval function _hessian_slice_inner(d, ex, id::Int)
    $(_generate_hessian_slice_inner())
    return error("Invalid chunk size: $id")
end

function _hessian_slice_inner(d, ex, ::Type{T}) where {T}
    output_ϵ = _reinterpret_unsafe(T, d.output_ϵ)
    subexpr_forward_values_ϵ =
        _reinterpret_unsafe(T, d.subexpression_forward_values_ϵ)
    for i in ex.dependent_subexpressions
        subexpr = d.subexpressions[i]
        subexpr_forward_values_ϵ[i] = _forward_eval_ϵ(
            d,
            subexpr,
            _reinterpret_unsafe(T, subexpr.partials_storage_ϵ),
        )
    end
    _forward_eval_ϵ(d, ex, _reinterpret_unsafe(T, d.partials_storage_ϵ))
    # do a reverse pass
    subexpr_reverse_values_ϵ =
        _reinterpret_unsafe(T, d.subexpression_reverse_values_ϵ)
    for i in ex.dependent_subexpressions
        subexpr_reverse_values_ϵ[i] = zero(T)
        d.subexpression_reverse_values[i] = 0.0
    end
    _reverse_eval_ϵ(
        output_ϵ,
        ex,
        _reinterpret_unsafe(T, d.storage_ϵ),
        _reinterpret_unsafe(T, d.partials_storage_ϵ),
        d.subexpression_reverse_values,
        subexpr_reverse_values_ϵ,
        1.0,
        zero(T),
    )
    for i in length(ex.dependent_subexpressions):-1:1
        j = ex.dependent_subexpressions[i]
        subexpr = d.subexpressions[j]
        _reverse_eval_ϵ(
            output_ϵ,
            subexpr,
            _reinterpret_unsafe(T, d.storage_ϵ),
            _reinterpret_unsafe(T, subexpr.partials_storage_ϵ),
            d.subexpression_reverse_values,
            subexpr_reverse_values_ϵ,
            d.subexpression_reverse_values[j],
            subexpr_reverse_values_ϵ[j],
        )
    end
    return
end

"""
    _forward_eval_ϵ(
        d::NLPEvaluator,
        ex::Union{_FunctionStorage,_SubexpressionStorage},
        partials_storage_ϵ::AbstractVector{ForwardDiff.Partials{N,T}},
    ) where {N,T}

Evaluate the directional derivatives of the expression tree in `ex`.

This is equivalent to evaluating the expression tree using DualNumbers or
ForwardDiff, but instead we keep the `ex.forward_storage` for the epsilon
components separate so that we don't need to recompute the real components.

This assumes that `_reverse_model(d, x)` has already been called.
"""
function _forward_eval_ϵ(
    d::NLPEvaluator,
    ex::Union{_FunctionStorage,_SubexpressionStorage},
    partials_storage_ϵ::AbstractVector{P},
) where {N,T,P<:ForwardDiff.Partials{N,T}}
    storage_ϵ = _reinterpret_unsafe(P, d.storage_ϵ)
    x_values_ϵ = _reinterpret_unsafe(P, d.input_ϵ)
    subexpression_values_ϵ =
        _reinterpret_unsafe(P, d.subexpression_forward_values_ϵ)
    @assert length(storage_ϵ) >= length(ex.nodes)
    @assert length(partials_storage_ϵ) >= length(ex.nodes)
    zero_ϵ = zero(P)
    # ex.nodes is already in order such that parents always appear before children
    # so a backwards pass through ex.nodes is a forward pass through the tree
    children_arr = SparseArrays.rowvals(ex.adj)
    for k in length(ex.nodes):-1:1
        node = ex.nodes[k]
        partials_storage_ϵ[k] = zero_ϵ
        if node.type == Nonlinear.NODE_VARIABLE
            storage_ϵ[k] = x_values_ϵ[node.index]
        elseif node.type == Nonlinear.NODE_VALUE
            storage_ϵ[k] = zero_ϵ
        elseif node.type == Nonlinear.NODE_SUBEXPRESSION
            storage_ϵ[k] = subexpression_values_ϵ[node.index]
        elseif node.type == Nonlinear.NODE_PARAMETER
            storage_ϵ[k] = zero_ϵ
        else
            @assert node.type != Nonlinear.NODE_MOI_VARIABLE
            ϵtmp = zero_ϵ
            @inbounds children_idx = SparseArrays.nzrange(ex.adj, k)
            for c_idx in children_idx
                @inbounds ix = children_arr[c_idx]
                @inbounds partial = ex.partials_storage[ix]
                @inbounds storage_val = storage_ϵ[ix]
                # Skip a child whose partial is not finite but whose ϵ is
                # zero, because `0 * Inf` would give `NaN` (for example, the
                # derivative of `x^p` at `x = 0`). This check is needed,
                # because without it some models get `NaN` or wrong Hessians.
                # Its cost is not measurable, because `isfinite(partial)` is
                # almost always true, so the comparison of `storage_val`
                # rarely runs. `_reverse_eval_ϵ` has the same check for the
                # reverse pass, so keep the two in sync.
                if !isfinite(partial) && storage_val == zero_ϵ
                    continue
                end
                ϵtmp += storage_val * ex.partials_storage[ix]
            end
            storage_ϵ[k] = ϵtmp
            if node.type == Nonlinear.NODE_CALL_MULTIVARIATE
                # TODO(odow): consider how to refactor this into Nonlinear.
                op = node.index
                n_children = length(children_idx)
                if op == 3 # :*
                    # Lazy approach for now.
                    anyzero = false
                    tmp_prod = one(ForwardDiff.Dual{TAG,T,N})
                    for c_idx in children_idx
                        ix = children_arr[c_idx]
                        sval = ex.forward_storage[ix]
                        gnum = ForwardDiff.Dual{TAG}(sval, storage_ϵ[ix])
                        tmp_prod *= gnum
                        anyzero = ifelse(sval * sval == zero(T), true, anyzero)
                    end
                    # By a quirk of floating-point numbers, we can have
                    # anyzero == true && ForwardDiff.value(tmp_prod) != zero(T)
                    if anyzero || n_children <= 2
                        for c_idx in children_idx
                            prod_others = one(ForwardDiff.Dual{TAG,T,N})
                            for c_idx2 in children_idx
                                (c_idx == c_idx2) && continue
                                ix = children_arr[c_idx2]
                                gnum = ForwardDiff.Dual{TAG}(
                                    ex.forward_storage[ix],
                                    storage_ϵ[ix],
                                )
                                prod_others *= gnum
                            end
                            partials_storage_ϵ[children_arr[c_idx]] =
                                ForwardDiff.partials(prod_others)
                        end
                    else
                        for c_idx in children_idx
                            ix = children_arr[c_idx]
                            prod_others =
                                tmp_prod / ForwardDiff.Dual{TAG}(
                                    ex.forward_storage[ix],
                                    storage_ϵ[ix],
                                )
                            partials_storage_ϵ[ix] =
                                ForwardDiff.partials(prod_others)
                        end
                    end
                elseif op == 4 # :^
                    @assert n_children == 2
                    idx1 = first(children_idx)
                    idx2 = last(children_idx)
                    @inbounds ix1 = children_arr[idx1]
                    @inbounds ix2 = children_arr[idx2]
                    @inbounds base = ex.forward_storage[ix1]
                    @inbounds base_ϵ = storage_ϵ[ix1]
                    @inbounds exponent = ex.forward_storage[ix2]
                    @inbounds exponent_ϵ = storage_ϵ[ix2]
                    base_gnum = ForwardDiff.Dual{TAG}(base, base_ϵ)
                    exponent_gnum = ForwardDiff.Dual{TAG}(exponent, exponent_ϵ)
                    if exponent == 2 && exponent_ϵ == zero_ϵ    # issue #3101
                        partials_storage_ϵ[ix1] = 2 * base_ϵ
                    elseif exponent == 1 && exponent_ϵ == zero_ϵ
                        partials_storage_ϵ[ix1] = zero_ϵ
                    else
                        partials_storage_ϵ[ix1] = ForwardDiff.partials(
                            exponent_gnum * pow(base_gnum, exponent_gnum - 1),
                        )
                    end
                    result_gnum = ForwardDiff.Dual{TAG}(
                        ex.forward_storage[k],
                        storage_ϵ[k],
                    )
                    # TODO(odow): fix me to use NaNMath.jl instead
                    log_base_gnum = base_gnum < 0 ? NaN : log(base_gnum)
                    partials_storage_ϵ[ix2] =
                        ForwardDiff.partials(result_gnum * log_base_gnum)
                elseif op == 5 # :/
                    @assert n_children == 2
                    idx1 = first(children_idx)
                    idx2 = last(children_idx)
                    @inbounds ix1 = children_arr[idx1]
                    @inbounds ix2 = children_arr[idx2]
                    @inbounds numerator = ex.forward_storage[ix1]
                    @inbounds numerator_ϵ = storage_ϵ[ix1]
                    @inbounds denominator = ex.forward_storage[ix2]
                    @inbounds denominator_ϵ = storage_ϵ[ix2]
                    recip_denominator =
                        1 / ForwardDiff.Dual{TAG}(denominator, denominator_ϵ)
                    partials_storage_ϵ[ix1] =
                        ForwardDiff.partials(recip_denominator)
                    partials_storage_ϵ[ix2] = ForwardDiff.partials(
                        -ForwardDiff.Dual{TAG}(numerator, numerator_ϵ) *
                        recip_denominator *
                        recip_denominator,
                    )
                elseif op > 6
                    f_input = _UnsafeVectorView(d.jac_storage, n_children)
                    for (i, c) in enumerate(children_idx)
                        f_input[i] = ex.forward_storage[children_arr[c]]
                    end
                    H = _UnsafeLowerTriangularMatrixView(
                        d.user_output_buffer,
                        n_children,
                    )
                    Nonlinear.eval_multivariate_hessian(
                        d.data.operators,
                        d.data.operators.multivariate_operators[node.index],
                        H,
                        f_input,
                    )
                    for col in 1:n_children
                        dual = zero(P)
                        for row in 1:n_children
                            # Make sure we get the lower-triangular component.
                            h = row >= col ? H[row, col] : H[col, row]
                            # Performance optimization: hessians can be quite
                            # sparse
                            if !iszero(h)
                                i = children_arr[children_idx[row]]
                                dual += h * storage_ϵ[i]
                            end
                        end
                        i = children_arr[children_idx[col]]
                        partials_storage_ϵ[i] = dual
                    end
                end
            elseif node.type == Nonlinear.NODE_CALL_UNIVARIATE
                @inbounds child_idx = children_arr[ex.adj.colptr[k]]
                f′′ = Nonlinear.eval_univariate_hessian(
                    d.data.operators,
                    node.index,
                    ex.forward_storage[child_idx],
                )
                partials_storage_ϵ[child_idx] = f′′ * storage_ϵ[child_idx]
            end
        end
    end
    return storage_ϵ[1]
end

# Compute directional derivatives of the reverse pass, goes with _forward_eval_ϵ
# to compute hessian-vector products.
function _reverse_eval_ϵ(
    output_ϵ::AbstractVector{ForwardDiff.Partials{N,T}},
    ex::Union{_FunctionStorage,_SubexpressionStorage},
    reverse_storage_ϵ,
    partials_storage_ϵ,
    subexpression_output,
    subexpression_output_ϵ,
    scale::T,
    scale_ϵ::ForwardDiff.Partials{N,T},
) where {N,T}
    @assert length(reverse_storage_ϵ) >= length(ex.nodes)
    @assert length(partials_storage_ϵ) >= length(ex.nodes)
    if ex.nodes[1].type == Nonlinear.NODE_VARIABLE
        @inbounds output_ϵ[ex.nodes[1].index] += scale_ϵ
        return
    elseif ex.nodes[1].type == Nonlinear.NODE_SUBEXPRESSION
        @inbounds subexpression_output[ex.nodes[1].index] +=
            scale * ex.reverse_storage[1]
        @inbounds subexpression_output_ϵ[ex.nodes[1].index] += scale_ϵ
        return
    end
    reverse_storage_ϵ[1] = scale_ϵ
    for k in 2:length(ex.nodes)
        @inbounds node = ex.nodes[k]
        if node.type == Nonlinear.NODE_VALUE ||
           node.type == Nonlinear.NODE_LOGIC ||
           node.type == Nonlinear.NODE_COMPARISON ||
           node.type == Nonlinear.NODE_PARAMETER
            continue
        end
        parent_value = scale * ex.reverse_storage[node.parent]
        if !isfinite(ex.partials_storage[k]) && iszero(parent_value)
            reverse_storage_ϵ[k] = zero(ForwardDiff.Partials{N,T})
        else
            reverse_storage_ϵ[k] =
                partials_storage_ϵ[k] * parent_value +
                reverse_storage_ϵ[node.parent] * ex.partials_storage[k]
        end
        if node.type == Nonlinear.NODE_VARIABLE
            @inbounds output_ϵ[node.index] += reverse_storage_ϵ[k]
        elseif node.type == Nonlinear.NODE_SUBEXPRESSION
            @inbounds subexpression_output[node.index] +=
                scale * ex.reverse_storage[k]
            @inbounds subexpression_output_ϵ[node.index] += reverse_storage_ϵ[k]
        end
    end
    return
end
