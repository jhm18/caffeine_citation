#	leiden_tools.jl -- Leiden Community Detection
#	Jonathan H. Morgan, Ph.D. & Sarah Delmar, Ph.D.
#	8 September 2026
#
#	WHERE THIS SITS. Second of three source files included by
#	community_detection_tools.jl:
#
#		pajek_io.jl      Pajek format in and out
#		leiden_tools.jl  (this file)  Leiden community detection
#		champ_tools.jl   CHAMP resolution selection
#
#	Pulled from Large_Graph_Similarity.jl. This is the dependency closure of
#	leiden_community_detection, computed rather than assembled by hand, so the
#	file runs standalone:
#
#		_edgelist_to_sparse_matrix          _remap_membership
#		_graph_to_sparse_matrix             _symmetrize_for_undirected
#		_is_symmetric                       _internal_edge_weight
#		_is_binary_matrix                   _community_degree_sums
#		_binarize_matrix                    calculate_modularity
#		delta_modularity_undirected_best!   _refine_connectivity!
#		delta_modularity_directed_best!     _contract_by_membership
#		_leiden_single_run_preprocessed     leiden_community_detection
#
#	REVISED 15 DECEMBER 2026: THE REFINEMENT PHASE. The routine pulled from
#	Large_Graph_Similarity.jl moved nodes, split disconnected communities and
#	contracted on the result, which is Louvain with a connectivity guarantee. The
#	refinement phase of Traag, Waltman and van Eck (2019) is now in place, so
#	this file is no longer verbatim. Five functions were added and one rewritten:
#
#		_refinement_penalty                 _sample_refinement_target
#		_weight_within_community            _refine_partition
#		_bin_weights_by_subcommunity!       _leiden_single_run_preprocessed (rewritten)
#
#	Every partition written before this date came from the earlier routine.
#
#	TWO FUNCTIONS DELIBERATELY LEFT BEHIND. logsumexp is titled a modularity helper
#	in the source but is not reached from leiden_community_detection, so it is dead
#	weight here. _aggregate_multi_edges is called by CHAMP rather than by Leiden and
#	belongs in champ_tools.jl.
#
#	VISIBILITY follows Large_Graph_Similarity's own export list, not the underscore
#	convention: calculate_modularity and leiden_community_detection are exported
#	there and are exported here. The two delta_modularity_*_best! functions carry no
#	leading underscore but are not exported there, and are not exported here either.
#
#	Packages
	using DataFrames
	using LinearAlgebra
	using ProgressMeter
	using Random
	using SparseArrays

##########################
#   GRAPH CONSTRUCTION   #
##########################

#	Helper Function for degree calculations: edge list to sparse adjacency matrix
	function _edgelist_to_sparse_matrix(edges::DataFrame; weighted::Bool=true)
		"""
		Args:
			edges::DataFrame: DataFrame with src, dst, and optionally weight columns
			weighted::Bool: use weights if true and available (default = true)
		Returns:
			Tuple{SparseMatrixCSC{Float64,Int64}, Dict{Any,Int}, Vector{Any}}
		Notes:
			Returns (adj_matrix, node_to_idx, idx_to_node).
			Handles arbitrary node identifiers.
		"""
		
		#	Extract unique nodes and create mappings
			all_nodes = unique(vcat(edges.src, edges.dst))
			n = length(all_nodes)
			node_to_idx = Dict(node => i for (i, node) in enumerate(all_nodes))
			idx_to_node = all_nodes
		
		#	Map edges to indices
			src_idx = [node_to_idx[s] for s in edges.src]
			dst_idx = [node_to_idx[d] for d in edges.dst]
		
		#	Determine weights
			if weighted && hasproperty(edges, :weight)
				#	Use provided weights
					weights = Float64.(edges.weight)
			else
				#	Unweighted: use 1.0 for all edges
					weights = ones(Float64, nrow(edges))
			end
		
		#	Build sparse adjacency matrix
			adj_matrix = sparse(src_idx, dst_idx, weights, n, n)
		
		#	Return matrix and mappings
			return (adj_matrix, node_to_idx, idx_to_node)
	end

#	Helper: graph (nodes + edges) to sparse adjacency with fixed node universe
	function _graph_to_sparse_matrix(edges::DataFrame;
									nodes::Union{Nothing,DataFrame,AbstractVector{<:AbstractString}}=nothing,
									weighted::Bool=true)
		"""
		Args:
			edges::DataFrame
				Required columns: :src, :dst
				Optional column:  :weight
				src/dst are node IDs (treated as String; supports long IDs)
		
			nodes::Union{Nothing,DataFrame,Vector{<:AbstractString}}
				Nothing  → infer nodes from edges (isolates excluded)
				DataFrame: columns :id and :label (both string vectors). Uses :id as the ID universe.
				Vector   : string vector of node IDs forming the ID universe (includes isolates, if any)
		
			weighted::Bool
				If true and edges has :weight, use it; otherwise use ones.
				If false, ignore any :weight column and use ones.
		
		Returns:
			Tuple{SparseMatrixCSC{Float64,Int64}, Dict{Any,Int}, Vector{Any}}
				(adj_matrix, node_to_idx, idx_to_node)
		
		Notes:
			- When `nodes` is provided, the returned matrix is sized to that universe
			(so isolates are included). All edge endpoints must exist in `nodes`.
			- When `nodes` is not provided, falls back to `_edgelist_to_sparse_matrix`
			which infers the node set from edge endpoints only.
		"""

		#	Basic validation for edge columns
			@assert hasproperty(edges, :src) && hasproperty(edges, :dst) "_graph_to_sparse_matrix: edges must have :src and :dst"

		#	Fallback: no nodes supplied → just delegate to the existing helper
			if nodes === nothing
				return _edgelist_to_sparse_matrix(edges; weighted=weighted)
			end

		#	Build the fixed node universe (idx_to_node) and mapping (node_to_idx)
			ids = String[]
			if nodes isa DataFrame
				#	Nodes as a DataFrame of IDs and Labels (Screen Names)
					ndf = nodes::DataFrame
					@assert hasproperty(ndf, :id) && hasproperty(ndf, :label) "_graph_to_sparse_matrix: nodes DataFrame must have :id and :label"
					ids = String.(ndf.id)
			else
				#	Vector of node IDs
					ids = String.(nodes::AbstractVector{<:AbstractString})
			end

		#	Specifyign Node Specific Return Objects
			n = length(ids)
			node_to_idx = Dict{Any,Int}(id => i for (i, id) in enumerate(ids))
			if(typeof(nodes) == DataFrame)
				idx_to_node = nodes
			else
				idx_to_node = Vector{Any}(ids)  # keep Any to match requested return type
			end

		#	Map edge endpoints to indices (validate all endpoints are known)
			src_ids = String.(edges.src)
			dst_ids = String.(edges.dst)

			unknown_src = Set{String}(s for s in src_ids if !haskey(node_to_idx, s))
			unknown_dst = Set{String}(d for d in dst_ids if !haskey(node_to_idx, d))
			if !isempty(unknown_src) || !isempty(unknown_dst)
				missing_ids = union(unknown_src, unknown_dst)
				examples = join(collect(Iterators.take(missing_ids, 5)), ", ")
				throw(ArgumentError("_graph_to_sparse_matrix: edges reference IDs not present in supplied nodes (examples: $examples)"))
			end

			src_idx = [node_to_idx[s] for s in src_ids]
			dst_idx = [node_to_idx[d] for d in dst_ids]

		#	Determine edge weights per spec
			use_weights = weighted && hasproperty(edges, :weight)
			weights = use_weights ? Float64.(edges.weight) : ones(Float64, nrow(edges))

		#	Construct sparse adjacency (no symmetrization here; caller decides)
			adj_matrix = sparse(src_idx, dst_idx, weights, n, n)

		#	Return adjacency and mappings
			return (adj_matrix, node_to_idx, idx_to_node)
	end

#	NORMALIZATION FUNCTIONS

#	Helper Function: Check Matrix Symmetry
	function _is_symmetric(adj::SparseMatrixCSC{<:Real,Int}; 
	                      directed::Union{Bool,Nothing}=nothing, 
	                      atol::Float64=1e-12)
		"""
		Args:
			adj::SparseMatrixCSC: matrix to check
			directed::Union{Bool,Nothing}: graph type or nothing for pure check
			atol::Float64: absolute tolerance (default = 1e-12)
		Returns:
			Bool: true if symmetric within tolerance
		Notes:
			If directed=nothing: checks actual numerical symmetry
			If directed=false: returns true (undirected assumed symmetric)
			If directed=true: checks actual numerical symmetry
		"""
		
		#	Validation
			if size(adj, 1) != size(adj, 2)
				throw(ArgumentError("Adjacency must be square"))
			end
		
		#	Convention-Based Check
			if directed === false
				return true  # Undirected => symmetric by convention
			end
		
		#	Numerical Symmetry Check
			delta = adj - adj'
			return LinearAlgebra.norm(delta, 1) <= atol
	end

#	Helper Function for leiden_community_detection: Detect Binary Matrix
	function _is_binary_matrix(A::SparseMatrixCSC; directed::Bool, atol::Float64=1e-12)
		"""
		Args:
			A::SparseMatrixCSC: matrix to check
			directed::Bool: expected diagonal convention
			atol::Float64: absolute tolerance (default = 1e-12)
		Returns:
			Bool: true if binary under convention
		Notes:
			Binary means off-diagonal ∈ {0,1}, diagonal ∈ {0,1} if directed
			or {0,2} if undirected.
		"""
		
		#	Extract Non-Zero Elements
			rows, cols, vals = findnz(A)
		
		#	Check Each Non-Zero Value
			for k in eachindex(vals)
				i, j = rows[k], cols[k]
				v = vals[k]
				
				if i == j
					#	Diagonal Elements
						if directed
							valid = abs(v) ≤ atol || abs(v - 1.0) ≤ atol
						else
							valid = abs(v) ≤ atol || abs(v - 2.0) ≤ atol
						end
						if !valid
							return false
						end
				else
					#	Off-Diagonal Elements
						if !(abs(v) ≤ atol || abs(v - 1.0) ≤ atol)
							return false
						end
				end
			end
		
		#	All Values Valid
			return true
	end

#	Helper Function for leiden_community_detection: Binarize Matrix
	function _binarize_matrix(A::SparseMatrixCSC; directed::Bool)
		"""
		Args:
			A::SparseMatrixCSC: matrix to binarize
			directed::Bool: graph type for diagonal convention
		Returns:
			SparseMatrixCSC: binarized copy of matrix
		Notes:
			Off-diagonal → {0,1}, diagonal → {0,1} if directed
			or {0,2} if undirected. Symmetrizes if undirected.
		"""
		
		#	Create Working Copy
			B = copy(A)
		
		#	Binarize Off-Diagonal Elements
			@inbounds for j in 1:size(B, 2)
				for p in B.colptr[j]:(B.colptr[j+1] - 1)
					i = B.rowval[p]
					if i != j
						B.nzval[p] = (B.nzval[p] > 0) ? 1.0 : 0.0
					end
				end
			end
		
		#	Set Diagonal Convention
			if directed
				d = (diag(B) .> 0) .* 1.0
			else
				d = (diag(B) .> 0) .* 2.0
			end
			B = B + spdiagm(0 => (d .- diag(B)))
		
		#	Symmetrize for Undirected
			if !directed
				B = max.(B, B')
			end
		
		#	Return Binarized Matrix
			return B
	end

##################
#   MODULARITY   #
##################

#	Modularity Helper Function for calculate_modularity: Compact Membership Remap
	function _remap_membership(membership::Vector{Int})
		"""
		Args:
			membership::Vector{Int}: community assignments (any integer labels)
		Returns:
			Tuple{Vector{Int}, Int}: (remapped membership in 1..C, number of communities C)
		Notes:
			Remaps arbitrary integer labels to contiguous 1..C indexing without
			allocating a Dict for small label sets. Uses sortperm for stable
			ordering so that downstream code sees deterministic community ids.
		"""

		#	Identify Unique Labels
			labels = sort(unique(membership))
			C = length(labels)

		#	Fast Path: Already in 1..C
			if C == length(membership)
				#	Each node in its own community; trivial mapping
					return (collect(1:C), C)
			end
			if labels[1] == 1 && labels[end] == C
				#	Already 1..C contiguous; no remap needed
					return (membership, C)
			end

		#	Build Label-to-Index Lookup via Sorted Search
			n = length(membership)
			mapped = Vector{Int}(undef, n)
			@inbounds for i in 1:n
				mapped[i] = searchsortedfirst(labels, membership[i])
			end

		#	Return Remapped Membership and Community Count
			return (mapped, C)
	end

#	Modularity Helper Function for calculate_modularity: Symmetrize Adjacency for Undirected
	function _symmetrize_for_undirected(adj::SparseMatrixCSC{Float64,Int}, weighted::Bool)
		"""
		Args:
			adj::SparseMatrixCSC{Float64,Int}: adjacency matrix
			weighted::Bool: if true, average forward and reverse; if false, logical OR
		Returns:
			SparseMatrixCSC{Float64,Int}: symmetrized adjacency
		Notes:
			For undirected modularity, igraph convention requires symmetric input.
			Skips the work entirely if adj is already symmetric (cheap to check
			structurally and avoids allocation in the common case).
		"""

		#	Check Symmetry Cheaply
			if adj == adj'
				#	Already symmetric; no work needed
					return adj
			end

		#	Symmetrize
			if weighted
				#	Average forward and reverse weights
					return 0.5 .* (adj + adj')
			else
				#	Logical OR via element-wise max
					return max.(adj, adj')
			end
	end

#	Modularity Helper Function for calculate_modularity: Block-Diagonal Internal Edge Weight
	function _internal_edge_weight(adj::SparseMatrixCSC{Float64,Int}, mapped::Vector{Int})
		"""
		Args:
			adj::SparseMatrixCSC{Float64,Int}: adjacency matrix
			mapped::Vector{Int}: membership remapped to 1..C
		Returns:
			Float64: sum of edge weights where source and target are in same community
		Notes:
			Replaces the S' * adj * S matmul plus diagonal extraction. Iterates
			directly over the CSC nonzeros, adding edge weight w_ij to the running
			sum whenever mapped[i] == mapped[j]. O(nnz) with no allocation.
		"""

		#	Extract CSC Internals
			rows = rowvals(adj)
			vals = nonzeros(adj)
			n    = size(adj, 2)

		#	Accumulate Intra-Community Edge Weight
			internal = 0.0
			@inbounds for j in 1:n
				cj = mapped[j]
				for k in nzrange(adj, j)
					i = rows[k]
					if mapped[i] == cj
						internal += vals[k]
					end
				end
			end

		#	Return Internal Weight Sum
			return internal
	end

#	Modularity Helper Function for calculate_modularity: Community Degree Sums
	function _community_degree_sums(degree::Vector{Float64}, mapped::Vector{Int}, C::Int)
		"""
		Args:
			degree::Vector{Float64}: per-node degree (or strength) vector
			mapped::Vector{Int}: membership remapped to 1..C
			C::Int: number of communities
		Returns:
			Vector{Float64}: per-community total degree
		Notes:
			Replaces S' * degree as a single linear pass with no sparse allocation.
		"""

		#	Accumulate Per-Community Sum
			K = zeros(Float64, C)
			n = length(degree)
			@inbounds for i in 1:n
				K[mapped[i]] += degree[i]
			end

		#	Return Community Degree Vector
			return K
	end

#	Calculate Modularity for Leiden, CHAMP, and Modularity Vitality Functions
	function calculate_modularity(adj::SparseMatrixCSC, membership::Vector{Int};
	                              weighted::Bool = true,
	                              directed::Bool = false,
	                              γ::Float64     = 1.0)
		"""
		Args:
			adj::SparseMatrixCSC: adjacency matrix (may contain weights)
			membership::Vector{Int}: community assignment for each node
			weighted::Bool: use edge weights if true (default = true)
			directed::Bool: treat as directed graph (default = false)
			γ::Float64: resolution parameter (default = 1.0)
		Returns:
			Float64: modularity score
		Notes:
			Drop-in replacement for the prior calculate_modularity. Matches igraph's
			modularity calculation for weighted/unweighted and directed/undirected
			graphs. Self-loops handled correctly.

			Optimization: replaces the S' * adj * S sparse matmul with direct
			iteration over CSC nonzeros, accumulating into small dense vectors of
			length C (number of communities). Eliminates intermediate allocation
			and is O(nnz + n) per call rather than O(nnz * C).

			For repeated calls in a hot loop with fixed adj, prefer
			calculate_modularity_cached which avoids recomputing degrees and total
			weight on every call.
		"""

		#	Validation
			n = size(adj, 1)
			@assert size(adj, 2) == n "calculate_modularity: adj must be square"
			@assert length(membership) == n "membership length mismatch with adjacency matrix"

		#	Type Conversion for Consistency
			adj = SparseMatrixCSC{Float64,Int}(adj)

		#	Handle Unweighted Case
			if !weighted
				I, J, _ = findnz(adj)
				adj = sparse(I, J, ones(Float64, length(I)), n, n)
			end

		#	Compact Membership to 1..C
			mapped, C = _remap_membership(membership)

		#	Branch on Graph Type
			if directed
				#	Directed Degree Calculation
					k_out = vec(sum(adj, dims = 2))
					k_in  = vec(sum(adj, dims = 1))
					m     = sum(adj)

					if m == 0.0
						return 0.0
					end

				#	Internal Edge Weight (via direct CSC iteration)
					internal = _internal_edge_weight(adj, mapped)

				#	Community Degree Sums
					K_out = _community_degree_sums(k_out, mapped, C)
					K_in  = _community_degree_sums(k_in,  mapped, C)

				#	Expected Edges (Directed Null Model)
					expected = 0.0
					@inbounds for c in 1:C
						expected += (K_out[c] * K_in[c]) / m
					end

				#	Return Directed Modularity
					return (internal - γ * expected) / m

			else
				#	Symmetrize for Undirected
					adj = _symmetrize_for_undirected(adj, weighted)

				#	Undirected Degree Calculation
					k     = vec(sum(adj, dims = 2))
					two_m = sum(adj)

					if two_m == 0.0
						return 0.0
					end

				#	Internal Edge Weight (via direct CSC iteration)
					internal = _internal_edge_weight(adj, mapped)

				#	Community Degree Sums
					K = _community_degree_sums(k, mapped, C)

				#	Expected Weight (Undirected Null Model)
					expected = 0.0
					@inbounds for c in 1:C
						expected += (K[c]^2) / two_m
					end

				#	Return Undirected Modularity
					return (internal - γ * expected) / two_m
			end
	end
	@doc raw"""
	**Description**
	Calculate the modularity of a graph with respect to a given community partition. Supports both weighted/unweighted and directed/undirected graphs, matching igraph's implementation. Handles self-loops correctly and accepts arbitrary integer community labels (not required to be contiguous).

	**Usage**
	`calculate_modularity(adj::SparseMatrixCSC, membership::Vector{Int}; weighted::Bool=true, directed::Bool=false, γ::Float64=1.0)`

	**Arguments**
	- `adj::SparseMatrixCSC`: Adjacency matrix of the graph (may contain edge weights). Must be square; `size(adj, 1) == size(adj, 2)`.
	- `membership::Vector{Int}`: Community assignment for each node. Length must equal `size(adj, 1)`. Labels need not be contiguous; the function remaps internally.
	- `weighted::Bool`: If `true`, use the edge weights stored in `adj`; if `false`, binarize the adjacency matrix before computing modularity (default `true`).
	- `directed::Bool`: If `true`, use the directed-modularity formula with separate in- and out-degree null models. If `false`, symmetrize the adjacency first and use the undirected formula (default `false`).
	- `γ::Float64`: Resolution parameter for the generalized modularity formula (default `1.0`).

	**Details**
	Implements the Newman-Girvan modularity score:

	- **Undirected:** `Q = (1 / 2m) Σ_ij [A_ij − γ · k_i · k_j / (2m)] δ(c_i, c_j)`
	- **Directed:** `Q = (1 / m) Σ_ij [A_ij − γ · k_i^out · k_j^in / m] δ(c_i, c_j)`

	where `A_ij` is the (weighted) adjacency entry, `k_i` is node `i`'s degree (or strength, for weighted graphs), `c_i` is `i`'s community label, and `m` is the total edge weight (or twice the total, in the undirected case).

	The resolution parameter `γ` controls the trade-off between intra-community edge density and community size:
	- `γ < 1.0`: Favors larger communities.
	- `γ = 1.0`: Standard Newman-Girvan modularity.
	- `γ > 1.0`: Favors smaller, denser communities.

	For undirected calculations, the matrix is symmetrized via averaging (`0.5 * (A + A')`) for weighted graphs and element-wise maximum for unweighted. Self-loops are preserved correctly per the igraph convention.

	**Performance Notes**
	This implementation avoids the standard `S' * A * S` block-matrix computation, which allocates a `C × C` sparse intermediate when only the diagonal is needed. Instead, the function iterates directly over the CSC nonzeros of the adjacency matrix and accumulates intra-community edge weights in a single linear pass. Memory allocation is bounded by `O(C)` for the community-degree vector rather than `O(C^2)` for the full block matrix. Operation count is `O(nnz + n)` rather than `O(nnz · C)`.

	For repeated calls in a hot loop with a fixed adjacency matrix (e.g., Leiden's local-move phase), prefer `calculate_modularity_cached`, which accepts a precomputed cache of degrees and total weight.

	**Value**
	Returns a `Float64` in the range `[-1, 1]`. Higher values indicate stronger community structure. A value of `0.0` corresponds to no better-than-random community structure (e.g., when the graph has no edges or when the partition is trivial).

	**Examples**
	```julia
			using SparseArrays

			#	Simple unweighted undirected graph
				adj = sparse([1,2,3], [2,3,1], ones(3), 3, 3)
				membership = [1, 1, 2]
				Q = calculate_modularity(adj, membership; weighted = false)

			#	Weighted directed graph
				adj = sparse([1,2], [2,3], [0.5, 1.0], 3, 3)
				Q = calculate_modularity(adj, membership; directed = true)

			#	Resolution sweep for community-size sensitivity
				gammas = collect(0.5:0.1:2.0)
				Qs = [calculate_modularity(adj, membership; γ = γ) for γ in gammas]
	```

	**See Also**
	`calculate_modularity_cached`, `leiden_community_detection`, `champ_community_detection`

	**References**
	Newman & Girvan (2004). "Finding and evaluating community structure in networks." Phys. Rev. E 69:026113.

	Reichardt & Bornholdt (2006). "Statistical mechanics of community detection." Phys. Rev. E 74:016110.
	""" calculate_modularity

##############
#   LEIDEN   #
##############

#	Leidden Community Helper Function for delta_modularity_best!: Undirected Best-Move Evaluation
	function delta_modularity_undirected_best!(adj::SparseMatrixCSC{Float64,Int},
	                                            i::Int,
	                                            c_old::Int,
	                                            membership::Vector{Int},
	                                            k::Vector{Float64},
	                                            K::Vector{Float64},
	                                            two_m::Float64,
	                                            node_to_comm::Vector{Float64};
	                                            γ::Float64 = 1.0)
		"""
		Args:
			adj::SparseMatrixCSC{Float64,Int}: symmetric weighted adjacency (preprocessed)
			i::Int: index of the node being evaluated
			c_old::Int: current community of node i
			membership::Vector{Int}: current community labels (1..C)
			k::Vector{Float64}: per-node degree vector
			K::Vector{Float64}: per-community total degree vector
			two_m::Float64: total weight × 2 (i.e., sum(adj) for a symmetric adj)
			node_to_comm::Vector{Float64}: pre-allocated work vector of length ≥ C; modified in place
			γ::Float64: resolution parameter (default = 1.0)
		Returns:
			Tuple{Int, Float64}: (best_community, best_ΔQ); returns (c_old, 0.0) if no
			move improves modularity
		Notes:
			Walks node i's neighbors once, binning edge weights by neighbor community
			into node_to_comm. Then evaluates ΔQ for each community that received any
			weight and returns the best candidate.

			The work vector is reset via tracked-index zeroing (not a full clear) so
			repeated use is O(degree of i) per call.

			Δ formula (undirected, single move from c_old to c_new), with m = two_m/2:
				ΔQ = (1/m) × [
					(k_{i,c_new} - k_{i,c_old})
					- γ × k_i × (K[c_new] - K[c_old] + k_i) / (2m)
				]
			Equivalently, using two_m directly:
				ΔQ = (2/two_m) × (k_{i,c_new} - k_{i,c_old})
				   - γ × k_i × (K[c_new] - K[c_old] + k_i) × (2 / two_m^2)
			where k_{i,c} = sum of edge weights from i into community c (excluding
			self-loops).
		"""

		#	Adjacency Internals
			rows = rowvals(adj)
			vals = nonzeros(adj)

		#	Walk Neighbors and Bin by Community (Track Touched Indices)
			touched = Int[]
			sizehint!(touched, 16)
			@inbounds for nz in nzrange(adj, i)
				j = rows[nz]
				if j == i
					continue                        # skip self-loops
				end
				c_j = membership[j]
				if node_to_comm[c_j] == 0.0
					push!(touched, c_j)             # first edge into this community
				end
				node_to_comm[c_j] += vals[nz]
			end

		#	Cache Loop-Invariant Quantities
			k_i           = k[i]
			K_old         = K[c_old]
			k_i_old       = node_to_comm[c_old]     # weight from i into its current community
			inv_m         = 2.0 / two_m             # = 1/m  where m = two_m/2
			inv_two_m_sq  = 2.0 / (two_m * two_m)   # = 1/(m * two_m)
			penalty_old   = γ * k_i * (K_old - k_i) * inv_two_m_sq

		#	Evaluate Each Candidate and Track Best
			best_c  = c_old
			best_ΔQ = 0.0
			@inbounds for c_new in touched
				if c_new == c_old
					continue                        # not a move
				end
				k_i_new  = node_to_comm[c_new]
				gain     = (k_i_new - k_i_old) * inv_m
				penalty  = γ * k_i * K[c_new] * inv_two_m_sq - penalty_old
				ΔQ       = gain - penalty
				if ΔQ > best_ΔQ
					best_ΔQ = ΔQ
					best_c  = c_new
				end
			end

		#	Reset Touched Entries in Work Vector
			@inbounds for c in touched
				node_to_comm[c] = 0.0
			end

		#	Return Best Candidate
			return (best_c, best_ΔQ)
	end

#	Leidden Community Helper Function for delta_modularity_best!: Directed Best-Move Evaluation
	function delta_modularity_directed_best!(adj::SparseMatrixCSC{Float64,Int},
	                                          i::Int,
	                                          c_old::Int,
	                                          membership::Vector{Int},
	                                          k_in::Vector{Float64},
	                                          k_out::Vector{Float64},
	                                          K_in::Vector{Float64},
	                                          K_out::Vector{Float64},
	                                          m::Float64,
	                                          node_to_comm_in::Vector{Float64},
	                                          node_to_comm_out::Vector{Float64};
	                                          γ::Float64 = 1.0)
		"""
		Args:
			adj::SparseMatrixCSC{Float64,Int}: directed weighted adjacency
			i::Int: index of the node being evaluated
			c_old::Int: current community of node i
			membership::Vector{Int}: current community labels (1..C)
			k_in::Vector{Float64}: per-node in-degree
			k_out::Vector{Float64}: per-node out-degree
			K_in::Vector{Float64}: per-community total in-degree
			K_out::Vector{Float64}: per-community total out-degree
			m::Float64: total edge weight (sum(adj) for directed)
			node_to_comm_in::Vector{Float64}: work vector for incoming edges; modified in place
			node_to_comm_out::Vector{Float64}: work vector for outgoing edges; modified in place
			γ::Float64: resolution parameter (default = 1.0)
		Returns:
			Tuple{Int, Float64}: (best_community, best_ΔQ); returns (c_old, 0.0) if no
			move improves modularity
		Notes:
			Walks node i's outgoing edges (CSC column) and incoming edges (scan across
			columns for entries with row i) once each, binning edge weights into the
			two work vectors. Then evaluates ΔQ for each community reachable from i
			and returns the best candidate.

			Both work vectors must have length ≥ length(K_in). They are reset via
			tracked-index zeroing at function exit.

			Δ formula (directed, single move from c_old to c_new):
				ΔQ = (1/m) × [
					(k_{i,c_new}^in + k_{i,c_new}^out - k_{i,c_old}^in - k_{i,c_old}^out)
				] - γ × [
					k_i^out × (K_in[c_new]  - K_in[c_old]  + k_i^in) +
					k_i^in  × (K_out[c_new] - K_out[c_old] + k_i^out)
				] / m^2
			where k_{i,c}^in is the weight of edges from community c into i and
			k_{i,c}^out is the weight of edges from i into community c.

			Incoming-edge walk is currently O(nnz) because it scans all columns of
			adj for entries with row i. For improved performance on large graphs,
			a future revision will accept a pre-computed transpose (adj') for CSR-
			style row access via nzrange(adj', i).
		"""

		#	Adjacency Internals
			rows = rowvals(adj)
			vals = nonzeros(adj)

		#	Walk Outgoing Edges (Column i of CSC)
			touched_out = Int[]
			sizehint!(touched_out, 16)
			@inbounds for nz in nzrange(adj, i)
				j = rows[nz]
				if j == i
					continue
				end
				c_j = membership[j]
				if node_to_comm_out[c_j] == 0.0
					push!(touched_out, c_j)
				end
				node_to_comm_out[c_j] += vals[nz]
			end

		#	Walk Incoming Edges (Scan All Columns for Row i)
			touched_in = Int[]
			sizehint!(touched_in, 16)
			n_cols = size(adj, 2)
			@inbounds for col in 1:n_cols
				if col == i
					continue
				end
				for nz in nzrange(adj, col)
					if rows[nz] == i
						c_col = membership[col]
						if node_to_comm_in[c_col] == 0.0
							push!(touched_in, c_col)
						end
						node_to_comm_in[c_col] += vals[nz]
						break                       # at most one entry per (col, i) in CSC
					end
				end
			end

		#	Cache Loop-Invariant Quantities
			k_i_in       = k_in[i]
			k_i_out      = k_out[i]
			K_in_old     = K_in[c_old]
			K_out_old    = K_out[c_old]
			k_i_in_old   = node_to_comm_in[c_old]
			k_i_out_old  = node_to_comm_out[c_old]
			inv_m        = 1.0 / m
			inv_m_sq     = 1.0 / (m * m)

			#	Penalty contribution from leaving c_old (computed with i still in c_old,
			#	so we subtract i's degrees to get the "rest of c_old" community degrees)
				penalty_old = γ * (
					k_i_out * (K_in_old  - k_i_in) +
					k_i_in  * (K_out_old - k_i_out)
				) * inv_m_sq

		#	Union of Touched Communities (Candidates are the Union of In and Out Neighbors)
			candidates = Int[]
			sizehint!(candidates, length(touched_in) + length(touched_out))
			@inbounds for c in touched_in
				push!(candidates, c)
			end
			@inbounds for c in touched_out
				if node_to_comm_in[c] == 0.0          # not already added from touched_in
					push!(candidates, c)
				end
			end

		#	Evaluate Each Candidate and Track Best
			best_c  = c_old
			best_ΔQ = 0.0
			@inbounds for c_new in candidates
				if c_new == c_old
					continue
				end
				k_i_in_new  = node_to_comm_in[c_new]
				k_i_out_new = node_to_comm_out[c_new]

				gain = (k_i_in_new + k_i_out_new - k_i_in_old - k_i_out_old) * inv_m

				penalty_new = γ * (
					k_i_out * K_in[c_new] +
					k_i_in  * K_out[c_new]
				) * inv_m_sq

				ΔQ = gain - (penalty_new - penalty_old)
				if ΔQ > best_ΔQ
					best_ΔQ = ΔQ
					best_c  = c_new
				end
			end

		#	Reset Touched Entries in Work Vectors
			@inbounds for c in touched_in
				node_to_comm_in[c] = 0.0
			end
			@inbounds for c in touched_out
				node_to_comm_out[c] = 0.0
			end

		#	Return Best Candidate
			return (best_c, best_ΔQ)
	end

#	Leidden Community Helper Function: Ensure Connectivity Within Communities
	function _refine_connectivity!(adj::SparseMatrixCSC, membership::Vector{Int}; directed::Bool=false)
		"""
		Args:
			adj::SparseMatrixCSC: adjacency matrix
			membership::Vector{Int}: community labels (modified in-place)
			directed::Bool: whether graph is directed (default = false)

		Returns:
			Nothing (membership updated in-place)

		Notes:
			- Splits disconnected communities into separate components.
			- Undirected: ensures connected subgraphs (standard connectivity).
			- Directed: ensures weakly connected subgraphs (union of in/out edges).
			- Defensive checks ensure |membership| == size(adj,1) and Int labels.
		"""

		#	Defensive checks
			n = size(adj, 1)
			@assert size(adj,1) == size(adj,2) "_refine_connectivity!: adj must be square"
			@assert length(membership) == n "_refine_connectivity!: membership length must match adj"
			@assert eltype(membership) <: Integer "_refine_connectivity!: membership labels must be integers"

		#	Build neighbor lists (use sets to avoid duplicates)
			rows, cols, vals = findnz(adj)
			if directed
				#	Weak connectivity: undirected view of edges
					neighbors_sets = [Set{Int}() for _ in 1:n]
					for k in eachindex(vals)
						i, j = rows[k], cols[k]
						if i != j
							push!(neighbors_sets[i], j)
							push!(neighbors_sets[j], i)
						end
					end
					neighbors = [collect(s) for s in neighbors_sets]
			else
				#	Undirected connectivity: bidirectional neighbors
					neighbors_sets = [Set{Int}() for _ in 1:n]
					for k in eachindex(vals)
						i, j = rows[k], cols[k]
						if i != j
							push!(neighbors_sets[i], j)
							push!(neighbors_sets[j], i)
						end
					end
					neighbors = [collect(s) for s in neighbors_sets]
			end

		#	Process each community; split into components if needed
			current_max = maximum(membership)
			comms = unique(membership)
			for c in comms
				nodes = findall(==(c), membership)
				if length(nodes) ≤ 1
					continue
				end

				unvisited = Set(nodes)
				first_component = true

				while !isempty(unvisited)
					#	Create Iteration Objects
						start = first(unvisited)
						queue = [start]
						component = Int[]
						delete!(unvisited, start)

					#	BFS over the induced subgraph of community c
						while !isempty(queue)
							v = popfirst!(queue)
							push!(component, v)
							for nbr in neighbors[v]
								if (nbr in unvisited) && (membership[nbr] == c)
									delete!(unvisited, nbr)
									push!(queue, nbr)
								end
							end
						end

					#	Label additional components with new community IDs
						if !first_component
							current_max += 1
							for v in component
								membership[v] = current_max
							end
						end
						first_component = false
				end
			end

		#	Memberships Updated in Place
			return nothing
	end

#	Leidden Community Helper Function: Contract Graph by Community Structure
	function _contract_by_membership(adj::SparseMatrixCSC,
									membership::Vector{Int};
									directed::Bool=false,
									weighted::Bool=true)
		"""
		Args:
			adj::SparseMatrixCSC: adjacency matrix
			membership::Vector{Int}: community labels for each node (length == size(adj,1))
			directed::Bool: preserve directionality (default = false)
			weighted::Bool: preserve weights (true=sum weights; false=binarize/OR)

		Returns:
			SparseMatrixCSC{Float64,Int}: contracted adjacency (communities as supernodes)

		Notes:
			- Aggregates edges between communities.
			- Self-loops in the contracted graph represent intra-community edges.
			- For undirected graphs, the result is symmetrized at the end.
			- For weighted=false, nonzero entries are binarized (set to 1.0).
			- Defensive checks ensure |membership| == size(adj,1) and Int labels.
		"""

		#	Defensive checks
			n = size(adj, 1)
			@assert size(adj,1) == size(adj,2) "_contract_by_membership: adj must be square"
			@assert length(membership) == n "_contract_by_membership: membership length must match adj"
			@assert eltype(membership) <: Integer "_contract_by_membership: membership labels must be integers"

		#	Map communities to consecutive indices 1..C
			unique_comms = sort(unique(membership))
			label_map = Dict(old => new for (new, old) in enumerate(unique_comms))
			C = length(unique_comms)

		#	Aggregate edges by community pairs
			rows, cols, vals = findnz(adj)
			edge_dict = Dict{Tuple{Int,Int}, Float64}()

			for k in eachindex(vals)
				ci = label_map[membership[rows[k]]]
				cj = label_map[membership[cols[k]]]
				key = (ci, cj)
				edge_dict[key] = get(edge_dict, key, 0.0) + vals[k]
			end

		#	Build sparse matrix from aggregated pairs
			I = Int[]; J = Int[]; V = Float64[]
			sizehint!(I, length(edge_dict))
			sizehint!(J, length(edge_dict))
			sizehint!(V, length(edge_dict))
			for ((ci, cj), w) in edge_dict
				push!(I, ci); push!(J, cj); push!(V, w)
			end
			S = sparse(I, J, V, C, C)

		#	Binarize if unweighted was requested
			if !weighted
				#	Set all nonzeros to 1.0
					S.nzval .= 1.0
			end

		#	Undirected: enforce symmetry
			if !directed
				if weighted
					#	Average to re-impose exact symmetry without changing total mass
						S = 0.5 .* (S + S')
				else
					#	Logical OR for unweighted undirected
					# 	(since all nonzeros are 1.0 now, max acts as OR)
						S = max.(S, S')
						S.nzval .= 1.0  # keep it strictly binary
				end
			end

		#	Returns Contracted Adjacency Matrix (communities as supernodes)
			return S
	end

#	Helper Function for _refine_partition: Expected-Weight Penalty Between Two Node Sets
	function _refinement_penalty(a_out::Float64, a_in::Float64,
	                             b_out::Float64, b_in::Float64,
	                             γ::Float64, denom::Float64)
		"""
		Args:
			a_out::Float64: total out-degree of the first node set
			a_in::Float64: total in-degree of the first node set
			b_out::Float64: total out-degree of the second node set
			b_in::Float64: total in-degree of the second node set
			γ::Float64: resolution parameter
			denom::Float64: sum(adj) for a directed graph, 2 * sum(adj) for an undirected one
		Returns:
			Float64: γ times the edge weight the null model expects between the two sets
		Notes:
			The quantity is in edge-weight units, the same units as the observed
			weight it is compared with.

			Directed: γ (a_out b_in + a_in b_out) / m, counting both directions.
			Undirected: the caller passes the degree as both out and in and
			denom = 2 * two_m, which reduces this to γ a b / two_m, the single-count
			form delta_modularity_undirected_best! uses.
		"""

		#	Assembling Result
			return γ * (a_out * b_in + a_in * b_out) / denom
	end

#	Helper Function for _refine_partition: Edge Weight From a Node to the Rest of Its Community
	function _weight_within_community(adj::SparseMatrixCSC{Float64,Int}, v::Int,
	                                  membership::Vector{Int})
		"""
		Args:
			adj::SparseMatrixCSC{Float64,Int}: adjacency matrix, or its transpose
			v::Int: index of the node
			membership::Vector{Int}: community label per node
		Returns:
			Float64: weight stored in column v on rows in v's community, v itself excluded
		Notes:
			One stored column is one direction. For a directed graph the caller adds
			the same quantity from the transpose; for an undirected graph the matrix
			is symmetric and one column is the whole neighbourhood.
		"""

		#	Adjacency Internals
			rows = rowvals(adj)
			vals = nonzeros(adj)
			c_v  = membership[v]

		#	Accumulate Over the Stored Column
			total = 0.0
			@inbounds for nz in nzrange(adj, v)
				u = rows[nz]
				if u != v && membership[u] == c_v
					total += vals[nz]
				end
			end

		#	Assembling Result
			return total
	end

#	Helper Function for _refine_partition: Bin a Node's Edge Weights by Sub-Community
	function _bin_weights_by_subcommunity!(work::Vector{Float64}, touched::Vector{Int},
	                                       adj::SparseMatrixCSC{Float64,Int}, v::Int,
	                                       membership::Vector{Int}, refined::Vector{Int})
		"""
		Args:
			work::Vector{Float64}: work vector indexed by sub-community label; modified in place
			touched::Vector{Int}: labels that received weight; appended to in place
			adj::SparseMatrixCSC{Float64,Int}: adjacency matrix, or its transpose
			v::Int: index of the node
			membership::Vector{Int}: community label per node
			refined::Vector{Int}: sub-community label per node
		Returns:
			Nothing
		Notes:
			Only neighbours in v's own community are counted, because refinement
			never merges across a community boundary. Self-loops are skipped.

			A label is appended to touched the first time it receives weight, so a
			second call on the transpose adds to the same entries without
			duplicating labels. The caller zeroes the touched entries afterwards.
		"""

		#	Adjacency Internals
			rows = rowvals(adj)
			vals = nonzeros(adj)
			c_v  = membership[v]

		#	Walk the Stored Column
			@inbounds for nz in nzrange(adj, v)
				u = rows[nz]
				if u == v || membership[u] != c_v
					continue
				end
				r_u = refined[u]
				if work[r_u] == 0.0
					push!(touched, r_u)
				end
				work[r_u] += vals[nz]
			end

		#	Early return
			return nothing
	end

#	Helper Function for _refine_partition: Choose the Sub-Community a Node Merges Into
	function _sample_refinement_target(rng::AbstractRNG, candidates::Vector{Int},
	                                   increments::Vector{Float64}, randomness::Float64)
		"""
		Args:
			rng::AbstractRNG: random number generator
			candidates::Vector{Int}: admissible sub-community labels
			increments::Vector{Float64}: quality increment of merging into each, all ≥ 0
			randomness::Float64: θ, the temperature of the choice
		Returns:
			Int: the chosen label
		Notes:
			A candidate is chosen with probability proportional to
			exp(increment / θ), as in Traag, Waltman and van Eck (2019). The largest
			increment is subtracted before exponentiating, which leaves the
			probabilities unchanged and keeps exp from overflowing on the heavy
			edges of a contracted graph.
		"""

		#	Early return
			if length(candidates) == 1
				return candidates[1]
			end

		#	Weights Relative to the Best Candidate
			top     = maximum(increments)
			weights = Vector{Float64}(undef, length(increments))
			total   = 0.0
			best    = 1
			@inbounds for ix in eachindex(increments)
				weights[ix] = exp((increments[ix] - top) / randomness)
				total += weights[ix]
				if increments[ix] > increments[best]
					best = ix
				end
			end

		#	Draw
			draw    = rand(rng) * total
			running = 0.0
			@inbounds for ix in eachindex(weights)
				running += weights[ix]
				if draw < running
					return candidates[ix]
				end
			end

		#	Assembling Result
			return candidates[best]
	end

#	Leiden Community Helper Function: Refine Communities Into Well-Connected Sub-Communities
	function _refine_partition(adj::SparseMatrixCSC{Float64,Int},
	                           membership::Vector{Int},
	                           resolution::Float64;
	                           directed::Bool = false,
	                           rng::AbstractRNG = Random.default_rng(),
	                           randomness::Float64 = 0.01)
		"""
		Args:
			adj::SparseMatrixCSC{Float64,Int}: adjacency matrix at the current level
			membership::Vector{Int}: community label per node, in 1..C
			resolution::Float64: resolution parameter γ
			directed::Bool: graph type for modularity (default = false)
			rng::AbstractRNG: random number generator (default = global default RNG)
			randomness::Float64: θ of the merge choice (default = 0.01)
		Returns:
			Vector{Int}: sub-community label per node, in 1..R
		Notes:
			The refinement phase of Traag, Waltman and van Eck (2019). Every node
			starts alone. Nodes are visited once in random order, and a node that
			is still alone and is well connected to its community may merge into a
			well-connected sub-community of the same community, chosen at random
			among those that do not lower modularity. Staying alone is always among
			the choices.

			A node set S in community C is well connected when the edge weight
			between S and the rest of C is at least γ times the weight the null
			model expects between them (_refinement_penalty).

			The result nests in membership: no sub-community crosses a community
			boundary. A node merges only into a sub-community it shares an edge
			with, so every sub-community is connected.

			Quality increments are in edge-weight units, as in the reference
			implementation, so θ = 0.01 makes the choice close to greedy.
		"""

		#	Validation
			n = size(adj, 1)
			@assert size(adj, 2) == n "_refine_partition: adj must be square"
			@assert length(membership) == n "_refine_partition: membership length must match adj"
			if !(randomness > 0.0)
				throw(ArgumentError("_refine_partition: randomness must be > 0"))
			end

		#	Degrees and Totals
			total_weight = sum(adj)
			k_out = vec(sum(adj, dims = 2))
			k_in  = directed ? vec(sum(adj, dims = 1)) : k_out
			denom = directed ? total_weight : 2.0 * total_weight

		#	Early return
			if n == 0 || total_weight == 0.0
				return collect(1:n)
			end

		#	Transpose for the Second Direction
			adj_t = directed ? copy(transpose(adj)) : adj

		#	Community Degree Totals
			C = maximum(membership)
			K_out = zeros(Float64, C)
			K_in  = zeros(Float64, C)
			@inbounds for v in 1:n
				K_out[membership[v]] += k_out[v]
				K_in[membership[v]]  += k_in[v]
			end

		#	Every Node Starts Alone
			refined  = collect(1:n)
			sub_out  = copy(k_out)
			sub_in   = copy(k_in)
			sub_size = ones(Int, n)

		#	Weight From Each Sub-Community to the Rest of Its Community
			external = zeros(Float64, n)
			@inbounds for v in 1:n
				external[v] = _weight_within_community(adj, v, membership)
				if directed
					external[v] += _weight_within_community(adj_t, v, membership)
				end
			end

		#	Pre-Allocate Work Vectors
			work       = zeros(Float64, n)
			touched    = Int[]
			candidates = Int[]
			increments = Float64[]

		#	Iterating Over Nodes in Random Order
			for v in randperm(rng, n)
				c   = membership[v]
				r_v = refined[v]

				#	Only a Node Still Alone May Merge
					if sub_size[r_v] != 1
						continue
					end

				#	Only a Well-Connected Node May Merge
					bound_v = _refinement_penalty(k_out[v], k_in[v],
					                              K_out[c] - k_out[v], K_in[c] - k_in[v],
					                              resolution, denom)
					if external[v] < bound_v
						continue
					end

				#	Weight From the Node to Each Sub-Community of Its Community
					empty!(touched)
					_bin_weights_by_subcommunity!(work, touched, adj, v, membership, refined)
					if directed
						_bin_weights_by_subcommunity!(work, touched, adj_t, v, membership, refined)
					end

				#	Staying Alone Is Always a Candidate
					empty!(candidates)
					empty!(increments)
					push!(candidates, r_v)
					push!(increments, 0.0)

				#	Admissible Sub-Communities
					@inbounds for t in touched
						#	The Sub-Community Must Be Well Connected
							bound_t = _refinement_penalty(sub_out[t], sub_in[t],
							                              K_out[c] - sub_out[t], K_in[c] - sub_in[t],
							                              resolution, denom)
							if external[t] < bound_t
								continue
							end

						#	The Merge Must Not Lower Modularity
							increment = work[t] - _refinement_penalty(k_out[v], k_in[v],
							                                          sub_out[t], sub_in[t],
							                                          resolution, denom)
							if increment >= 0.0
								push!(candidates, t)
								push!(increments, increment)
							end
					end

				#	Choose and Merge
					target = _sample_refinement_target(rng, candidates, increments, randomness)
					if target != r_v
						sub_out[target]  += k_out[v]
						sub_in[target]   += k_in[v]
						sub_size[target] += 1
						sub_size[r_v]     = 0
						external[target] += external[v] - 2.0 * work[target]
						refined[v]        = target
					end

				#	Reset Touched Entries in Work Vector
					@inbounds for t in touched
						work[t] = 0.0
					end
			end

		#	Compact Labels to 1..R
			compacted, _ = _remap_membership(refined)

		#	Assembling Result
			return compacted
	end

#	Leiden Community Helper Function: Single Leiden Run
	function _leiden_single_run_preprocessed(adj::SparseMatrixCSC,
											resolution::Float64,
											n_iterations::Int;
											directed::Bool = false,
											rng::AbstractRNG = Random.default_rng(),
											randomness::Float64 = 0.01,
											show_iteration_progress::Bool = false,
											run_description::String = "")
		"""
		Args:
			adj::SparseMatrixCSC: preprocessed adjacency matrix
			resolution::Float64: resolution parameter γ
			n_iterations::Int: maximum iterations per run
			directed::Bool: graph type for modularity (default = false)
			rng::AbstractRNG: random number generator (default = global default RNG)
			randomness::Float64: θ of the refinement phase (default = 0.01)
			show_iteration_progress::Bool: show per-iteration progress (default = false)
			run_description::String: description for progress bar (e.g., "Run 1/5")
		Returns:
			NamedTuple: (membership, modularity, n_communities)
		Notes:
			Assumes adj is already preprocessed (symmetric for undirected, directed
			otherwise) and weighted-typed.

			Each iteration is one level of the Leiden algorithm (Traag, Waltman and
			van Eck 2019): local moves, a connectivity split, refinement, and
			contraction. The graph is contracted on the REFINED partition, and the
			contracted graph starts from the unrefined communities rather than from
			singletons. That is what lets a later level move part of a community
			elsewhere, which a Louvain-style contraction cannot do.

			Phase 1 uses delta_modularity_best! for O(d_i) move evaluation per node
			rather than O(nnz) full modularity recomputation. Per-node and per-
			community degree vectors (k, K) are maintained incrementally as moves
			are accepted. It makes one pass over the nodes per level. A level on
			which nodes moved but refinement merged nothing is contracted onto
			itself, so the next iteration is a further pass on the same graph.

			The local moves consider only neighbouring communities, never an empty
			one, so a community can be left disconnected. _refine_connectivity!
			splits such a community before refinement. The run stops when every
			community is a single node of the current graph, or when a level
			neither moves a node nor merges one, or at n_iterations.

			RNG is passed in explicitly to support multi-threaded multi-start runs
			without touching the global RNG. Callers wanting reproducibility should
			construct an Xoshiro(seed) or MersenneTwister(seed) and pass it in.
		"""

		#	Store Original Matrix
			@assert issparse(adj) "_leiden_single_run_preprocessed: adj must be SparseMatrixCSC"
			adj_original = adj

		#	Track Original Node Mapping
			n_original = size(adj, 1)
			orig_to_curr = collect(1:n_original)

		#	Initialize Partition
			membership = collect(1:size(adj, 1))
			iteration = 0

		#	Optional Iteration Progress Bar
			iter_prog = nothing
			if show_iteration_progress
				desc = isempty(run_description) ? "Iterations" : "$run_description - Iterations"
				iter_prog = Progress(n_iterations, desc = desc, enabled = true)
			end

		#	Main Leiden Loop
			while iteration < n_iterations
				iteration += 1
				moved = false

				if show_iteration_progress && iter_prog !== nothing
					next!(iter_prog)
				end

				#	Compute Degrees and Totals for Current Level
					n = size(adj, 1)
					if directed
						k_out_vec = vec(sum(adj, dims = 2))
						k_in_vec  = vec(sum(adj, dims = 1))
						m_total   = sum(adj)
						two_m     = 2.0 * m_total
					else
						k_vec     = vec(sum(adj, dims = 2))
						two_m     = sum(adj)
						m_total   = two_m / 2.0
					end

				#	Compute Initial Community-Degree Vectors
					C_max = n
					if directed
						K_in_vec  = zeros(Float64, C_max)
						K_out_vec = zeros(Float64, C_max)
						@inbounds for i in 1:n
							c = membership[i]
							K_in_vec[c]  += k_in_vec[i]
							K_out_vec[c] += k_out_vec[i]
						end
					else
						K_vec = zeros(Float64, C_max)
						@inbounds for i in 1:n
							K_vec[membership[i]] += k_vec[i]
						end
					end

				#	Pre-Allocate Work Vectors for Delta Modularity
					if directed
						work_in  = zeros(Float64, C_max)
						work_out = zeros(Float64, C_max)
					else
						work     = zeros(Float64, C_max)
					end

				#	Phase 1: Local Moves via Delta Modularity
					node_order = randperm(rng, n)
					for node in node_order
						c_old = membership[node]

						#	Evaluate Best Move
							if directed
								best_c, best_ΔQ = delta_modularity_directed_best!(
									adj, node, c_old, membership,
									k_in_vec, k_out_vec,
									K_in_vec, K_out_vec, m_total,
									work_in, work_out;
									γ = resolution
								)
							else
								best_c, best_ΔQ = delta_modularity_undirected_best!(
									adj, node, c_old, membership,
									k_vec, K_vec, two_m,
									work;
									γ = resolution
								)
							end

						#	Apply Move If It Improves Modularity
							if best_c != c_old && best_ΔQ > 0.0
								if directed
									K_in_vec[c_old]   -= k_in_vec[node]
									K_out_vec[c_old]  -= k_out_vec[node]
									K_in_vec[best_c]  += k_in_vec[node]
									K_out_vec[best_c] += k_out_vec[node]
								else
									K_vec[c_old]   -= k_vec[node]
									K_vec[best_c]  += k_vec[node]
								end
								membership[node] = best_c
								moved = true
							end
					end

				#	Phase 2: Split Disconnected Communities
					_refine_connectivity!(adj, membership; directed = directed)
					membership, n_communities = _remap_membership(membership)

				#	Stop When Every Community Is a Single Node
					if n_communities == n
						break
					end

				#	Phase 3: Refinement Into Well-Connected Sub-Communities
					refined = _refine_partition(adj, membership, resolution;
												directed   = directed,
												rng        = rng,
												randomness = randomness)
					n_refined = maximum(refined)

				#	Stop When Nothing Moved and Nothing Merged
					if !moved && n_refined == n
						break
					end

				#	Carry Each Sub-Community's Community to the Contracted Graph
					next_membership = zeros(Int, n_refined)
					@inbounds for v in 1:n
						next_membership[refined[v]] = membership[v]
					end

				#	Update the Original-Node Mapping
					@inbounds for i in 1:n_original
						orig_to_curr[i] = refined[orig_to_curr[i]]
					end

				#	Phase 4: Graph Contraction on the Refined Partition
					adj = _contract_by_membership(adj, refined;
												  directed = directed,
												  weighted = true)
					membership = next_membership
			end

		#	Complete Iteration Progress If Early Termination
			if show_iteration_progress && iter_prog !== nothing && iteration < n_iterations
				finish!(iter_prog)
			end

		#	Map Back to Original Nodes
			final_membership = [membership[orig_to_curr[i]] for i in 1:n_original]
			Q_final = calculate_modularity(adj_original, final_membership;
										  weighted = true,
										  directed = directed,
										  γ = resolution)

		#	Return Community Solution
			return (
				membership    = final_membership,
				modularity    = Q_final,
				n_communities = length(unique(final_membership))
			)
	end

#	Leiden Community Detection Main Interface
	function leiden_community_detection(edges::DataFrame;
									   nodes::Union{Nothing,DataFrame,AbstractVector{<:AbstractString}}=nothing,
									   n_iterations::Int=10,
									   n_runs::Int=5,
									   resolution::Float64=1.0,
									   weighted::Bool=true,
									   directed::Bool=true,
									   seed::Union{Nothing,Int}=nothing,
									   parallel_runs::Bool=true,
									   test_flag::Bool=false,
									   show_progress::Bool=true,
									   show_iteration_progress::Bool=false)
		"""
		Args:
			edges::DataFrame: edge list with :src, :dst, optional :weight
			nodes::Union{Nothing,DataFrame,Vector}: node universe (optional)
			n_iterations::Int: max iterations per Leiden run (default = 10)
			n_runs::Int: number of multi-start runs (default = 5)
			resolution::Float64: γ resolution parameter (default = 1.0)
			weighted::Bool: treat graph as weighted (default = true)
			directed::Bool: treat graph as directed (default = true)
			seed::Union{Nothing,Int}: base RNG seed (each run uses seed + run - 1)
			parallel_runs::Bool: parallelize n_runs via Threads.@threads (default = true).
			                    Set false when called from an outer threaded context (e.g., CHAMP).
			test_flag::Bool: print diagnostics (default = false)
			show_progress::Bool: show progress bar for runs (default = true)
			show_iteration_progress::Bool: show detailed iteration progress (default = false)
		Returns:
			NamedTuple: (membership, modularity, n_communities, node_names)
		Notes:
			Enforces four preprocessing cases:
			1) unweighted & undirected: binarize, loops={0,2}, symmetrize via max
			2) unweighted & directed: binarize, loops={0,1}, no symmetrization
			3) weighted & undirected: error if binary, symmetrize via 0.5*(A+A')
			4) weighted & directed: error if binary, no symmetrization

			Multi-start runs are parallelized via Threads.@threads when
			parallel_runs=true. Each run gets its own Xoshiro RNG seeded with
			seed + run - 1 (or run - 1 if seed is nothing), so reproducibility is
			preserved across thread counts as long as the same seed is used.

			When called from an outer threaded context (e.g., champ_community_detection),
			pass parallel_runs=false to avoid oversubscription.
		"""

		#	Build Raw Adjacency Matrix
			adj, node_to_idx, idx_to_node = _graph_to_sparse_matrix(edges;
																	nodes = nodes,
																	weighted = true)
			@assert issparse(adj) "Adjacency must be sparse"
			n = size(adj, 1)
			@assert size(adj, 2) == n "Adjacency must be square"

		#	Handle Empty Graph
			if n == 0
				return (
					membership    = Int[],
					modularity    = 0.0,
					n_communities = 0,
					node_names    = idx_to_node
				)
			end

		#	Preprocess Matrix Based on Graph Type
			A_eff = copy(adj)

			if !weighted && !directed
				#	Case 1: Unweighted Undirected
					if !_is_symmetric(A_eff)
						A_eff = max.(A_eff, A_eff')
					end
					A_eff = _binarize_matrix(A_eff; directed = false)

			elseif !weighted && directed
				#	Case 2: Unweighted Directed
					A_eff = _binarize_matrix(A_eff; directed = true)

			elseif weighted && !directed
				#	Case 3: Weighted Undirected
					if _is_binary_matrix(A_eff; directed = false)
						throw(ArgumentError("weighted=true not allowed on binary matrix (undirected)"))
					end
					if !_is_symmetric(A_eff)
						A_eff = 0.5 .* (A_eff + A_eff')
					end

			else
				#	Case 4: Weighted Directed
					if _is_binary_matrix(A_eff; directed = true)
						throw(ArgumentError("weighted=true not allowed on binary matrix (directed)"))
					end
			end

		#	Debug Output
			if test_flag
				println("DEBUG leiden: n=$n  weighted=$weighted  directed=$directed")
				println("DEBUG leiden: symmetric? ", _is_symmetric(A_eff))
				println("DEBUG leiden: nnz(A_eff)=", nnz(A_eff), "  sum(A_eff)=", sum(A_eff))
				println("DEBUG leiden: threads available = ", Threads.nthreads())
				println("DEBUG leiden: parallel_runs = ", parallel_runs)
			end

		#	Pre-Allocate Per-Run Result Storage
			results = Vector{NamedTuple{(:membership, :modularity, :n_communities),
			                            Tuple{Vector{Int}, Float64, Int}}}(undef, n_runs)

		#	Progress Bar Setup
			graph_type = string(weighted ? "Weighted" : "Unweighted", " ",
							   directed ? "Directed" : "Undirected")
			parallel_tag = parallel_runs ? "$(Threads.nthreads()) threads" : "serial"
			desc = "Leiden ($graph_type, γ=$resolution, $parallel_tag)"

			prog = show_progress ? Progress(n_runs, desc = desc, enabled = true) : nothing
			prog_lock = ReentrantLock()

		#	Multi-Start Leiden Optimization
			if parallel_runs
				Threads.@threads for run in 1:n_runs
					local_seed = seed === nothing ? run - 1 : seed + run - 1
					local_rng  = Xoshiro(local_seed)
					run_desc   = "Run $run/$n_runs"
					results[run] = _leiden_single_run_preprocessed(
						A_eff, resolution, n_iterations;
						directed = directed,
						rng      = local_rng,
						show_iteration_progress = show_iteration_progress,
						run_description = run_desc
					)
					if show_progress
						lock(prog_lock) do
							next!(prog)
						end
					end
				end
			else
				for run in 1:n_runs
					local_seed = seed === nothing ? run - 1 : seed + run - 1
					local_rng  = Xoshiro(local_seed)
					run_desc   = "Run $run/$n_runs"
					results[run] = _leiden_single_run_preprocessed(
						A_eff, resolution, n_iterations;
						directed = directed,
						rng      = local_rng,
						show_iteration_progress = show_iteration_progress,
						run_description = run_desc
					)
					if show_progress
						next!(prog)
					end
				end
			end

		#	Reduce: Find Best Result Across Runs
			best_Q = -Inf
			best_m = Vector{Int}()
			for run in 1:n_runs
				if results[run].modularity > best_Q
					best_Q = results[run].modularity
					best_m = results[run].membership
				end
			end

		#	Handle Isolates if Node Universe Provided
			if nodes !== nothing && length(best_m) < size(idx_to_node, 1)
				full_membership = zeros(Int, length(idx_to_node))
				next_comm = maximum(best_m) + 1

				for i in 1:length(idx_to_node)
					if i ≤ length(best_m)
						full_membership[i] = best_m[i]
					else
						full_membership[i] = next_comm
						next_comm += 1
					end
				end

				best_m = full_membership
			end

		#	Return Best Solution with Node Names
			return (
				membership    = best_m,
				modularity    = best_Q,
				n_communities = length(unique(best_m)),
				node_names    = idx_to_node
			)
	end
	@doc raw"""
	**Description**
	Detects communities using the Leiden algorithm with guaranteed well-connected
	communities through local moves, refinement, and multilevel optimization.
	Supports directed and undirected graphs with optional weights, with multi-
	start optimization parallelized across CPU threads.

	**Usage**
	`leiden_community_detection(edges; nodes=nothing, resolution=1.0, n_iterations=10, n_runs=5, weighted=true, directed=true, seed=nothing, test_flag=false, show_progress=true, show_iteration_progress=false)`

	**Arguments**
	- `edges::DataFrame`: Edge list with `:src` and `:dst` columns, optionally `:weight`.
	- `nodes::Union{Nothing,DataFrame,Vector}`: Node universe (includes isolates if provided).
	  - `Nothing`: Infer from edges (default, excludes isolates).
	  - `DataFrame`: Must have `:id` and `:label` columns.
	  - `Vector`: Node IDs as strings.
	- `resolution::Float64`: Resolution parameter γ (default `1.0`).
	  - γ < 1.0: Larger communities.
	  - γ = 1.0: Standard modularity.
	  - γ > 1.0: Smaller communities.
	- `n_iterations::Int`: Maximum iterations per run (default `10`).
	- `n_runs::Int`: Independent multi-start runs to perform (default `5`). Parallelized across threads.
	- `weighted::Bool`: Use edge weights if present (default `true`).
	- `directed::Bool`: Treat graph as directed (default `true`).
	- `seed::Union{Int,Nothing}`: Base random seed. Run `r` uses seed `seed + r - 1`. If `nothing`, seeds use `r - 1`.
	- `test_flag::Bool`: Print diagnostic output (default `false`).
	- `show_progress::Bool`: Show overall run-level progress bar (default `true`).
	- `show_iteration_progress::Bool`: Show per-iteration progress within each run (default `false`).

	**Details**
	Four-phase optimization per iteration:
	1. **Local Moves**: Greedy node moves to neighboring communities, accelerated via delta-modularity (O(degree) per move evaluation).
	2. **Connectivity**: Splits any community the moves left disconnected (weak connectivity for directed graphs).
	3. **Refinement**: Within each community, nodes merge into well-connected sub-communities, chosen at random among the merges that do not lower modularity (randomness θ = 0.01).
	4. **Contraction**: The graph is contracted on the refined sub-communities, and the contracted graph starts from the unrefined communities. Directionality and weights are preserved.

	Optimizes modularity based on graph type:
	- **Undirected**: `Q = (1/2m) Σ[A_ij - γ(k_i · k_j)/(2m)] δ(c_i, c_j)`
	- **Directed**: `Q = (1/m) Σ[A_ij - γ(k_i^out · k_j^in)/m] δ(c_i, c_j)`

	**Threading**
	Multi-start runs are parallelized using `Threads.@threads`. To control the number of threads, launch Julia with `julia --threads N` (or `--threads auto`) or set the `JULIA_NUM_THREADS` environment variable. Each run receives its own `Xoshiro` RNG, so reproducibility is preserved across different thread counts as long as the same `seed` is used.

	**Value**
	`NamedTuple` containing:
	- `membership::Vector{Int}`: Community assignments (1-based).
	- `modularity::Float64`: Best modularity score achieved across all runs.
	- `n_communities::Int`: Number of communities in the best solution.
	- `node_names::Vector`: Original node identifiers in adjacency-matrix order.

	**Examples**

	```julia
			#	Undirected weighted (default arguments)
				result = leiden_community_detection(edges)

			#	Directed weighted with node universe and isolates
				result = leiden_community_detection(edges;
												nodes = node_df,
												resolution = 0.8,
												n_runs = 10,
												seed = 42)

			#	Multiple runs for robustness (parallelized)
				result = leiden_community_detection(edges;
												n_runs = 20)
	```

	**References**
	Traag VA, Waltman L, van Eck NJ (2019) "From Louvain to Leiden: guaranteeing well-connected communities." Scientific Reports 9(1):5233.
	""" leiden_community_detection

###############
#   EXPORTS   #
###############

#	Leiden Community Detection
	export calculate_modularity,
		   leiden_community_detection
