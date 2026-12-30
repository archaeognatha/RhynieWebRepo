# ============================================================
# metric_functions.jl
# Functions used by web_metrics.jl. Nothing here runs on its own.
#   1. Closeness
#   2. Tracing resource pathways to basal nodes (green fraction, habitat coupling)
#   3. Basal node report
#   4. Trophic loops
#   5. Max chain length
#   6. Modularity
#   7. Guild metrics
# ============================================================

using DataFrames, Graphs, LinearAlgebra, Random, Statistics

# ============================================================
# 1. Closeness
# ============================================================

# Harmonic closeness (Marchiori & Latora 2000; Boldi & Vigna 2014): mean of 1/d to all
# other nodes, unreachable nodes contributing 0. Bounded 0-1; works for disconnected webs.
function closeness(dists, self, S, INF)
    sum(1 / d for (k, d) in enumerate(dists) if k != self && d < INF; init = 0.0) / (S - 1)
end

# ============================================================
# 2. Tracing resource pathways to basal nodes
# ============================================================

# Function to calculate the proportion of a node's resource pathways that trace back to 
# basal nodes with a given weight. Equivalent to the expected weight reached 
# by a walk down resource links, choosing uniformly among a node's resources
# at each step. Weights on non-basal nodes are currently ignored
# Returns (propagated, direct); direct is the one-step version, NaN for basal nodes.
function basal_derived_fraction(A::AbstractMatrix, basal_weight::AbstractVector{<:Real})
    S     = size(A, 1)
    k     = vec(sum(A, dims = 2))      # number of resources per node
    cons  = findall(>(0), k)
    basal = findall(==(0), k)

    g = zeros(Float64, S)
    direct = fill(NaN, S)
    g[basal] .= basal_weight[basal]
    isempty(cons) && return g, direct

    W = A[cons, :] ./ k[cons]          # row-normalised consumer rows
    b = W[:, basal] * g[basal]         # one-step share drawn from weighted basal nodes
    direct[cons] = b
    try
        g[cons] = (I - W[:, cons]) \ b
    catch err
        err isa SingularException || rethrow()
        @warn "basal_derived_fraction: no path from some consumer to a basal node"
        return fill(NaN, S), direct
    end
    return g, direct
end

# ============================================================
# 3. Basal node report
# ============================================================

# Basal node report to flag miscoded basal species/detritus
# Lists unique basal node compositions (avoids repeating across replicates)
# Splits lumped trophospecies on ';'
function report_basal(SLN_ID, guilds, is_basal, is_detritus, seen)
    new_rows = Tuple{String, Bool}[]
    for i in findall(is_basal)
        parts = [(String(p), is_detritus[i]) for p in split(guilds[i], ';')]
        any(p -> !(p in seen), parts) || continue
        union!(seen, parts)
        push!(new_rows, (guilds[i], is_detritus[i]))
    end
    isempty(new_rows) && return
    println("   BASAL REPORT ($SLN_ID) — basal guilds not seen before:")
    for (g, det) in sort(new_rows)
        println("      ", det ? "detritus  " : "producer  ", g)
    end
end

# ============================================================
# 4. Trophic loops
# ============================================================

"""
    nodes_in_loops(A::AbstractMatrix{<:Integer})

Return a boolean vector indicating which nodes are part of at least one
directed simple cycle in the adjacency matrix `A`.
Self-loops (A[i,i] = 1) are ignored.
"""
function nodes_in_loops(A::AbstractMatrix{<:Integer})
    n = size(A, 1)
    @assert size(A, 1) == size(A, 2) "Adjacency matrix must be square"

    # Remove self-loops (cannibalism)
    B = transpose(copy(A))
    for i in 1:n
        B[i,i] = 0
    end

    # Create directed graph
    G = DiGraph(B)

    # Find strongly connected components
    comps = strongly_connected_components(G)

    # Nodes in SCCs of size ≥ 2 are guaranteed to be in at least one cycle
    node_on_cycle = falses(n)
    for comp in comps
        if length(comp) > 1
            node_on_cycle[comp] .= true
        end
    end

    return node_on_cycle
end

# ============================================================
# 5. Max chain length
# ============================================================

# Longest food chain in a web, counted in links (plant -> herbivore = 1).
# A chain runs from any species down to a basal node. Cannibalism is ignored.
# Trophic loops (A eats B eats A) would let a chain wander around the loop, so links
# between species in the same loop only count if they lead down to a lower trophic
# position (ntp). In webs without loops, no links are left out.
function max_chain_length(A, ntp)
    S       = size(A, 1)
    in_loop = zeros(Int, S)      # which loop group each species is in (species not in a loop are alone in theirs)
    groups  = strongly_connected_components(SimpleDiGraph(A))
    for (n, group) in enumerate(groups); in_loop[group] .= n; end

    # links a chain can follow, from consumer i to resource j
    g = SimpleDiGraph(S)
    for i in 1:S, j in findall(!=(0), A[i, :])
        (in_loop[i] != in_loop[j] || ntp[j] < ntp[i] - 1e-9) && add_edge!(g, i, j)
    end

    # work up from the bottom: a species' longest chain is 1 link more than its best resource's
    longest = fill(-Inf, S)      # -Inf = no route down to a basal node
    for i in reverse(topological_sort(g))
        resources  = outneighbors(g, i)
        longest[i] = all(==(0), A[i, :]) ? 0.0 : maximum(1 .+ longest[resources]; init = -Inf)
    end
    return maximum(longest)
end

const MAX_LOOP = 10   # largest loop group (no. of species) for which max_chain_simple_length is calculated

# Standard version of max chain length, as a check on max_chain_length: the longest chain
# that visits no species twice ("simple food chain", Cohen 1991; Williams & Martinez 2000).
# Unlike max_chain_length, chains can go around loops, so it is always at least as long.
# Works up from the bottom of the web one loop group at a time; only routes inside a
# group need an exhaustive search. Returns NaN if a group has more than max_loop species:
# the search gets very slow, and the longest chain is mostly a tour around the loop.
function max_chain_simple_length(A, max_loop = MAX_LOOP)
    S = size(A, 1)
    prey     = [[j for j in findall(!=(0), A[i, :]) if j != i] for i in 1:S]   # cannibalism ignored
    g        = SimpleDiGraph(S); for i in 1:S, j in prey[i]; add_edge!(g, i, j); end
    groups = strongly_connected_components(g)
    maximum(length, groups) > max_loop && return NaN
    order    = reverse(topological_sort(condensation(g, groups)))            # basal end first

    best = fill(-Inf, S)     # longest chain from each species down to a basal node
    for group in groups[order]
        # leave[v]: longest chain if v is the last species visited inside this group
        leave = Dict(v => (all(==(0), A[v, :]) ? 0.0 :
                     maximum(1 + best[w] for w in prey[v] if !(w in group); init = -Inf)) for v in group)
        top = maximum(values(leave))
        visited = Set{Int}()
        function search(v, len, longest)       # len = links used so far inside the group
            longest = max(longest, len + leave[v])
            len + (length(group) - length(visited) - 1) + top <= longest && return longest   # can't do better
            push!(visited, v)
            for w in prey[v]
                (w in group && !(w in visited)) && (longest = search(w, len + 1, longest))
            end
            delete!(visited, v)
            return longest
        end
        for u in group; best[u] = search(u, 0, -Inf); end
    end
    return maximum(best)
end

# ============================================================
# 6. Modularity
# ============================================================

# All of these work on Au: the undirected true/false adjacency matrix, no self-loops
const N_RESTARTS  = 100   # Louvain runs per web; best Q kept
const N_RESTARTS_NULL = 20   # Louvain runs per random web
const N_TOP       = 10    # top runs compared for partition stability
const MIN_LINKS_Q = 20    # below this many undirected links, Q is NaN: none of the 13 comparative
                          # webs under 20 links had a Q distinguishable from random webs
const Z_HUB, PC_CONN = 2.5, 0.625   # role thresholds (Kortsch et al. 2015)

# Newman–Girvan Q of a partition
function modularity_Q(Au, memb)
    k  = vec(sum(Au, dims = 2)); m2 = sum(k) # k is each species' degree; m2 is twice the total number of links
    m2 == 0 && return NaN
    sum(sum(Au[idx, idx]) / m2 - (sum(k[idx]) / m2)^2 # fraction of all link endpoints inside module vs. null expectation (random placement). higher Q means more links are restricted to modules than chance predicts
        for idx in (findall(==(c), memb) for c in unique(memb)))
end

# One Louvain run (Blondel et al. 2008). Returns community labels 1..K per node.
# Aggregated graphs keep internal links on the diagonal (counted twice), so
# row sums stay equal to node degrees at every level.
function louvain(Au, rng)
    W    = Float64.(Au)
    memb = collect(1:size(W, 1))               # original node -> current-level node
    while true
        n = size(W, 1)
        k = vec(sum(W, dims = 2)); m2 = sum(k)
        m2 == 0 && return memb
        comm = collect(1:n); tot = copy(k)     # community of each node; community degree totals
        moved_any = false; improved = true
        while improved                         # phase 1: local moves until none improve Q
            improved = false
            for i in shuffle(rng, 1:n)
                ci = comm[i]; tot[ci] -= k[i]  # take i out of its community
                links = Dict{Int, Float64}()   # weight from i to each neighbouring community
                for j in 1:n
                    (j != i && W[i, j] > 0) || continue
                    links[comm[j]] = get(links, comm[j], 0.0) + W[i, j]
                end
                best_c = ci; best_gain = get(links, ci, 0.0) - tot[ci] * k[i] / m2
                for (c, kic) in links
                    gain = kic - tot[c] * k[i] / m2
                    gain > best_gain + 1e-12 && ((best_c, best_gain) = (c, gain))
                end
                tot[best_c] += k[i]
                if best_c != ci
                    comm[i] = best_c; improved = moved_any = true
                end
            end
        end
        moved_any || return memb
        labels = unique(comm)                  # phase 2: communities become nodes
        relab  = Dict(c => a for (a, c) in enumerate(labels))
        comm   = [relab[c] for c in comm]
        P = zeros(n, length(labels)); for i in 1:n; P[i, comm[i]] = 1.0; end
        W    = P' * W * P
        memb = comm[memb]
    end
end

# Normalized mutual information between two labelings (Danon et al. 2005).
# 1 = identical up to relabeling, 0 = independent.
function nmi(a::AbstractVector, b::AbstractVector)
    n = length(a)
    ca = Dict{eltype(a), Int}(); cb = Dict{eltype(b), Int}(); cab = Dict{Tuple{eltype(a), eltype(b)}, Int}()
    for (x, y) in zip(a, b)
        ca[x] = get(ca, x, 0) + 1; cb[y] = get(cb, y, 0) + 1
        cab[(x, y)] = get(cab, (x, y), 0) + 1
    end
    H(c) = -sum(v / n * log(v / n) for v in values(c))
    Ha, Hb = H(ca), H(cb)
    Ha + Hb == 0 && return 1.0                 # both a single group
    I_ab = sum(v / n * log(v * n / (ca[x] * cb[y])) for ((x, y), v) in cab)
    2 * I_ab / (Ha + Hb)
end

# Best of N_RESTARTS Louvain runs. Stability = mean pairwise NMI among the
# N_TOP highest-Q runs (near 1: the partition is robust; low: many near-equal partitions).
function best_partition(Au, rng, n_restarts = N_RESTARTS)
    runs  = [louvain(Au, rng) for _ in 1:n_restarts]
    Qs    = [modularity_Q(Au, r) for r in runs]
    top   = runs[sortperm(Qs, rev = true)[1:min(N_TOP, end)]]
    pairs = [nmi(top[a], top[b]) for a in eachindex(top) for b in a+1:length(top)]
    return top[1], maximum(Qs), isempty(pairs) ? NaN : mean(pairs)
end

# Guimerà & Amaral (2005) functional roles relative to a partition:
# z  = within-module degree, standardized within the node's module
# PC = participation coefficient, 1 - sum_c (k_ic / k_i)^2 (0 = all links in own module)
function module_roles(Au, memb)
    S = length(memb); k = vec(sum(Au, dims = 2))
    kin = [count(j -> Au[i, j] && memb[j] == memb[i], 1:S) for i in 1:S]
    z = zeros(S); PC = zeros(S)
    for c in unique(memb)
        idx = findall(==(c), memb); sd = std(kin[idx])   # NaN for singleton modules
        sd > 0 && (z[idx] = (kin[idx] .- mean(kin[idx])) ./ sd)
    end
    for i in 1:S
        k[i] == 0 && continue
        kic = Dict{Int, Int}()
        for j in findall(Au[i, :]); kic[memb[j]] = get(kic, memb[j], 0) + 1; end
        PC[i] = 1 - sum((v / k[i])^2 for v in values(kic))
    end
    return z, PC
end

module_role(z, pc) = z >= Z_HUB ? (pc >= PC_CONN ? "network_connector" : "module_hub") :
                                  (pc >= PC_CONN ? "connector"         : "peripheral")

# Degree-preserving null web via random edge swaps (10 swaps per link)
function rewire(Au, rng; n_swaps = 10)
    A = copy(Au); S = size(A, 1)
    E = [(i, j) for i in 1:S for j in i+1:S if A[i, j]]
    for _ in 1:n_swaps * length(E)
        e1, e2 = rand(rng, eachindex(E)), rand(rng, eachindex(E))
        (a, b), (c, d) = E[e1], E[e2]
        rand(rng, Bool) && ((c, d) = (d, c))
        (a == d || c == b || A[a, d] || A[c, b]) && continue
        A[a, b] = A[b, a] = A[c, d] = A[d, c] = false
        A[a, d] = A[d, a] = A[c, b] = A[b, c] = true
        E[e1], E[e2] = (a, d), (c, b)
    end
    return A
end

# Excess modularity: observed Q minus the average Q of n_null rewired webs, i.e. how much
# more modular a web is than random webs with the same number of links per species.
# Raw Q isn't comparable across webs, since small or sparse webs score high by chance.
# (Not a z-score: those grow with web size even when the structure is equally strong.)
# Random webs get fewer Louvain runs than the real web to save time.
function excess_Q(Au, Q_obs, n_null, rng)
    Q_obs - mean(best_partition(rewire(Au, rng), rng, N_RESTARTS_NULL)[2] for _ in 1:n_null)
end

# ============================================================
# 7. Guild metrics
# ============================================================

# Chance that two randomly chosen members of a guild are in the same module.
# 1 = guild always together, 0 = every member in a different module.
# NaN for guilds with one node, or if modules weren't calculated for this web.
function module_cohesion(modules)
    n = length(modules)
    (n < 2 || any(ismissing, modules)) && return NaN
    counts = [count(==(c), modules) for c in unique(modules)]   # members per module
    return sum(counts .* (counts .- 1)) / (n * (n - 1))
end

# Module holding the most members of a guild (ties: lowest module number).
# Module numbers are only comparable within one web.
function main_module(modules)
    any(ismissing, modules) && return missing
    labels = sort(unique(modules))
    return labels[argmax([count(==(c), modules) for c in labels])]
end

# Summarize a web's node table (sp_P) by guild. Returns one named row per guild.
# A node spanning guilds ("a;b") counts fully in each, so n_nodes can sum to more than S.
# SDs are NaN for guilds with one node.
function guild_metrics(sp_P, SLN_ID)
    node_guilds = [strip.(split(g, ';')) for g in sp_P.guild]   # guild name(s) of each node
    rows = NamedTuple[]
    for guild in unique(reduce(vcat, node_guilds))
        d = sp_P[[guild in gs for gs in node_guilds], :]        # member nodes
        push!(rows, (; SLN_ID, guild,
            n_nodes         = nrow(d),
            ntp_mean        = mean(d.sp_ntp),
            ntp_max         = maximum(d.sp_ntp),
            ntp_sd          = std(d.sp_ntp),
            green_frac_mean = mean(d.sp_green_frac),    # proportion of resource pathways tracing to living producers
            n_prey_mean     = mean(d.sp_no_prey),       # links down to resources
            n_preds_mean    = mean(d.sp_no_preds),      # links up to consumers
            module_PC_mean  = mean(d.sp_module_PC),     # 0 = links stay in own module, towards 1 = spread across modules
            module_cohesion = module_cohesion(d.sp_module),
            main_module     = main_module(d.sp_module)
        ))
    end
    return rows
end
