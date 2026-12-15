#!/usr/bin/env julia
# ============================================================
# web_metrics.jl
# Adapted from "Analytical approaches to networks, trophic structure, 
#    and ancient food webs" NAPC 2024 food web workshop
# Computes network-level metrics for
#    every SLN in a folder, plus per-node metrics written alongside.
#
# Usage example:
#   julia --project=. scripts/web_metrics.jl --in-dir SLNs/Messel --name Messel
#
# Options:
#   --in-dir DIR    folder holding matrix_*.csv and speciesinfo_*.csv   (required)
#   --name STR      label used in the output filename (default: slnid_stage e.g., rhynie_unlumped_complete_ts)                 
#   --out FILE      metrics table path   (default: <in-dir>/WebMetrics_<name>.csv)
#   --node-dir DIR  per-node output dir  (default: <in-dir>)
#   --maxtime N     chain-search time limit per species, seconds (default: 10)
# ============================================================

using CSV, DataFrames, Graphs, LinearAlgebra, Statistics

# @__DIR__ is the folder holding THIS script, so the includes resolve
# no matter which directory you launch julia from.
include(joinpath(@__DIR__, "loop_finder.jl"))
include(joinpath(@__DIR__, "max_chain_calcs.jl"))

# ------------------------------------------------------------
# Argument parsing
# ------------------------------------------------------------

function opt_val(flag::String, default = nothing)
    i = findfirst(==(flag), ARGS)
    (i === nothing || i == length(ARGS)) ? default : ARGS[i + 1]
end

opt_flag(flag::String) = flag in ARGS

function parse_args()
    in_dir   = opt_val("--in-dir")                       # e.g., SLNs/rhynie_unlumped_complete/ts
    in_dir === nothing && error("--in-dir is required")
    in_dir = rstrip(in_dir, '/')                         # remove any trailing /'s 
    isdir(in_dir)      || error("--in-dir is not a directory: $in_dir")

    stage    = basename(in_dir)                          # "ts"
    dsid     = basename(dirname(in_dir))                 # "rhynie_unlumped_complete"
    name     = opt_val("--name", "$(dsid)_$(stage)")     # optional

    out       = opt_val("--out",      joinpath(in_dir, "WebMetrics_$(name).csv"))
    node_dir = opt_val("--node-dir", in_dir)

    for d in unique([node_dir, dirname(out)])
        (isempty(d) || d == in_dir) && continue          # skips if neither one is explicitly named
        if !isdir(d)
            mkpath(d)
            println("Created output folder: ", d)        # flags user that a folder was created
        end
    end
    
  return (
        in_dir   = in_dir,
        name     = name,
        out      = out,
        node_dir = node_dir,
        maxtime  = parse(Float64, opt_val("--maxtime", "10")),
    )
end

# Closeness = (S-1) / sum of finite distances to all other nodes; 0 if no finite distances.
function closeness(dists, self, S, INF)
    s = sum(d for (k, d) in enumerate(dists) if k != self && d < INF; init = 0)
    s > 0 ? (S - 1) / s : 0.0
end

# Function to calculate share of a node's resource intake that traces back to 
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

# ------------------------------------------------------------
# main
function main(in_dir::AbstractString, name::AbstractString, out::AbstractString,
              node_dir::AbstractString, maxtime::Real)

    # create an empty dataframe to populate with metric values for each web
    SLN_stats_out = DataFrame(SLN_ID = String[], Detritus = Int64[], S = Float64[], interactions = Float64[], L_D = Float64[], C = Float64[],
        Basal = Float64[], Top = Float64[], Carniv = Float64[], Herbiv = Float64[], Herbiv_true = Float64[], ProdFeed = Float64[],
        Animals = Float64[], BasalAnimals = Float64[], AnimHerbiv_true = Float64[], AnimPred = Float64[],
        green_frac_mean = Float64[], green_frac_sd = Float64[],
        green_direct_mean = Float64[], green_direct_sd = Float64[],
        cross_habitat_L = Float64[], aqu_from_terr = Float64[],
        terr_from_aqu = Float64[], terr_with_aqu = Float64[],       
        meanInDegree = Float64[], sdInDegree = Float64[], 
        mean_NTP = Float64[], sd_NTP = Float64[], max_NTP = Float64[], 
        TrOmniv = Float64[], q_inCoherence = Float64[], 
        diameter = Float64[], max_chain_len = Float64[],
        mean_path_len = Float64[], sd_path_len = Float64[],
        loop = Float64[], Modularity = Float64[]
    )
   
    # create an empty dataframe to populate with node-level metric values for each web
    node_out = DataFrame()

    # store the filenames of the matrix files from the specified directory 
    matrix_files = sort(filter(f -> occursin(r"matrix_.*\.csv", f), readdir(in_dir; join=true)))
    info_files = sort(filter(f -> occursin(r"speciesinfo_.*\.csv", f), readdir(in_dir; join=true)))

    n_SLNs = length(matrix_files)

    seen_basal = Set{Tuple{String, Bool}}()

    #### the main loop begins below ####
    for index in 1:n_SLNs
        ### File input ###
        matrix_path = matrix_files[index]
        # Extract the unique web ID (e.g., "messel", "103") from the matrix filename
        ## Assumes filename format: "matrix_WEBID.csv"
        SLN_ID = match(r"matrix_(.*)\.csv", basename(matrix_path)).captures[1]
        # Find the corresponding species info file
        ## We look for "speciesinfo_WEBID.csv" in the info_files list
        expected_info_name = "speciesinfo_$(SLN_ID).csv"
        matching_info = filter(f -> basename(f) == expected_info_name, info_files)
        if isempty(matching_info)
            println("SKIPPING $SLN_ID: Could not find $expected_info_name")
            continue
        end
        info_path = matching_info[1]
        println("Processing $SLN_ID...")
        println("   Matrix: ", basename(matrix_path))
        println("   Info:   ", basename(info_path))

        ## Read the species info and adjacency matrix files.
        sp_P = CSV.read(info_path, DataFrame; 
            pool=false, 
            normalizenames=true, 
            ntasks=1,
            stringtype=String
            # quotechar='^' # Add these back if you haven't fixed the quotes in the files yet
        )
        sp_A_df = CSV.read(matrix_path, DataFrame; header = false)
        sp_A = Matrix(sp_A_df)

        if nrow(sp_P) != size(sp_A, 1)
            error("DIMENSION MISMATCH for $SLN_ID: Matrix has $(size(sp_A, 1)) rows, but Species Info has $(nrow(sp_P)) rows.")
        end

        for col in (:animal, :terr, :aqu)
            hasproperty(sp_P, col) && !(nonmissingtype(eltype(sp_P[!, col])) <: Real) &&
                error("$SLN_ID: column $col is not numeric (lumping artifact?)")
        end

        # convert guild column to strings
        sp_P.guild = string.(sp_P.guild)
        
        # add SLN_ID to species info for differentiating networks in node-level datasheet
        sp_P[!, :SLN_ID] .= SLN_ID
        
        #------------------------------------#
        ### Basic stats ###

        ## no. of interactions 
        interactions = sum(sp_A)
        no_species = size(sp_A)[1]
        ## link density
        L_D = interactions/no_species
        ## connectance
        C = interactions/(no_species*(no_species-1))

        #------------------------------------#
        ### Shortest paths (consumer -> resource direction) ###
        # D[i,j] = number of links in the shortest path from i down to j; INF if unreachable.
        # Everything below (long chain, closeness, NTP, diameter) reads from D.
        D   = floyd_warshall_shortest_paths(SimpleDiGraph(sp_A)).dists
        INF = typemax(eltype(D))

        # consumers with no path down to any basal node (breaks basal_derived_fraction)
        basal_idx = findall(==(0), vec(sum(sp_A, dims = 2)))
        stranded  = isempty(basal_idx) ? Int[] :
                    [i for i in 1:no_species if !(i in basal_idx) &&
                                                all(D[i, j] == INF for j in basal_idx)]
        if !isempty(stranded)
            println("   STRANDED ($SLN_ID): $(length(stranded)) consumer(s) with no path to a basal node")
            for i in stranded
                println("      ", sp_P.guild[i], "  (prey: ", sum(sp_A[i, :]), ")")
            end
        end

        #------------------------------------#
        ### Check if no_preds and no_prey columns are missing/empty and fill in if so

        # Make sure sp_no_prey and sp_no_preds columns are mutable and allow missing type
        for colname in [:sp_no_prey, :sp_no_preds]
            if !( colname in names(sp_P) )
                sp_P[!, colname] = Vector{Union{Missing, Int}}(missing, nrow(sp_P))
            elseif !(eltype(sp_P[!, colname]) <: Union{Missing, Int})
                T = nonmissingtype(eltype(sp_P[!, colname]))
                sp_P[!, colname] = Vector{Union{Missing, T}}(sp_P[!, colname])
            end
        end

        # Fill in missing predator/prey counts
        for i in 1:no_species
            if ismissing(sp_P.sp_no_prey[i])
                sp_P.sp_no_prey[i] = sum(sp_A[i, :])  # Row = outgoing links (prey)
            end
            if ismissing(sp_P.sp_no_preds[i])
                sp_P.sp_no_preds[i] = sum(sp_A[:, i])  # Col = incoming links (predators)
            end
        end

        #------------------------------------#
        ### Trophic Composition ###

        ## Basal: fraction of total species (minus detritus) that eat only basal species

        # Identify basal species (no incoming links)
        is_basal = [sum(sp_A[i, j] for j in 1:no_species) == 0 for i in 1:no_species]
        
        # Identify how many of the taxa are detritus and report how many detrital nodes are in the web
        is_detritus   = occursin.("detritus", sp_P.guild)
        detritalnodes = findall(is_detritus)
        Detritus      = length(detritalnodes)

        report_basal(SLN_ID, sp_P.guild, is_basal, is_detritus, seen_basal)

        Basal = (sum(is_basal)-length(detritalnodes))/(no_species-length(detritalnodes))

        ## Top: fraction of total species (minus detritus) with no predators
        is_top = [sum(sp_A'[i, j] for j in 1:no_species) == 0 for i in 1:no_species]

        Top = sum(is_top .& .!is_detritus)/(no_species - Detritus)

        ## fractions of consumer species and animals that eat only basal species, primary producers, and animals
        
        has_animal  = hasproperty(sp_P, :animal)         # check the web has "animal" column
        is_animal   = has_animal ? (coalesce.(sp_P.animal, 0) .== 1) : falses(no_species) # animal nodes
        is_producer = is_basal .& .!is_detritus .& .!is_animal    # primary producers (basal + non-detritus + non-animal)
        BasalAnimals = sum(is_basal .& is_animal)/no_species  # animals with no recorded diet (resolution gap)
        BasalAnimals > 0 && println("**Warning: $SLN_ID contains $(BasalAnimals*no_species) animal node(s) without resources. **")
        
        consumers = 0; herbivores = 0; carnivores = 0; herbivores_true = 0
        anim_herb_true = 0      # animals eating only basal nodes and at least one primary producer
        prod_feeders   = 0      # nodes with at least one living-producer resource
        anim_predators = 0      # animals eating at least one animal node

        for i in 1:no_species
            prey = findall(sp_A[i, :] .== 1)
            isempty(prey) && continue # skip to the species if this one has no prey items
            consumers += 1

            only_prod = all(j -> is_producer[j], prey) # true if all prey are primary producers

            if all(j -> is_basal[j], prey) # if all prey are basal...
                herbivores += 1 # increment herbivores
                only_prod && (herbivores_true += 1) # herbivores_true: all prey are also primary producers 
            end
            all(j -> !is_basal[j], prey) && (carnivores += 1) # carnivores: no prey items are basal 
            any(j -> is_producer[j], prey) && (prod_feeders += 1) # prod_feeders: at least one prey is a primary producers 

            if is_animal[i] # for each animal species...
                all(j -> is_basal[j], prey) && only_prod && (anim_herb_true += 1) # incrememnt animal herbivores w/ at least one producer prey
                any(j -> is_animal[j], prey) && (anim_predators += 1) # increment animals which eat at least one animal
            end
        end

        n_animals = sum(is_animal) # count of animal nodes

        Carniv      = carnivores/consumers # % consumers that feed on exclusively non-basal nodes
        Herbiv      = herbivores/consumers # % consumers that feed on exclusively basal nodes
        Herbiv_true = herbivores_true/consumers # % consumers that feed on exclusively primary producer nodes

        ProdFeed    = prod_feeders/consumers  # % consumers that feed on at least one primary producer node
        Animals     = has_animal ? n_animals/no_species    : NaN   # % of nodes that are animals
        AnimHerbiv_true  = has_animal && n_animals > 0 ? anim_herb_true/n_animals : NaN # % of animal nodes that eat only producers 
        AnimPred  = has_animal && n_animals > 0 ? anim_predators/n_animals : NaN # of animals that eat at least one other animal
        
        #------------------------------------#
        ### Green fraction: share of resource intake derived from living producers
        green_frac, green_direct = BasalAnimals == 0 ?
            basal_derived_fraction(sp_A, Float64.(is_producer)) :
            (fill(NaN, no_species), fill(NaN, no_species))        
        sp_P[!, :sp_green_frac]   = green_frac
        sp_P[!, :sp_green_direct] = green_direct

        cons_idx          = findall(>(0), vec(sum(sp_A, dims = 2)))
        green_frac_mean   = mean(green_frac[cons_idx])
        green_frac_sd     = std(green_frac[cons_idx])
        green_direct_mean = mean(green_direct[cons_idx])
        green_direct_sd   = std(green_direct[cons_idx])

        #------------------------------------#
        ### Habitat connectivity (only for webs with multiple habitat assignments):
        # Quantifies terrestrial nodes with direct or indirect aquatic basal resources, and vice versa
        # This is a minimum estimate for cross-habitat subsidies, as it excludes transfer
        # of detritus between habitats, and for Rhynie interhabitat predation is not included. 
        # Dual-habitat basal nodes are divided evenly half to each habitat.
        has_habitat = hasproperty(sp_P, :terr) && hasproperty(sp_P, :aqu)
        is_terr = has_habitat ? (coalesce.(sp_P.terr, 0) .== 1) : falses(no_species)
        is_aqu  = has_habitat ? (coalesce.(sp_P.aqu,  0) .== 1) : falses(no_species)
        terr_only = is_terr .& .!is_aqu
        aqu_only  = is_aqu  .& .!is_terr

        if has_habitat && any(terr_only) && any(aqu_only)  # only calculate for webs with both terrestrial and aquatic nodes
            # links whose consumer and resource share no habitat
            n_cross = 0
            for i in 1:no_species, j in findall(sp_A[i, :] .== 1)
                ((is_terr[i] && is_terr[j]) || (is_aqu[i] && is_aqu[j])) || (n_cross += 1)
            end
            cross_habitat_L = n_cross/interactions # fraction of cross-habitat links

            aqu_weight = ifelse.(aqu_only, 1.0, ifelse.(is_aqu .& is_terr, 0.5, 0.0))
            aqu_derived, _ = basal_derived_fraction(sp_A, aqu_weight)
            sp_P[!, :sp_aqu_derived] = aqu_derived

            tcons = intersect(cons_idx, findall(terr_only))
            acons = intersect(cons_idx, findall(aqu_only))
            aqu_from_terr = isempty(acons) ? NaN : mean(1 .- aqu_derived[acons]) # mean proportion of resource pathways to aqu. consumers that is terrestrially-derived
            terr_from_aqu = isempty(tcons) ? NaN : mean(aqu_derived[tcons]) # mean proportion of resource pathways to terr. consumers that is aquatically-derived 
            terr_with_aqu = isempty(tcons) ? NaN : mean(aqu_derived[tcons] .> 1e-12) # fraction of terr. consumers with at least one pathway to an aquatic basal resource
        else
            sp_P[!, :sp_aqu_derived] = fill(NaN, no_species)
            cross_habitat_L = aqu_from_terr = terr_from_aqu = terr_with_aqu = NaN
        end

        #------------------------------------#
        ### Mean and st. dev. in-degree (generality), mean # of prey species

        meanInDegree = sum(sp_P.sp_no_prey)/consumers
        sdInDegree = std(sp_P.sp_no_prey[sp_P.sp_no_prey .!= 0])

        #------------------------------------#
        ### Closeness centrality, Chain length, NTP analyses ###

        # store number of guilds for later use
        #   no_guilds = maximum(sp_P.guild_no)
        # add columns to the species dataframe to store the longest chain

        sp_P[!, :sp_long_chain] = [maximum(D[j, k] for k in 1:no_species if k != j && D[j, k] < INF; init = 0)
                           for j in 1:no_species]
        
        ## Closeness Centrality    
        ### OUTBOUND closeness (how accessible resources are to consumers) -- probably more useful
        ## new column in sp_P to record Outbound closeness centrality
        sp_P[!, :sp_out_closeness] = [closeness(D[:, i], i, no_species, INF) for i in 1:no_species]

        ### INBOUND closeness (how connected consumers are to resources)
        ## new column in sp_P to record Inbound closeness centrality
        sp_P[!, :sp_in_closeness]  = [closeness(D[i, :], i, no_species, INF) for i in 1:no_species]

        #calculate ntps
        is_prod = sp_P.sp_no_prey .== 0
        prods   = findall(is_prod)

        sp_P[!, :sp_ntp] = map(1:no_species) do i
            is_prod[i] && return 1.0
            path_length = 0
            no_paths    = 0
            for j in findall(sp_A[i, :] .== 1)          # direct prey of i
                if is_prod[j]
                    no_paths += 1
                else                                     # consumer prey: count paths on to producers
                    for k in prods
                        if D[j, k] < INF
                            path_length += D[j, k]
                            no_paths    += 1
                        end
                    end
                end
            end
            path_length == 0 ? 2.0 : 2.0 + path_length / no_paths
        end

        ## net trophic position (ntp) summary stats
        mean_NTP = mean(sp_P.sp_ntp)
        sd_NTP   = std(sp_P.sp_ntp)
        max_NTP  = maximum(sp_P.sp_ntp)

        ## Trophic Omnivory: fraction of consumer species that eat across trophic levels
        num_integers = count(x -> isfinite(x) && x % 1 == 0, sp_P.sp_ntp)
        trophic_omnivores = no_species - num_integers
        TrOmniv = trophic_omnivores/consumers

        #------------------------------------#
        ## Trophic Coherence ###

        ## incoherence (q) is a metric from Johnson et al. 2014 and is related to TrophOmniv
        ## it is the standard deviation of differences between ntps of predator and prey across for all links in the web

        # make a list of all edges (trophic links) in the SLN
        graph = DiGraph(sp_A)
        links = collect(edges(graph))

        # create an empty vector to store ntp differences for all edges 
        troph_distances = Float64[]

        # Loop through all edges and calculate ntp differences
        # note that the direction of source and destination seems backwards from an energy POV-->in graphs the standard direction is from the predator to the prey
        for e in edges(graph)
            i = src(e) # consumer sp ID
            j = dst(e) # resource sp ID
            ntp_i = sp_P[i, :sp_ntp]
            ntp_j = sp_P[j, :sp_ntp]
            push!(troph_distances, ntp_i - ntp_j)
        end

        # compute standard deviation
        q_inCoherence = std(troph_distances)

        #------------------------------------#
        ### Diameter ####

        # Extract all finite path lengths
        lengths = [D[i, j] for i in 1:no_species, j in 1:no_species if i != j && D[i, j] < INF]
        
        diameter = maximum(lengths)
        mean_path_len = mean(lengths)
        sd_path_len = std(lengths)

        #------------------------------------#
        ### Max chain length
        
        trophic_heights = chain_depths(sp_A, no_species, SLN_ID, maxtime = maxtime)
        max_chain_len = maximum(trophic_heights)

        #------------------------------------#
        ### Loop ###
        
        # use custom function to return boolean list of species involved in trophic cycles
        spp_in_loops = nodes_in_loops(sp_A)

        # loop is the fraction of all species involved in non-cannibalistic cycles (e.g., Dunne et al. 2008)
        loop = sum(spp_in_loops)/no_species
        #------------------------------------#
        ### Guild-level metrics (ntp and closeness centralities) ###
        
        # create new columns filled with 0.0 (Float64)
        sp_P[!, :guild_ntp] = fill(0.0, nrow(sp_P))
        sp_P[!, :guild_out_closeness] = fill(0.0, nrow(sp_P))
        sp_P[!, :guild_in_closeness] = fill(0.0, nrow(sp_P))

        # get list of unique guilds
        guild_names = unique(sp_P.guild)

        for g in guild_names
            logical_mask = sp_P.guild .== g

            ntp_mean = mean(sp_P.sp_ntp[logical_mask])
            sp_P.guild_ntp[logical_mask] .= ntp_mean

            out_closeness_mean = mean(sp_P.sp_out_closeness[logical_mask])
            sp_P.guild_out_closeness[logical_mask] .= out_closeness_mean
            
            in_closeness_mean = mean(sp_P.sp_in_closeness[logical_mask])
            sp_P.guild_in_closeness[logical_mask] .= in_closeness_mean

        end
        
        #------------------------------------#
        ### Modularity ###


        
        #------------------------------------#
        #### Metrics Output ####

        # accumulate this web's node rows for the stacked node-level output
        append!(node_out, sp_P; cols = :union, promote = true)

        # push metrics to SLN_stats_out
        push!(SLN_stats_out, (SLN_ID, Detritus, no_species, interactions, L_D, C, 
            Basal, Top, Carniv, Herbiv, Herbiv_true, ProdFeed, 
            Animals, BasalAnimals, AnimHerbiv_true, AnimPred,
            green_frac_mean, green_frac_sd, green_direct_mean, green_direct_sd,
            cross_habitat_L, aqu_from_terr, terr_from_aqu, terr_with_aqu,
            meanInDegree, sdInDegree, mean_NTP, sd_NTP, max_NTP,
            TrOmniv, q_inCoherence, diameter, max_chain_len,
            mean_path_len, sd_path_len, loop, 0    
        ))  # Order must match column order
        println("Updated species info file #$(SLN_ID) and pushed metrics to dataframe.")
    end
    # save SLN_stats_out as a csv
    CSV.write(out, SLN_stats_out)
    println("Successfully completed metrics calculations for $name and outputted table as .csv.")

    # save node_out as a csv
    CSV.write(joinpath(node_dir, "NodeMetrics_$(name).csv"), node_out)

    return nothing
end


# ------------------------------------------------------------
# Entry point
#
# PROGRAM_FILE is the script julia was launched with. This guard means
# main() runs when the file is executed, but NOT when it is include()d
# from the REPL - so you can load the file interactively to poke at the
# functions without kicking off a full run.
# ------------------------------------------------------------

if abspath(PROGRAM_FILE) == @__FILE__
    a = parse_args()
    println("web_metrics.jl")
    println("  in-dir:   ", a.in_dir)
    println("  name:     ", a.name)
    println("  out:      ", a.out)
    println("  node-dir: ", a.node_dir)
    println("  maxtime:  ", a.maxtime)
    main(a.in_dir, a.name, a.out, a.node_dir, a.maxtime)
end