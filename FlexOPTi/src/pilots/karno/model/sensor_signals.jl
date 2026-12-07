# The raw 5-min sensor table → the tank model's inputs and observations on a 5-min grid. Copy of dt/Karno karno/data.jl
# (sections 2 and 3) and of `segments` (greybox/segments.jl). Missing values are NaN.
#
# Differences with the dt: `load_karno` takes the raw table only (no parquet reader), the grid's ends are required, and
# sig = min(H / flow_A, 1) takes the ASHP flow from the heat-pump parameters `ph` (dt: the constant NOM_FLOW = 2.85 m³/h).
#
# Sections: 1. constants   2. helpers   3. loading

export load_karno


## 1. Constants
"Sample interval of the Karno sensors [h] (the Karno API's raw 5-min data)."
const DT = 5 / 60


## 2. Helpers
"""
    segments(ok; min_length = 12) -> Vector{UnitRange{Int}}

The runs of consecutive `true` in `ok`, those of at least `min_length` samples, in time order.
"""
function segments(ok::AbstractVector{Bool}; min_length = 12)
    runs = UnitRange{Int}[]
    n    = length(ok)
    i    = 1
    while i <= n
        if !ok[i]
            i += 1
            continue
        end
        # A run starts at i: find its last sample j
        j = i
        while j < n && ok[j+1]
            j += 1
        end
        if j - i + 1 >= min_length
            push!(runs, i:j)
        end
        i = j + 1
    end
    return runs
end

"""
    fill_na(x) -> Vector{Float64}

Linear interpolation over the sample index through the non-missing values, constant beyond the
first and the last one (R `approx`, rule = 2).
"""
function fill_na(x)
    valid = findall(!isnan, x)                      # indices of the non-missing values
    y     = similar(x, Float64)
    for i in eachindex(x)
        k = searchsortedfirst(valid, i)             # first valid index ≥ i
        if k > length(valid)
            y[i] = x[valid[end]]                    # after the last valid value
        elseif valid[k] == i || k == 1
            y[i] = x[valid[k]]                      # a valid value, or before the first one
        else
            i0, i1 = valid[k-1], valid[k]           # between two valid values
            y[i]   = x[i0] + (x[i1] - x[i0]) * (i - i0) / (i1 - i0)
        end
    end
    return y
end

"""
    fill_obs(x; limit = 4) -> Vector{Float64}

`fill_na`, but runs of more than `limit` missing samples stay missing (observations: only short gaps are bridged).
"""
function fill_obs(x; limit = 4)
    y = fill_na(x)
    for gap in segments(isnan.(x); min_length = limit + 1)
        y[gap] .= NaN
    end
    return y
end

"""
    fwd(cum) -> Vector{Float64}

Counter → mean rate over the next interval (forward difference). The last sample, a missing value
or a negative rate give 0.
"""
function fwd(cum)
    rate = Vector{Float64}(undef, length(cum))
    for i in eachindex(cum)
        r       = i < length(cum) ? (cum[i+1] - cum[i]) / DT : NaN
        rate[i] = isnan(r) || r < 0 ? 0.0 : r
    end
    return rate
end

"""
    next_valid(x, ok) -> Vector{Float64}

A meter reading is valid only while its pump flows (`ok`): each sample takes the next valid reading
(the last one after the end). All NaN when there is no valid reading.
"""
function next_valid(x, ok)
    good = findall(i -> ok[i] && !isnan(x[i]), eachindex(x))
    if isempty(good)
        return fill(NaN, length(x))
    end
    out = Vector{Float64}(undef, length(x))
    for i in eachindex(x)
        k      = min(searchsortedfirst(good, i), length(good))   # next valid reading, or the last one
        out[i] = x[good[k]]
    end
    return out
end

"""
    trap(x, dv) -> Vector{Float64}

Interval mean of a reading: (x[i] + x[i+1]) / 2 where the pump flows at both ends (dv > 500 L/h), else x[i].
"""
function trap(x, dv)
    flowing = [!isnan(v) && v > 500 for v in dv]
    out     = Vector{Float64}(undef, length(x))
    for i in eachindex(x)
        both_ends = i < length(x) && flowing[i] && flowing[i+1] && !isnan(x[i] + x[i+1])
        out[i]    = both_ends ? (x[i] + x[i+1]) / 2 : x[i]
    end
    return out
end


## 3. Loading
"""
    load_karno(raw, ph; t0, t1, tsup = :trap) -> DataFrame

From the raw sensor table `raw` (one row per time stamp, the column `UTC_DateTime` and the signals under their BigQuery
names, `missing` where not logged), the 5-min grid `t0, t0 + 5 min, …, t1 − 5 min` (UTC) with the tank model's inputs
and observations. `ph`: the heat-pump parameters (for the ASHP flow `ph.flow_A`).

Columns (units: m³, h, kW, °C):
- `time` (DateTime, UTC), `t` [h since `t0`]
- inputs: `H` = `flow_A + flow_G` HP flow [m³/h] (counter differences, mean over the next interval),
  `T_sup` flow-weighted supply temperature, `q` district heat [kW], `T_r` district return temperature,
  `V_dist` district flow [m³/h], `sig` = min(H / ph.flow_A, 1), `flow_A` ASHP flow
- observations: `T_top` (TT6.01), `T_bot` (TT6.02): gaps up to 20 min bridged linearly;
  `T_ret` ASHP return meter, only while the ASHP flows at full rate (dV_ASHP > 2500 L/h)
- extra: `flow_G`, `T_supA`, `T_supG`, `dV_A`, `dV_G` [L/h], `z_A`, `z_G` (compressor on), `T_air`

`tsup = :trap`: the supply temperature of an interval is the mean of the readings at its two ends
when the pump flows at both (the readings are snapshots, the flows interval means); `:snapshot`: the
reading at the interval start.
"""
function load_karno(raw::AbstractDataFrame, ph::NamedTuple; t0::DateTime, t1::DateTime, tsup = :trap)
    # -- 1. The row of each time stamp of the raw table (the first match, as R match()) --
    row_of = Dict{DateTime,Int}()
    for (i, τ) in enumerate(raw.UTC_DateTime)
        if !ismissing(τ) && !haskey(row_of, τ)
            row_of[τ] = i
        end
    end

    # -- 2. The 5-min grid; a column on the grid (NaN where missing) and a flag (false where missing) --
    grid = collect(t0:Minute(5):t1-Minute(5))
    col(name)  = [haskey(row_of, τ) && !ismissing(raw[row_of[τ], name]) ? Float64(raw[row_of[τ], name]) : NaN for τ in grid]
    flag(name) = [haskey(row_of, τ) && coalesce(raw[row_of[τ], name], false) for τ in grid]

    # -- 3. Heat-pump flows [m³/h]: counter differences, mean over the next interval --
    dV_A   = col(:dV_ASHP)                          # instantaneous meter flows [L/h]
    dV_G   = col(:dV_GSHP)
    flow_A = fwd(fill_na(col(:V_ASHP_cum)))
    flow_G = fwd(fill_na(col(:V_GSHP_cum)))
    H      = flow_A .+ flow_G

    # -- 4. Supply temperatures: a meter reading is valid only while its pump flows (> 500 L/h) --
    T_supA = next_valid(col(:T_ASHP_sup_TM), [!isnan(v) && v > 500 for v in dV_A])
    T_supG = next_valid(col(:T_GSHP_sup_TM), [!isnan(v) && v > 500 for v in dV_G])
    T_supG = ifelse.(isnan.(T_supG), T_supA, T_supG)        # GSHP never valid → ASHP value (zero weight)
    if tsup == :trap
        T_supA = trap(T_supA, dV_A)
        T_supG = trap(T_supG, dV_G)
    elseif tsup != :snapshot
        error("tsup must be :trap or :snapshot")
    end

    # -- 5. Supply into the tank (flow-weighted mix), and the ASHP return while it flows at full rate --
    T_sup = Vector{Float64}(undef, length(H))
    for i in eachindex(H)
        if H[i] > 0
            T_sup[i] = (flow_A[i] * T_supA[i] + flow_G[i] * T_supG[i]) / max(H[i], 1e-9)
        else
            T_sup[i] = T_supA[i]
        end
    end
    T_ret = col(:T_ASHP_ret_TM)
    T_ret[[isnan(v) || v <= 2500 for v in dV_A]] .= NaN

    # -- 6. The data frame --
    hours = [Dates.value(τ - grid[1]) / 3.6e6 for τ in grid]
    return DataFrame(time = grid, t = hours,
                     # inputs
                     H = H, T_sup = T_sup, q = fwd(fill_na(col(:E_dist_heat_cum_EC))), T_r = fill_na(col(:T_dist_ret)),
                     V_dist = fwd(fill_na(col(:V_dist_cum_TM))), sig = min.(H ./ ph.flow_A, 1.0), flow_A = flow_A,
                     # observations
                     T_top = fill_obs(col(:T_top)), T_bot = fill_obs(col(:T_bot)), T_ret = T_ret,
                     # extra
                     flow_G = flow_G, T_supA = T_supA, T_supG = T_supG, dV_A = dV_A, dV_G = dV_G,
                     z_A = flag(:z_ASHP), z_G = flag(:z_GSHP), T_air = col(:T_air))
end
