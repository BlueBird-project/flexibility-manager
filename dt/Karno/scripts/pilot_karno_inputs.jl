# The inputs of the Karno pilot (FlexOPTi/src/pilots/karno/) made from the logged data, in the formats the project's services
# will deliver them:
#   - the digital twin file: written by the dt itself (Karno.write_digital_twin_file), not here
#   - the sensors file: the Karno API's response for a window of raw 5-min data (here: the rows of the parquet export)
#   - the forecasts file: q, T_r, V_dist, T_air per 15-min block (here: perfect, the 15-min means of the logged data)
#   - the prices: EUR/Wh per MPC step, as FlexOPTi's `fetch_market_prices` gives them (here: the synthetic price)
# Include after GreyBox.jl, Karno.jl and the FlexOPTi stand-in (using .GreyBox, .Karno); it defines functions only.
#
# Sections: 1. times and prices   2. the digital twin file   3. the sensors file   4. the forecasts file

## 1. Times and prices
"A UTC DateTime as ISO 8601 with a trailing \"Z\" (the Karno API's format)."
iso_z(t::DateTime) = Dates.format(t, dateformat"yyyy-mm-ddTHH:MM:SS") * "Z"

"""
    synthetic_price(t) -> €/kWh

A day-ahead-like price at the UTC time t, from the Belgian local hour h (UTC + 1 in winter): a base of 95 €/MWh, a morning
peak (+45 at 8 h), an evening peak (+80 at 19 h), a midday solar dip (−40 at 13:30) and a night dip (−25 at 3:30). The
same as scripts/mpc_closed_loop.jl.
"""
function synthetic_price(t::DateTime)
    h          = mod(hour(t) + minute(t) / 60 + 1, 24)              # local hour
    bump(μ, w) = exp(-0.5 * ((h - μ) / w)^2)
    eur_mwh    = 95 + 45 * bump(8, 1.5) + 80 * bump(19, 1.8) - 40 * bump(13.5, 2.5) - 25 * bump(3.5, 2.0)
    return eur_mwh / 1000
end

"""
    pilot_prices(t0, Hu, Δt) -> Vector{Float64}

The synthetic prices of the `Hu` MPC steps of `Δt` seconds from `t0`, in EUR/Wh (FlexOPTi's unit): the price at the
start of each step.
"""
pilot_prices(t0::DateTime, Hu::Integer, Δt::Real) =
    [synthetic_price(t0 + Millisecond(round(Int, (k - 1) * Δt * 1000))) / 1000 for k in 1:Hu]


## 2. The digital twin file
# Written by the dt: Karno.write_digital_twin_file (src/karno/digital_twin_file.jl, scripts/write_digital_twin.jl).


## 3. The sensors file
"""
    write_sensors_file(file, raw, t_end; hours = 24)

The Karno API's response for the raw 5-min data of the `hours` before `t_end` and `t_end` itself (the API's window
[t_end − hours, t_end + 5 min)): the rows of the raw table `raw` (read_raw_table of the parquet; the first row of each
time stamp, as the loaders take it), with the signals of the pilot (`REQUIRED_SIGNALS`, `OPTIONAL_SIGNALS`), null for a
missing or NaN value (JSON has no NaN), and the units of `SENSOR_UNITS`.
"""
function write_sensors_file(file::String, raw::DataFrame, t_end::DateTime; hours::Integer = 24)
    t_start = t_end - Hour(hours)
    signals = (FlexOPTiStandIn.REQUIRED_SIGNALS..., FlexOPTiStandIn.OPTIONAL_SIGNALS...)
    seen    = Set{DateTime}()
    rows    = Dict{String,Any}[]
    for i in 1:nrow(raw)
        τ = raw.UTC_DateTime[i]
        if ismissing(τ) || τ < t_start || τ > t_end || τ in seen
            continue
        end
        push!(seen, τ)
        row = Dict{String,Any}("timestamp" => iso_z(τ))
        for name in signals
            v = raw[i, name]
            if ismissing(v) || (v isa AbstractFloat && isnan(v))
                row[name] = nothing                                 # missing value: null, as the API
            elseif v isa Bool
                row[name] = v
            else
                row[name] = Float64(v)
            end
        end
        push!(rows, row)
    end
    sort!(rows; by = row -> row["timestamp"])
    response = Dict{String,Any}("start" => iso_z(t_start), "end" => iso_z(t_end + Minute(5)),
                                "unit" => FlexOPTiStandIn.SENSOR_UNITS, "data" => rows)
    write(file, JSON.json(response))
    return file
end


## 4. The forecasts file
"""
    write_forecasts_file(file, d, t0; blocks = 96)

Perfect forecasts of `blocks` 15-min blocks from `t0`: the means of the three 5-min rows of each block of the loaded data
`d` (load_karno over the whole data set) for q, T_r, V_dist, and T_air with its gaps filled (Karno.fill_na), as the
forecasts of scripts/mpc_closed_loop.jl. An error when a block has a missing value (a forecast has none).
"""
function write_forecasts_file(file::String, d::DataFrame, t0::DateTime; blocks::Integer = 96)
    k0    = findfirst(==(t0), d.time)
    T_air = Karno.fill_na(d.T_air)
    rows  = Dict{String,Any}[]
    for j in 0:blocks-1
        r     = k0+3j:k0+3j+2                                       # the 5-min rows of block j + 1
        block = Dict{String,Any}("timestamp" => iso_z(d.time[first(r)]), "q" => mean(d.q[r]), "T_r" => mean(d.T_r[r]),
                                 "V_dist" => mean(d.V_dist[r]), "T_air" => mean(T_air[r]))
        for (name, value) in block
            if value isa Float64 && isnan(value)
                error("write_forecasts_file: $name is missing in the block $(block["timestamp"])")
            end
        end
        push!(rows, block)
    end
    response = Dict{String,Any}("start" => iso_z(t0), "resolution" => "15min", "unit" => FlexOPTiStandIn.FORECAST_UNITS,
                                "data" => rows)
    write(file, JSON.json(response))
    return file
end
