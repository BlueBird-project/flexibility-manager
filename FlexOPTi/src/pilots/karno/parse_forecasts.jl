# The forecasts of Karno, from the external forecasting engine: district heat q, district return T_r, district flow V_dist
# and outdoor air T_air over the horizon, one value per 15-min block (the mean over [timestamp, timestamp + 15 min)).
# The GSHP brine T_src is not forecast: the controller holds its last measured value (build_dynamics). The file is JSON
# organised by timestamp, as the Karno API:
#
#   {
#     "start": "2026-10-28T00:00:00Z", "resolution": "15min",
#     "unit": {"q": "kW", "T_r": "°C", "V_dist": "m³/h", "T_air": "°C"},
#     "data": [{"timestamp": "2026-10-28T00:00:00Z", "q": 9.8, "T_r": 25.1, "V_dist": 0.75, "T_air": 8.2}, ...]
#   }
#
# The engine's variable names are not known yet: `FORECAST_API_NAMES` maps each name the controller uses to the engine's
# name, and is the identity for now.
#
# Sections: 1. the variables   2. reading the file   3. the blocks of a horizon

## 1. The variables
"Forecast variables the controller needs, with their units: district heat, return, flow, outdoor air."
const FORECAST_UNITS = Dict{String,String}("q" => "kW", "T_r" => "°C", "V_dist" => "m³/h", "T_air" => "°C")

"The forecasting engine's name of each variable (controller name ⇒ engine name). The identity until the names are known."
const FORECAST_API_NAMES = Dict{String,String}(name => name for name in keys(FORECAST_UNITS))

"Length of a forecast block [min]: the grid of the controller (KarnoMPC.BLOCK = 15 min)."
const FORECAST_BLOCK_MINUTES = 15


## 2. Reading the file
"""
    parse_forecasts(::Karno, o, forecasts_file) -> Dict{String,Any}

The forecast file (JSON, see the file header) as a dictionary with its `"data"` rows (one dictionary per 15-min block,
sorted by time) and its `"unit"`s, after checking that the rows are 15 min apart, and that every variable of
`FORECAST_UNITS` has a value in every row. A unit that differs from `FORECAST_UNITS` is a warning.
"""
function parse_forecasts(::Karno, o::O, forecasts_file::String)::Dict{String,Any}
    response = JSON.parse(read(forecasts_file, String))
    if !haskey(response, "data") || isempty(response["data"])
        error("Karno forecasts $forecasts_file: no \"data\" rows")
    end
    rows = sort([Dict{String,Any}(row) for row in response["data"]]; by = row -> utc_datetime(row["timestamp"]))

    # -- The rows are 15-min blocks, one after the other --
    times = [utc_datetime(row["timestamp"]) for row in rows]
    for i in 2:length(times)
        if times[i] - times[i-1] != Minute(FORECAST_BLOCK_MINUTES)
            error("Karno forecasts $forecasts_file: blocks $(times[i-1]) and $(times[i]) are not $FORECAST_BLOCK_MINUTES min apart")
        end
    end

    # -- Every variable has a value in every row --
    for name in keys(FORECAST_UNITS)
        api = FORECAST_API_NAMES[name]
        gaps = [times[i] for i in eachindex(rows) if get(rows[i], api, nothing) === nothing]
        if !isempty(gaps)
            error("Karno forecasts $forecasts_file: no $api in $(length(gaps)) blocks, the first at $(first(gaps))")
        end
    end

    # -- Units, when the file gives them --
    units = haskey(response, "unit") ? Dict{String,Any}(response["unit"]) : Dict{String,Any}()
    for (name, unit) in FORECAST_UNITS
        api = FORECAST_API_NAMES[name]
        if haskey(units, api) && units[api] != unit
            @warn "Karno forecasts: $api is in $(units[api]); the controller assumes $unit"
        end
    end
    return Dict{String,Any}("data" => rows, "unit" => units)
end


## 3. The blocks of a horizon
"""
    forecast_blocks(forecasts, t0, n) -> NamedTuple

The forecasts of the `n` 15-min blocks from the block that contains the time `t0` (UTC): vectors `q`, `T_r`, `V_dist`,
`T_air`, and the start time of the first block `t_first`. An error when the forecasts do not cover them.
"""
function forecast_blocks(forecasts::Dict{String,Any}, t0::DateTime, n::Integer)
    rows  = forecasts["data"]
    times = [utc_datetime(row["timestamp"]) for row in rows]
    i0    = findlast(t -> t <= t0, times)                           # the block that contains t0
    if i0 === nothing || t0 >= times[i0] + Minute(FORECAST_BLOCK_MINUTES)
        error("Karno forecasts: no block contains $t0 (the forecasts cover $(first(times)) to $(last(times)) + 15 min)")
    end
    if i0 + n - 1 > length(rows)
        error("Karno forecasts: $n blocks from $(times[i0]) are needed, the forecasts end at $(last(times)) + 15 min")
    end
    block(name) = [Float64(rows[i][FORECAST_API_NAMES[name]]) for i in i0:i0+n-1]
    return (q = block("q"), T_r = block("T_r"), V_dist = block("V_dist"), T_air = block("T_air"), t_first = times[i0])
end
