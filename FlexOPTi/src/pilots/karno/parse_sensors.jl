# The sensors of Karno: raw 5-min data from Karno's database, through the Karno API (GET /api/v1/data, a window [start, end)
# of up to 7 days). The file is the API's response, JSON organised by timestamp:
#
#   {
#     "start": "2026-10-27T00:00:00Z", "end": "2026-10-28T00:05:00Z",
#     "unit": {"T_top": "°C", ...},
#     "data": [{"timestamp": "2026-10-27T00:00:00Z", "T_top": 34.6, "T_bot": null, ...}, ...]
#   }
#
# ISO 8601 UTC times with "Z", raw 5-min values, null for a missing value. The pilot turns the rows into the raw table of
# the loaders of the plant model (KarnoPlantModel.load_karno, load_plc, load_heat_pumps): one row per time stamp, the
# column UTC_DateTime and the signals under their BigQuery names. Those loaders then make the model inputs exactly as for
# the logged data.
#
# The API's variable names are its "readable" names, not known yet: `SENSOR_API_NAMES` maps each BigQuery name to the
# API's name, and is the identity for now. Fill it in from GET /api/v1/variables.
#
# Sections: 1. the signals   2. reading the file   3. the raw table of the loaders

## 1. The signals
"Signals the controller needs (BigQuery names): the tank's inputs and observations, the PLC's state and parameters."
const REQUIRED_SIGNALS = (
    # tank inputs: heat-pump flows and supply temperatures, district heat, return and flow
    "V_ASHP_cum", "V_GSHP_cum", "dV_ASHP", "dV_GSHP", "T_ASHP_sup_TM", "T_GSHP_sup_TM",
    "E_dist_heat_cum_EC", "T_dist_ret", "V_dist_cum_TM",
    # tank observations: top, bottom, ASHP return
    "T_top", "T_bot", "T_ASHP_ret_TM",
    # PLC: mode, priority, supply setpoints, relay offsets, enables
    "f_SP_cold", "f_soil_sup_air", "T_set_dist_cold", "T_set_dist_mild", "dT_off1", "dT_off2", "en_ASHP", "en_GSHP",
    # heat pumps and weather: ASHP heat now, GSHP brine, outdoor air
    "dQ_ASHP", "T_GSHP_evap_in", "T_air",
)

"Signals the loaders read but the controller does not need: missing in the API data, they are all missing values."
const OPTIONAL_SIGNALS = (
    "z_ASHP", "z_GSHP", "T_s_PLC", "T_ext_threshold", "dT_ext_db", "SP_stock", "SP_ASHP_Max", "SP_ASHP_Min",
    "P_el_ASHP", "nu_ASHP", "dQ_GSHP", "P_el_GSHP", "T_GSHP_ret_TM",
)

"On/off signals: true/false in the API (0/1 accepted), Bool in the raw table."
const FLAG_SIGNALS = ("f_SP_cold", "f_soil_sup_air", "en_ASHP", "en_GSHP", "z_ASHP", "z_GSHP")

"The API's name of each signal (BigQuery name ⇒ API name). The identity until the API's names are known."
const SENSOR_API_NAMES = Dict{String,String}(name => name for name in (REQUIRED_SIGNALS..., OPTIONAL_SIGNALS...))

"Units the loaders assume, for the signals whose unit is sure (checked when the file gives units)."
const SENSOR_UNITS = Dict{String,String}(
    "T_top" => "°C", "T_bot" => "°C", "T_dist_ret" => "°C", "T_air" => "°C", "T_ASHP_sup_TM" => "°C",
    "T_GSHP_sup_TM" => "°C", "T_ASHP_ret_TM" => "°C", "T_GSHP_evap_in" => "°C", "dV_ASHP" => "L/h", "dV_GSHP" => "L/h",
    "V_ASHP_cum" => "m³", "V_GSHP_cum" => "m³", "V_dist_cum_TM" => "m³", "E_dist_heat_cum_EC" => "kWh", "dQ_ASHP" => "kW",
)


## 2. Reading the file
"""
    parse_sensors(::Karno, sensor_file) -> Vector{Dict{String,Any}}

The rows of the Karno API response in `sensor_file` (its `"data"`), one dictionary per time stamp, after checking that
every required signal is in the data. When the file gives units, those of `SENSOR_UNITS` are compared with them; a
different unit is a warning (the API's unit names may be written differently).
"""
function parse_sensors(::Karno, sensor_file::String)::Vector{Dict{String,Any}}
    response = JSON.parse(read(sensor_file, String))
    if !haskey(response, "data") || isempty(response["data"])
        error("Karno sensors $sensor_file: no \"data\" rows")
    end
    rows = [Dict{String,Any}(row) for row in response["data"]]

    # -- Every required signal must be in the data (null values are allowed) --
    present = Set{String}()
    for row in rows
        union!(present, keys(row))
    end
    missing_signals = [name for name in REQUIRED_SIGNALS if !(SENSOR_API_NAMES[name] in present)]
    if !isempty(missing_signals)
        error("Karno sensors $sensor_file: the signals $(join(missing_signals, ", ")) are not in the data")
    end

    # -- Units, when the file gives them --
    if haskey(response, "unit")
        units = response["unit"]
        for (name, unit) in SENSOR_UNITS
            api = SENSOR_API_NAMES[name]
            if haskey(units, api) && units[api] != unit
                @warn "Karno sensors: $api is in $(units[api]); the loaders assume $unit"
            end
        end
    end
    return rows
end


## 3. The raw table of the loaders
"""
    utc_datetime(t) -> DateTime

A time as a UTC DateTime: a DateTime is taken as UTC, a string as ISO 8601 (no suffix or a trailing "Z": UTC; a
±hh:mm offset: converted to UTC, "2026-10-28T01:00:00+01:00" → 2026-10-28T00:00:00), and anything else (FlexOPTi's
ZonedDateTime) is converted to UTC.
"""
utc_datetime(t::DateTime) = t
utc_datetime(t) = DateTime(t, Dates.UTC)

function utc_datetime(t::AbstractString)
    suffix = match(r"(Z|[+-]\d{2}:\d{2})$", t)
    if suffix === nothing
        return DateTime(t)
    end
    local_time = DateTime(t[1:suffix.offset-1])
    zone       = suffix.match
    if zone == "Z"
        return local_time
    end
    sign   = zone[1] == '+' ? 1 : -1
    offset = Minute(60 * parse(Int, zone[2:3]) + parse(Int, zone[5:6]))
    return local_time - sign * offset
end

"""
    sensor_raw_table(rows) -> DataFrames.DataFrame

The raw table of the twin's loaders from the rows of `parse_sensors`: the column `UTC_DateTime` and one column per signal
under its BigQuery name (`REQUIRED_SIGNALS`, `OPTIONAL_SIGNALS`); a null or absent value is `missing`, an on/off signal a
Bool, any other a Float64. The rows are sorted by time.
"""
function sensor_raw_table(rows::Vector{Dict{String,Any}})
    sorted = sort(rows; by = row -> utc_datetime(row["timestamp"]))
    table  = DataFrames.DataFrame(UTC_DateTime = [utc_datetime(row["timestamp"]) for row in sorted])
    for name in (REQUIRED_SIGNALS..., OPTIONAL_SIGNALS...)
        api = SENSOR_API_NAMES[name]
        raw = [get(row, api, nothing) for row in sorted]
        if name in FLAG_SIGNALS
            table[!, name] = Union{Missing,Bool}[v === nothing ? missing : Bool(v) for v in raw]
        else
            table[!, name] = Union{Missing,Float64}[v === nothing ? missing : Float64(v) for v in raw]
        end
    end
    return table
end
