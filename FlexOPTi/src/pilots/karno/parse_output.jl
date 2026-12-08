# The output of a Karno step: the batch of setpoints for the Karno API (POST /api/v1/setpoints), accepted or rejected as a
# whole. Each setpoint holds from valid_from to valid_until (24 h at most); after that the site goes back to its default
# control law. A null value hands the variable back to the default control law at once (no converged plan). With
# "test": true the site stores the batch without applying it.
#
#   {
#     "test": true,
#     "setpoints": [
#       {"variable": "SP_stock", "value": 35.0, "valid_from": "2026-10-28T00:00:00Z", "valid_until": "2026-10-28T00:30:00Z"},
#       {"variable": "SP_PAC",   "value": 39.0, "valid_from": "2026-10-28T00:00:00Z", "valid_until": "2026-10-28T00:30:00Z"}
#     ]
#   }
#
# The API's setpoint names are its "readable" names, not known yet: `SETPOINT_API_NAMES` maps each setpoint to the API's
# name, and is the identity for now (fill it in from GET /api/v1/setpoints). The exact batch layout must be checked
# against the API's OpenAPI documentation.
#
# Sections: 1. the setpoint batch   2. the times of the data

## 1. The setpoint batch
"The API's name of each setpoint (controller name ⇒ API name). The identity until the API's names are known."
const SETPOINT_API_NAMES = Dict{String,String}("SP_stock" => "SP_stock", "SP_PAC" => "SP_PAC")

"A UTC DateTime as ISO 8601 with a trailing \"Z\" (the Karno API's format)."
iso_utc(t::DateTime) = Dates.format(t, dateformat"yyyy-mm-ddTHH:MM:SS") * "Z"

"""
    parse_OPT_output(::Karno, oy; only_next_step = true, test = true) -> Dict{String,Any}

The setpoint batch of the step `oy` (from `mpc_update`), ready to be sent as JSON: SP_stock and SP_PAC with their
validity, or null values (hand back to the default control law) when the step has no converged plan. `test`: the
site stores the batch without applying it. Only the coming write period is written (`only_next_step` is always true).
"""
function parse_OPT_output(::Karno, oy; only_next_step::Bool = true, test::Bool = true)::Dict{String,Any}
    setpoints = Dict{String,Any}[]
    for name in ("SP_stock", "SP_PAC")
        value = oy[:hand_back] ? nothing : oy[Symbol(name)]
        push!(setpoints, Dict{String,Any}("variable"    => SETPOINT_API_NAMES[name],
                                          "value"       => value,
                                          "valid_from"  => iso_utc(oy[:valid_from]),
                                          "valid_until" => iso_utc(oy[:valid_until])))
    end
    return Dict{String,Any}("test" => test, "setpoints" => setpoints)
end


## 2. The times of the data
"""
    fill_source_datetimes!(::Karno, oy) -> oy

The times of the data the step used (FlexOPTi's metadata): `:sensors_datetime` the last sensor row (the plant state is
carried forward from it to the step time), `:forecasts_datetime` the first forecast block of the plan (`:forecast_start`
of `mpc_update`, the block that contains the step time), `:DT_datetime` the digital twin's `metadata.created` (empty
when it has none).
"""
function fill_source_datetimes!(::Karno, oy::Dict{Symbol,Any})
    ox = oy[:ox]
    oy[:sensors_datetime]   = iso_utc(ox.dynamics.sensors_end)
    oy[:forecasts_datetime] = iso_utc(oy[:forecast_start])
    oy[:DT_datetime]        = string(get(ox.digital_twin["metadata"], "created", ""))
    return oy
end
