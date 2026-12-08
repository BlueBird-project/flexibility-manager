# A local stand-in of FlexOPTi, to run FlexOPTi's Karno pilot (FlexOPTi/src/pilots/karno) in the dt environment, for the
# tests of the controller on the logged data (scripts/mpc_closed_loop.jl, scripts/pilot_karno_one_step.jl). FlexOPTi
# itself cannot be loaded next to dt's packages (their versions conflict: JSON3 needs a newer Parsers). The stand-in takes
# FlexOPTi's own definitions of the types (O, OX, the pilot types), of the generic pilot functions and the pilot itself,
# all read from FlexOPTi's source in this repository, and replaces only what needs packages dt does not have:
#   - time zones: `ZonedDateTime` is a UTC DateTime here (FlexOPTi: TimeZones.ZonedDateTime);
#   - the price fetch from the Trading Manager: the prices are given to `optimize_one_step` (EUR/Wh per MPC step, as
#     FlexOPTi's `fetch_market_prices` gives them).
# `optimize_one_step` runs the steps of FlexOPTi's `_optimize` in the same order.
#
# The pilot needs no code of the dt: its plant model and controller are its own modules (karno/model, karno/mpc), here
# `FlexOPTiStandIn.KarnoPlantModel` and `FlexOPTiStandIn.KarnoMPC`. The packages are imported as in FlexOPTi.jl (DataFrames
# with `import`: the pilot's files see FlexOPTi's namespace, shared by all pilots). Activate an environment with the
# pilot's packages (the dt's has them) before including this file.
#
# Sections: 1. FlexOPTi's types and generic functions   2. the Karno pilot   3. options and one step

module FlexOPTiStandIn

using Printf, LinearAlgebra, Dates                                  # as FlexOPTi.jl
import JSON, DataFrames

"FlexOPTi's source folder in this repository (dt/Karno/src → FlexOPTi/src)."
const FLEXOPTI_SRC = normpath(joinpath(@__DIR__, "..", "..", "..", "FlexOPTi", "src"))


## 1. FlexOPTi's types and generic functions
const ZonedDateTime = DateTime                                      # see the header
include(joinpath(FLEXOPTI_SRC, "core", "types.jl"))                 # AbstractBuilding, Karno, O, OX, resolve_building
include(joinpath(FLEXOPTI_SRC, "core", "parse_digital_twin.jl"))
include(joinpath(FLEXOPTI_SRC, "core", "parse_sensors.jl"))
include(joinpath(FLEXOPTI_SRC, "core", "parse_forecasts.jl"))
include(joinpath(FLEXOPTI_SRC, "core", "build_constraints.jl"))
include(joinpath(FLEXOPTI_SRC, "core", "mpc_update.jl"))
function build_dynamics end                                         # FlexOPTi: defined by the pilots only
function parse_OPT_output end                                       # FlexOPTi: core/parse_output.jl (needs JSON3)
function fill_source_datetimes! end                                 # FlexOPTi: core/fm_optimize.jl


## 2. The Karno pilot (FlexOPTi's copy, the only one)
include(joinpath(FLEXOPTI_SRC, "pilots", "karno", "Karno.jl"))


## 3. Options and one step
"""
    karno_options(; compute_datetime, T = 24.0, Δt = 900.0, time_limit = 600.0, warm_start = false) -> O

FlexOPTi's options for a Karno step at `compute_datetime` (UTC): a horizon of `T` hours in steps of `Δt` seconds
(`Hu = T⋅3600/Δt`, 96 × 15 min = 24 h, as FlexOPTi's `horizon_steps`), the time budget of the controller step `time_limit` [s], and the warm start from the last output. The solver is
"Ipopt"; the other fields have FlexOPTi's defaults (core/fm_optimize.jl, `default_code_parameter`; they do not matter for
Karno).
"""
function karno_options(; compute_datetime::DateTime, T::Real = 24.0, Δt::Real = 900.0, time_limit::Real = 600.0,
                       warm_start::Bool = false)
    Hu = T * 3600 / Δt
    if !isinteger(round(Hu; digits = 9)) || Hu < 1
        throw(ArgumentError("The horizon T = $T h is not a whole number (≥ 1) of steps Δt = $Δt s."))
    end
    return O(round(Int, Hu), Float64(Δt), Float64(T), false, Karno(),
             "info", "combined", "fm.log", true, "Ipopt",
             1e-4, warm_start, 1,
             true,
             "output.txt", compute_datetime,
             nothing, false, "http://localhost:9090",
             false, 1e6,
             false,
             Float64(time_limit))
end

"""
    optimize_one_step(o, digital_twin_file, sensors_file, forecasts_file, prices; oy_prev = nothing, constraints...)
        -> Dict{Symbol,Any}

One step of the pilot `o.pilot`, as FlexOPTi's `_optimize`: the constraints (the keyword arguments `constraints...`), the
digital twin, the sensors, the forecasts, the given `prices` (EUR/Wh per MPC step, in place of `fetch_market_prices`),
the dynamics, then `mpc_update` (with the last output `oy_prev` for the warm start) and the data times.
"""
function optimize_one_step(o::O, digital_twin_file::String, sensors_file::String, forecasts_file::String,
                           prices::Vector{Float64}; oy_prev = nothing, constraints...)
    constraint_set = build_constraints(o.pilot; constraints...)
    digital_twin   = parse_digital_twin(o.pilot, o, digital_twin_file)
    sensors        = parse_sensors(o.pilot, sensors_file)
    forecasts      = parse_forecasts(o.pilot, o, forecasts_file)
    dynamics       = build_dynamics(o.pilot, o, digital_twin, sensors, forecasts)
    ox             = OX(digital_twin, sensors, forecasts, constraint_set, dynamics, prices)
    oy             = mpc_update(o.pilot, o, ox, oy_prev)
    fill_source_datetimes!(o.pilot, oy)
    return oy
end

end
