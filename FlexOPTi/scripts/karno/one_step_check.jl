# One step of the Karno pilot in FlexOPTi itself (the package, in its own environment), on the input files of the dt's
# one-step check (dt/Karno/scripts/pilot_karno_one_step.jl): the digital twin file, the sensors and forecasts files and
# the prices that check gave the pilot. The step must give what the dt's stand-in gave (one_step_result.json): the same
# plant state and the same setpoints. No code of the dt is loaded: FlexOPTi runs from the files alone.
#
# The prices are the file's (synthetic), not the Trading Manager's: the steps of FlexOPTi's `_optimize`
# (core/fm_optimize.jl) are run one by one, with them in place of `fetch_market_prices`.
# Run as a whole, from FlexOPTi/:
#     nice -n 10 julia -t 2 scripts/karno/one_step_check.jl
# KARNO_INPUTS: the folder of the input files (default data/karno/inputs, where the dt's check writes them; ignored by
# git). Times are UTC. Units: °C, kW, €.
#
# Sections: 0. setup   1. the inputs   2. the step   3. the comparison with the dt's stand-in

## 0. Setup
import Pkg; Pkg.activate(joinpath(@__DIR__, "..", ".."); io = devnull)
using FlexOPTi, Dates, TimeZones, Printf
import JSON

const FX = FlexOPTi
INPUTS   = get(ENV, "KARNO_INPUTS", joinpath(@__DIR__, "..", "..", "data", "karno", "inputs"))

"Largest state difference [°C, kW] taken as the same plant state (the dt's stand-in and FlexOPTi run the same code)."
const STATE_TOLERANCE = 1e-6


## 1. The inputs
"""
    input_file(name) -> String

The path of the input file `name` in the folder `INPUTS`; an error naming the file and the script that writes it when it
is missing.
"""
function input_file(name::String)::String
    path = joinpath(INPUTS, name)
    if !isfile(path)
        error("no $path: run dt/Karno/scripts/pilot_karno_one_step.jl first (it writes the inputs and its result)")
    end
    return path
end

prices_file = JSON.parse(read(input_file("prices.json"), String))           # {start, step_s, unit, prices}
expected    = JSON.parse(read(input_file("one_step_result.json"), String))  # the dt's stand-in's step
if prices_file["start"] != expected["compute_datetime"] || prices_file["unit"] != "EUR/Wh"
    error("prices.json (from $(prices_file["start"]), $(prices_file["unit"])) is not for the step " *
          "$(expected["compute_datetime"]) in EUR/Wh")
end
PRICES = Float64.(prices_file["prices"])                                     # EUR/Wh per MPC step
ORIGIN = DateTime(replace(expected["compute_datetime"], "Z" => ""))          # the step, UTC

# -- FlexOPTi's options: its defaults, and the five the pilot reads (as the dt's stand-in sets them) --
o                  = FX.default_code_parameter()
o.pilot            = FX.Karno()
o.Δt               = Float64(prices_file["step_s"])                          # 900 s
o.T                = length(PRICES) * o.Δt / 3600                            # 96 × 15 min = 24 h
o.Hu               = FX.horizon_steps(o.T, o.Δt)
o.solver           = "Ipopt"
o.compute_datetime = ZonedDateTime(ORIGIN, tz"UTC")
o.time_limit       = 600.0                                                   # the controller step's time budget [s]
o.warm_start       = false


## 2. The step: FlexOPTi's `_optimize`, with the file's prices
t_step = @elapsed begin
    constraints  = FX.build_constraints(o.pilot)
    digital_twin = FX.parse_digital_twin(o.pilot, o, input_file("digital_twin.json"))
    sensors      = FX.parse_sensors(o.pilot, input_file("sensors.json"))
    forecasts    = FX.parse_forecasts(o.pilot, o, input_file("forecasts.json"))
    dynamics     = FX.build_dynamics(o.pilot, o, digital_twin, sensors, forecasts)
    ox           = FX.OX(digital_twin, sensors, forecasts, constraints, dynamics, PRICES)
    oy           = FX.mpc_update(o.pilot, o, ox)
    FX.fill_source_datetimes!(o.pilot, oy)
    batch        = FX.parse_OPT_output(o.pilot, oy; test = true)
end


## 3. The comparison with the dt's stand-in
check            = digital_twin["check_result"]
state_flexopti   = collect(dynamics.state.y)                                 # tank states and the Hoval heat Q
state_stand_in   = Float64.(expected["plant_state"])
state_difference = maximum(abs.(state_flexopti .- state_stand_in))
same_machines    = (dynamics.state.z_A, dynamics.state.z_G) == (expected["z_A"], expected["z_G"])
same_setpoints   = (oy[:SP_stock], oy[:SP_PAC]) == (expected["SP_stock"], expected["SP_PAC"])

println("\n## Karno, one step at $ORIGIN UTC in FlexOPTi ($(@sprintf("%.0f", t_step)) s with compilation)")
@printf("digital twin file: check ok %s, largest difference %.1e (tolerance %.0e)\n", check["ok"],
        check["max_difference"], check["tolerance"])
@printf("plant state: largest difference to the stand-in's %.1e; machines on the same %s\n", state_difference,
        same_machines)
@printf("  %-12s %8s %6s %7s %8s   %s\n", "", "SP_stock", "SP_PAC", "charges", "score €", "status")
@printf("  %-12s %8.0f %6.0f %7d %8.3f   %s\n", "FlexOPTi", oy[:SP_stock], oy[:SP_PAC], oy[:charges],
        oy[:OPT_objective], oy[:OPT_status])
@printf("  %-12s %8.0f %6.0f %7d %8.3f   %s\n", "dt stand-in", expected["SP_stock"], expected["SP_PAC"],
        expected["charges"], expected["score"], expected["status"])
println("setpoint batch: ", JSON.json(batch))

same_step = check["ok"] && state_difference <= STATE_TOLERANCE && same_machines && same_setpoints
println(same_step ? "\nSAME STEP: FlexOPTi gives the stand-in's state and setpoints" :
                    "\nDIFFERENT STEP: see the lines above")
