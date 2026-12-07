# The Karno pilot: the MPC of the Karno heat pumps (district heating site K0001). The model it runs comes from the dt
# (dt/Karno) as the digital twin file only.
#
# FlexOPTi's `optimize` (core/fm_optimize.jl, `_optimize`) calls, in this order, and each call has a Karno method here:
#
#   build_constraints(pilot; kwargs...)                               the controller's settings
#   parse_digital_twin(pilot, o, file)                                the twin file: equations, parameters, and its check
#   parse_sensors(pilot, file)                                        raw 5-min data from the Karno API (a window)
#   parse_forecasts(pilot, o, file)                                   15-min forecasts of q, T_r, V_dist, T_air
#   fetch_market_prices(o)                                            FlexOPTi core: prices [EUR/Wh] per MPC step
#   build_dynamics(pilot, o, digital_twin, sensors, forecasts)        the plant and its state now (UKF over the window)
#   mpc_update(pilot, o, ox)                                          one step of the switching-time MPC (KarnoMPC)
#   parse_OPT_output(pilot, oy)                                       the setpoint batch for the Karno API
#
# The pilot runs from the digital twin file alone (no code of the dt): two modules of its own hold the equations and the
# controller.
#   - KarnoPlantModel (model/): the plant model. Copies of the dt's trained model (tank model e_jet, heat-pump laws,
#     the UKF) and FlexOPTi's own closed loop (PLC relay, Hoval loop, simulation). The twin file names the equations,
#     gives their parameters and carries a check that the dt's equations and these copies give the same model.
#   - KarnoMPC (mpc/): the controller. Every write period it plans the charges of the priority heat pump (start and stop
#     times and the SP_PAC of each charge) with a switching-time NLP solved by Ipopt, and writes the whole-°C SP_stock
#     and SP_PAC that make the PLC's relay do the plan's first period.
#
# What the enclosing module must provide (FlexOPTi, or the dt's stand-in dt/Karno/src/flexopti_stand_in.jl):
#   - FlexOPTi's types `AbstractBuilding`, `Karno`, `O`, `OX` and its generic functions (parse_sensors, …)
#   - `Dates` (using), `JSON` and `DataFrames` (import: this file and the ones below write `DataFrames.…`)
#   - in its environment, the packages of the two modules: Statistics, LinearAlgebra, StaticArrays, DataFrames,
#     ForwardDiff, DiffResults, Ipopt and LowLevelParticleFilters
#
# | file                    | what it gives                                                                         |
# |-------------------------|---------------------------------------------------------------------------------------|
# | model/KarnoPlantModel.jl| module `KarnoPlantModel`: the plant model (see its docstring for its files)             |
# | mpc/KarnoMPC.jl         | module `KarnoMPC`: the switching-time MPC (see its docstring for its files)             |
# | build_constraints.jl    | `build_constraints`: the controller's settings (charges swept, start cost, SP_PAC range, …) |
# | parse_digital_twin.jl   | `parse_digital_twin`, `plant_from_digital_twin`: the twin file, its check, the `Plant` |
# | parse_sensors.jl        | `parse_sensors`, `sensor_raw_table`: the Karno API rows and the raw table of the loaders |
# | parse_forecasts.jl      | `parse_forecasts`, `forecast_blocks`: the forecast file and its 15-min blocks          |
# | build_dynamics.jl       | `build_dynamics`, `estimate_plant_state`: the plant and its state now                  |
# | mpc_update.jl           | `mpc_update`, `controller_settings`, `horizon_forecast`: one controller step           |
# | parse_output.jl         | `parse_OPT_output`, `fill_source_datetimes!`: the setpoint batch, the data times       |
# Times are UTC. Units: m³, h, kW, kWh, °C, €.

## Files (the order matters: each file uses the ones above it)
include(joinpath(@__DIR__, "model", "KarnoPlantModel.jl"))         # module KarnoPlantModel
include(joinpath(@__DIR__, "mpc", "KarnoMPC.jl"))                  # module KarnoMPC (uses KarnoPlantModel)
include(joinpath(@__DIR__, "build_constraints.jl"))
include(joinpath(@__DIR__, "parse_digital_twin.jl"))
include(joinpath(@__DIR__, "parse_sensors.jl"))
include(joinpath(@__DIR__, "parse_forecasts.jl"))
include(joinpath(@__DIR__, "build_dynamics.jl"))
include(joinpath(@__DIR__, "mpc_update.jl"))
include(joinpath(@__DIR__, "parse_output.jl"))

## The pilot's name
resolve_building(::Val{:Karno}) = Karno()
