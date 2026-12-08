# One step of the Karno pilot (FlexOPTi/src/pilots/karno/), checked against the closed-loop test of the MPC
# (scripts/mpc_closed_loop.jl) at the same time. The pilot reads its inputs from files in the formats of the project's
# services: the digital twin file written by the dt (scripts/write_digital_twin.jl, results/digital_twin_karno.json), the
# sensors, forecasts and prices made from the logged data (pilot_karno_inputs.jl); the closed loop takes them from the
# logged data. The pilot runs no code of the dt: its plant model and controller are its own (FO.KarnoPlantModel,
# FO.KarnoMPC). Run as a whole:
#     PILOT_ORIGIN=2026-10-28T00:00 nice -n 10 julia -t 2 scripts/pilot_karno_one_step.jl
# PILOT_RUN_MPC=0 stops before the controller steps (the checks of sections 3 and 4 take a few seconds; each controller
# step about 2 min). Times are UTC. Units: m³, h, kW, °C, €.
#
# What is compared:
#   3. the twin: the pilot's parameters (from the digital twin file) against the dt's (from the parameter files), and the
#      file's check (the dt's 24-h run of its twin, run again by the pilot's copy of the equations)
#   4. the inputs of the controller step:
#      - the forecast: q, T_r, V_dist, T_air and the price must be equal; T_src, the priority and the PLC's own setpoints
#        differ by design (the pilot holds T_src and the priority at their last values, the PLC's setpoints at 35/37 °C)
#      - the plant state: the pilot's UKF over the 24-h sensor window against the closed loop's UKF over its long segment
#   5. the controller step: the pilot's setpoints (a) with its own state, (b) with the closed loop's state, against the
#      first step of the closed-loop run (results/mpc_closed_loop_<origin>_steps.csv)
# Written to FlexOPTi/data/karno/inputs/ (ignored by git): the pilot's input files, the prices, the setpoint batch and
# the result of (a) (one_step_result.json), for the same step in FlexOPTi itself
# (FlexOPTi/scripts/karno/one_step_check.jl).
#
# 0. setup   1. the closed loop's data and state   2. the pilot's input files   3. the twin   4. the inputs
# 5. the controller step

## 0. Setup
import Pkg; Pkg.activate(joinpath(@__DIR__, ".."))
using Dates, DataFrames, Printf, Statistics, StaticArrays
import JSON
include(joinpath(@__DIR__, "../src/GreyBox.jl")); include(joinpath(@__DIR__, "../src/Karno.jl"))
using .GreyBox, .Karno                                              # the dt: data, filter and parameters of the closed loop
import .Karno: DT
include(joinpath(@__DIR__, "../src/flexopti_stand_in.jl"))          # module FlexOPTiStandIn: FlexOPTi's types + the pilot
const FO = FlexOPTiStandIn
const KP = FO.KarnoPlantModel                                       # the pilot's plant model
const KM = FO.KarnoMPC                                              # the pilot's controller
include(joinpath(@__DIR__, "pilot_karno_inputs.jl"))
include(joinpath(@__DIR__, "tank_parameters.jl"))                   # TANK_PARAMETERS

RESULTS = joinpath(@__DIR__, "../results")
PATH    = joinpath(@__DIR__, "../data/karno-410708_raw_k0001_20261001.parquet")
ORIGIN  = DateTime(get(ENV, "PILOT_ORIGIN", "2026-10-28T00:00"))    # the step (UTC)
RUN_MPC = get(ENV, "PILOT_RUN_MPC", "1") == "1"                     # run the controller steps (section 5)
TAG     = Dates.format(ORIGIN, "mmdd_HHMM")
# The pilot's input files, its setpoint batch and its result: FlexOPTi's local data folder (ignored by git), where
# FlexOPTi/scripts/karno/one_step_check.jl reads them. Each run replaces the files of the run before.
OUT     = mkpath(joinpath(@__DIR__, "..", "..", "..", "FlexOPTi", "data", "karno", "inputs"))

# -- FlexOPTi's options of the step, and the controller's settings --
O_STEP   = FO.karno_options(compute_datetime = ORIGIN, T = 24.0, Δt = 900.0, time_limit = 600.0)
SETTINGS = KM.MPCSettings()                                         # 24 h, 15 min, PLC … + 8
N_H      = round(Int, SETTINGS.horizon / KM.BLOCK)


## 1. The closed loop's data and state (as scripts/mpc_closed_loop.jl, sections 1 and 2)
T0, T1 = DateTime(2026, 10, 1), DateTime(2026, 11, 10, 11, 25)
raw = read_raw_table(PATH)
d   = load_karno(raw; t0 = T0, t1 = T1, tsup = :trap)
plc = KP.load_plc(raw; t0 = T0, t1 = T1)                         # the pilot's PLC loader
hp  = load_heat_pumps(raw; t0 = T0, t1 = T1)
@assert d.time == plc.time == hp.time

"Each missing value replaced by the last logged one (the first logged one before it), as in mpc_closed_loop.jl."
function hold_last(x)
    y    = copy(x)
    last = x[findfirst(!isnan, x)]
    for i in eachindex(y)
        if isnan(y[i])
            y[i] = last
        else
            last = y[i]
        end
    end
    return y
end

# -- The filter's windows of the closed loop (copied from mpc_closed_loop.jl) --
EXCLUDE = [
    ("2026-10-01 10:00", "2026-10-01 11:30", "pump circulating without compressor"),
    ("2026-10-21 12:25", "2026-10-22 06:00", "GSHP deep charge and the discharge after it"),
    ("2026-10-26 01:25", "2026-10-26 04:00", "GSHP pump-only / short cycles"),
    ("2026-10-30 05:45", "2026-10-30 08:05", "GSHP pump-only / short cycles"),
    ("2026-10-31 00:50", "2026-10-31 05:30", "GSHP pump-only / short cycles"),
    ("2026-11-01 01:15", "2026-11-01 09:10", "GSHP pump-only / short cycles"),
    ("2026-11-02 12:25", "2026-11-04 08:00", "ASHP pump stuck on"),
    ("2026-11-05 08:40", "2026-11-05 11:30", "fault: tank 32 → 20 °C in 30 min, district off"),
]
TEST_FILTER = [("2026-10-07", "2026-10-13"), ("2026-10-22 06:00", "2026-10-30 05:45"), ("2026-10-31 05:30", "2026-11-01 01:15"),
               ("2026-11-01 09:10", "2026-11-02 12:25"), ("2026-11-04 08:00", "2026-11-10 11:25")]
ASHP_OFF    = [("2026-10-31 05:30", "2026-11-02 12:25", "GSHP runs, ASHP not enabled although its relay flag was set")]
usable      = .!isnan.(d.T_top) .& .!isnan.(d.T_bot) .& .!in_windows(d.time, EXCLUDE) .& .!pump_only(d)

# -- The closed loop's plant and its state at the step: UKF over the long segment up to the step --
model = TankModel(n_cold = 3, conserving = true)
pt    = parvalues(set_values(check_parameters(model, TANK_PARAMETERS), load_values(joinpath(RESULTS, "HYW3u_ej_pars.csv")); verbose = false))
tab   = load_values(joinpath(RESULTS, "HP_pars.csv"))
ph    = NamedTuple{Tuple(keys(tab))}(Tuple(values(tab)))

k0   = findfirst(==(ORIGIN), d.time)
segr = segments(in_windows(d.time, TEST_FILTER) .& usable; min_length = 12)
seg  = segr[findfirst(r -> k0 in r, segr)]
filt = llpf(tank_sde(model), pt, tank_segments(model, d, [first(seg):k0])[1]; filter = :ukf, hmax = DT / 20, store = true)
avail_A_k0 = !in_windows([d.time[k0]], ASHP_OFF)[1]
gshp_first = plc.geo[k0] || !avail_A_k0
relay_k0   = gshp_first ? KP.Relay(plc.en_G[k0], plc.en_A[k0]) : KP.Relay(plc.en_A[k0], plc.en_G[k0])
Q_start    = isnan(hp.Q_A[k0]) || !plc.en_A[k0] ? ph.Q_0 : hp.Q_A[k0]
ST_LOOP    = KP.plant_state(filt.x_post[end], Q_start, relay_k0, plc.en_A[k0], plc.en_G[k0])   # as the pilot's type

# -- The closed loop's forecast of the step's horizon (perfect: the 15-min means of the logged data) --
rows        = k0:k0+3*N_H-1
T_air_fill  = Karno.fill_na(d.T_air)
T_src_fill  = Karno.fill_na(hp.T_src)
block_mean(x)  = [mean(x[rows[3j+1:3j+3]]) for j in 0:N_H-1]
block_first(x) = [x[rows[3j+1]] for j in 0:N_H-1]
FC_LOOP = KM.Forecast(q = block_mean(d.q), T_r = block_mean(d.T_r), V_dist = block_mean(d.V_dist),
                      T_air = block_mean(T_air_fill),
                      T_src = block_mean(T_src_fill), price = [synthetic_price(d.time[rows[3j+1]]) for j in 0:N_H-1],
                      geo = block_first(plc.geo), avail_A = fill(avail_A_k0, N_H), avail_G = trues(N_H),
                      SP_stock = block_first(hold_last(plc.SP_stock)), SP_PAC = block_first(hold_last(plc.SP_PAC)))
PLC_LOOP = KM.PLCParameters(hold_last(plc.SP_sup)[k0], hold_last(plc.off1)[k0], hold_last(plc.off2)[k0])


## 2. The pilot's input files (the formats of the services; from the logged data)
DT_TWIN_FILE   = joinpath(RESULTS, "digital_twin_karno.json")       # the dt's output (scripts/write_digital_twin.jl)
if !isfile(DT_TWIN_FILE)
    error("no digital twin file $DT_TWIN_FILE: run scripts/write_digital_twin.jl first")
end
TWIN_FILE      = cp(DT_TWIN_FILE, joinpath(OUT, "digital_twin.json"); force = true)
SENSORS_FILE   = write_sensors_file(joinpath(OUT, "sensors.json"), raw, ORIGIN; hours = 24)
FORECASTS_FILE = write_forecasts_file(joinpath(OUT, "forecasts.json"), d, ORIGIN; blocks = N_H)
PRICES         = pilot_prices(ORIGIN, O_STEP.Hu, O_STEP.Δt)                 # EUR/Wh per MPC step
PRICES_FILE    = joinpath(OUT, "prices.json")                               # for the same step in FlexOPTi itself
write(PRICES_FILE, JSON.json((start = string(ORIGIN, "Z"), step_s = O_STEP.Δt, unit = "EUR/Wh", prices = PRICES);
                             pretty = true))
@printf("pilot inputs in %s: twin %.0f kB, sensors %.0f kB, forecasts %.0f kB\n", OUT, filesize(TWIN_FILE) / 1e3,
        filesize(SENSORS_FILE) / 1e3, filesize(FORECASTS_FILE) / 1e3)


## 3. The twin: the pilot's plant against the closed loop's
# FlexOPTi's `_optimize` up to the dynamics (FlexOPTiStandIn.optimize_one_step does the same, then mpc_update)
constraints  = FO.build_constraints(O_STEP.pilot)
digital_twin = FO.parse_digital_twin(O_STEP.pilot, O_STEP, TWIN_FILE)
sensors      = FO.parse_sensors(O_STEP.pilot, SENSORS_FILE)
forecasts    = FO.parse_forecasts(O_STEP.pilot, O_STEP, FORECASTS_FILE)
dynamics     = FO.build_dynamics(O_STEP.pilot, O_STEP, digital_twin, sensors, forecasts)
OX_STEP      = FO.OX(digital_twin, sensors, forecasts, constraints, dynamics, PRICES)

println("\n## The twin")
@printf("tank parameters: same names in the same order %s, largest difference %.1e\n",
        keys(dynamics.pt) == keys(pt), maximum(abs.(collect(values(dynamics.pt)) .- collect(values(pt)))))
@printf("heat-pump parameters: the dt's %d all in the file %s, largest difference %.1e\n", length(ph),
        keys(ph) ⊆ keys(dynamics.ph), maximum(abs(dynamics.ph[k] - ph[k]) for k in keys(ph)))
@printf("from the dt's constants: flow_A %.4f m³/h = NOM_FLOW %s, hoval_step %.6f h = DT %s\n", dynamics.ph.flow_A,
        dynamics.ph.flow_A == Karno.NOM_FLOW, dynamics.ph.hoval_step, dynamics.ph.hoval_step == DT)
let c = digital_twin["check_result"]
    @printf("the file's check (%d intervals from %s): ok %s, largest difference %.1e in %s (tolerance %.0e)\n", c["n"],
            c["start"], c["ok"], c["max_difference"], c["worst"] == "" ? "-" : c["worst"], c["tolerance"])
end


## 4. The inputs of the controller step
FC_PILOT = FO.horizon_forecast(O_STEP, OX_STEP, FO.controller_settings(O_STEP, constraints), dynamics.time)

println("\n## The forecast of the horizon ($(N_H) blocks from $(dynamics.time))")
for name in (:q, :T_r, :V_dist, :T_air, :price)
    @printf("  %-8s equal by design: largest difference %.1e\n", name,
            maximum(abs.(getfield(FC_PILOT, name) .- getfield(FC_LOOP, name))))
end
@printf("  %-8s held by the pilot at %.2f °C; the closed loop's %.2f – %.2f °C\n", :T_src, FC_PILOT.T_src[1],
        minimum(FC_LOOP.T_src), maximum(FC_LOOP.T_src))
@printf("  %-8s held by the pilot at %s; differs from the closed loop's in %d of %d blocks\n", :geo, FC_PILOT.geo[1],
        count(FC_PILOT.geo .!= FC_LOOP.geo), N_H)
@printf("  %-8s the pilot's %.0f / %.0f °C; the closed loop's (logged) %.0f – %.0f / %.0f – %.0f °C\n", "SP_PLC",
        FC_PILOT.SP_stock[1], FC_PILOT.SP_PAC[1], extrema(FC_LOOP.SP_stock)..., extrema(FC_LOOP.SP_PAC)...)
@printf("  PLC parameters: the pilot's %s; the closed loop's %s\n", dynamics.plc, PLC_LOOP)

println("\n## The plant state at $(dynamics.time)")
s_pilot, s_loop = pop(dynamics.state.y), pop(ST_LOOP.y)
@printf("  filter from: the pilot %s (the 24-h window), the closed loop %s (its segment)\n", dynamics.filter_start, d.time[first(seg)])
@printf("  T_top: logged %.2f °C; filtered: the pilot %.2f, the closed loop %.2f °C\n", dynamics.T_top_measured,
        dynamics.T_top_filtered, KP.t_top(dynamics.plant, ST_LOOP.y))
@printf("  tank states: the pilot %s\n               the closed loop %s\n", round.(collect(s_pilot); digits = 2),
        round.(collect(s_loop); digits = 2))
@printf("  largest difference of a tank state: %.1e\n", maximum(abs.(s_pilot .- s_loop)))
@printf("  Hoval heat: the pilot %.2f, the closed loop %.2f kW; relay: the same %s; machines: the same %s\n",
        dynamics.state.y[end], ST_LOOP.y[end], dynamics.state.relay == ST_LOOP.relay,
        (dynamics.state.z_A, dynamics.state.z_G) == (ST_LOOP.z_A, ST_LOOP.z_G))


## 5. The controller step
if RUN_MPC
    # -- (a) the pilot as it runs: its own state --
    oy_pilot = FO.mpc_update(O_STEP.pilot, O_STEP, OX_STEP)
    FO.fill_source_datetimes!(O_STEP.pilot, oy_pilot)
    batch = FO.parse_OPT_output(O_STEP.pilot, oy_pilot; test = true)
    write(joinpath(OUT, "setpoints.json"), JSON.json(batch))

    # -- The step's result, for the same step in FlexOPTi itself (FlexOPTi/scripts/karno/one_step_check.jl) --
    result = (compute_datetime = string(ORIGIN, "Z"),
              plant_state      = collect(dynamics.state.y),             # tank states and the Hoval heat Q
              z_A              = dynamics.state.z_A,
              z_G              = dynamics.state.z_G,
              SP_stock         = oy_pilot[:SP_stock],
              SP_PAC           = oy_pilot[:SP_PAC],
              charges          = oy_pilot[:charges],
              score            = oy_pilot[:OPT_objective],
              status           = oy_pilot[:OPT_status])
    write(joinpath(OUT, "one_step_result.json"), JSON.json(result; pretty = true))

    # -- (b) the pilot with the closed loop's state (the rest of its inputs unchanged) --
    ox_loop_state = FO.OX(digital_twin, sensors, forecasts, constraints, merge(dynamics, (state = ST_LOOP,)), PRICES)
    oy_loop_state = FO.mpc_update(O_STEP.pilot, O_STEP, ox_loop_state)

    # -- The closed loop's first step --
    steps_csv = joinpath(RESULTS, "mpc_closed_loop_$(TAG)_steps.csv")
    ref       = nothing
    if isfile(steps_csv)
        header = split(first(eachline(steps_csv)), ',')
        fields = split(collect(eachline(steps_csv))[2], ',')       # the first step
        ref    = Dict(String(h) => String(v) for (h, v) in zip(header, fields))
    end

    println("\n## The controller step")
    @printf("  %-34s %8s %6s %7s %7s %7s %7s\n", "", "SP_stock", "SP_PAC", "charges", "score €", "solves", "time s")
    for (label, oy) in (("(a) the pilot", oy_pilot), ("(b) the pilot, the closed loop's state", oy_loop_state))
        @printf("  %-34s %8.0f %6.0f %7d %7.3f %7d %7.0f   %s\n", label, oy[:SP_stock], oy[:SP_PAC], oy[:charges],
                oy[:OPT_objective], oy[:solves], oy[:step_time], oy[:OPT_status])
    end
    if ref === nothing
        println("  (no closed-loop run at $ORIGIN: $steps_csv)")
    else
        @printf("  %-34s %8s %6s %7s %7.3f %7s %7.0f\n", "the closed loop's first step", ref["SP_stock"], ref["SP_PAC"],
                ref["charges"], parse(Float64, ref["score"]), ref["solves"], parse(Float64, ref["time"]))
    end
    println("\nsetpoint batch ($(joinpath(OUT, "setpoints.json"))):\n", JSON.json(batch))
end
