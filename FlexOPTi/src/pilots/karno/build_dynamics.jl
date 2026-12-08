# The plant and its state at the step. The controller plans from the state of the e_jet tank (10 states, none measured
# as such), the Hoval heat, the PLC's relay and the machines running. The tank state comes from the unscented Kalman
# filter (UKF) run over the sensor window, with the identified tank model, carried forward to the step time; the rest
# from the PLC's signals at the last row.
#
# Working principle:
#   1. the raw table of the sensor window → the loaders of the plant model (KarnoPlantModel.load_karno, load_plc,
#      load_heat_pumps): model inputs, observations and PLC signals on the 5-min grid, as for the logged data;
#   2. the UKF from the first row with T_top and T_bot (its prior from them, KarnoPlantModel.initial_state) to the last
#      row: the tank state at the last row's time. The inputs of the last row are not used (the filter predicts with
#      the inputs of the row before), so the counter differences, NaN at the last row (no next reading), do no harm;
#   3. the tank state carried forward from the last row to the step time (`o.compute_datetime`, at most 15 min later)
#      with the tank model's mean equation, the inputs of the last interval held;
#   4. the relay and the machines from the PLC's enables at the last row (an error when one of them, the priority or
#      the mode is missing there: no setpoints are written and the PLC keeps its own control), the Hoval heat from the
#      ASHP heat meter (Q_0 when the ASHP is off), the PLC parameters (SP_sup, off1, off2) and the GSHP brine as their
#      last logged values. They are held from the last row to the step time.
#
# Not handled yet: the manual exclusions of the fits (pump-only GSHP circulation, faults) and the machines' availability
# (both taken as available; the PLC's priority decides which one runs first).
#
# Sections: 1. the state now   2. build_dynamics

## 1. The state now
"""
The PLC flags that set the PLC's state at the step: the relay's outputs (the machines enabled), the priority (the GSHP
first) and the mode (night/cold, which picks SP_sup and SP_PAC).
"""
const PLC_FLAGS = ("en_ASHP", "en_GSHP", "f_soil_sup_air", "f_SP_cold")

"""
    check_plc_flags(raw)

An error naming the flags of `PLC_FLAGS` missing at the last row of the raw table `raw` (`sensor_raw_table`). The
loaders read a missing flag as off (`load_plc`), which would set a wrong relay, machines, priority or mode setpoints for
the whole horizon. The step stops instead: with no setpoints written, the PLC keeps running on its own logic.
"""
function check_plc_flags(raw)
    t_last = last(raw.UTC_DateTime)
    i_last = findfirst(==(t_last), raw.UTC_DateTime)               # the row the loaders read (the first match)
    absent = [name for name in PLC_FLAGS if ismissing(raw[i_last, name])]
    if !isempty(absent)
        error("Karno: the PLC flag(s) $(join(absent, ", ")) missing at the last sensor row $t_last: the PLC's " *
              "state at the step is unknown. No setpoints are written, the PLC keeps its own control.")
    end
    return nothing
end

"""
    last_value(x) -> Float64

The last value of `x` that is not NaN (an error when there is none): a parameter holds until it is logged again.
"""
function last_value(x::AbstractVector)
    i = findlast(!isnan, x)
    if i === nothing
        error("Karno: no value logged in the sensor window")
    end
    return Float64(x[i])
end

"""
    estimate_plant_state(twin, d, plc, hp, t_step) -> NamedTuple

The plant state at the step time `t_step` (UTC, not before the last row of the sensor window), from the plant of the
digital twin (`plant_from_digital_twin`) and the loaders' tables `d` (load_karno), `plc` (load_plc), `hp`
(load_heat_pumps) of that window:
- `state`: the `KarnoPlantModel.PlantState` at `t_step` (tank state from the UKF at the last row, carried forward with
  the tank model and the inputs of the last interval held; Hoval heat, relay and machines running of the last row)
- `time`: the time of the state, `t_step`
- `sensors_end`: the time of the last row
- `filter_start`: the first row of the filter
- `T_top_measured`, `T_top_filtered`: T_top at the last row, logged and from the filtered state [°C]
"""
function estimate_plant_state(twin, d, plc, hp, t_step::DateTime)
    n = DataFrames.nrow(d)

    # -- 1. The filter's rows: from the first row with T_top and T_bot (its prior) to the last row --
    k_first = findfirst(i -> !isnan(d.T_top[i]) && !isnan(d.T_bot[i]), 1:n)
    if k_first === nothing || k_first == n
        error("Karno: the sensor window has no row with T_top and T_bot before its last row")
    end
    for c in KarnoPlantModel.INPUTS
        bad = findfirst(isnan, d[k_first:n-1, c])
        if bad !== nothing
            error("Karno: the tank input $c is missing at $(d.time[k_first+bad-1]) (no logged value to fill it from)")
        end
    end

    # -- 2. The UKF over these rows: the tank state at the last row --
    segment = KarnoPlantModel.tank_segments(twin.tank_model, d, [k_first:n])[1]
    filt    = KarnoPlantModel.llpf(twin.plant.tank, twin.pt, segment; filter = :ukf, hmax = KarnoPlantModel.DT / 20,
                                   store = true)
    if !filt.ok
        error("Karno: the state filter failed on the sensor window $(d.time[k_first]) – $(d.time[n])")
    end
    s_last = filt.x_post[end]

    # -- 3. Carried forward to the step: the tank model's mean equation, the inputs of the last interval held --
    gap = Dates.value(t_step - d.time[n]) / 3.6e6                   # [h]
    u   = segment.u[end-1]                                           # the inputs from row n − 1 (the filter's last)
    s   = KarnoPlantModel.mean_step(twin.plant.tank, s_last, u, twin.pt, gap, KarnoPlantModel.DT / 20)

    # -- 4. Relay, machines and Hoval heat from the PLC at the last row (both machines available) --
    avail_A, avail_G = true, true
    gshp_first = avail_G && (plc.geo[n] || !avail_A)                # the GSHP is the priority machine
    relay      = gshp_first ? KarnoPlantModel.Relay(plc.en_G[n], plc.en_A[n]) : KarnoPlantModel.Relay(plc.en_A[n], plc.en_G[n])
    Q_now      = isnan(hp.Q_A[n]) || !plc.en_A[n] ? twin.ph.Q_0 : hp.Q_A[n]
    state      = KarnoPlantModel.plant_state(s, Q_now, relay, plc.en_A[n], plc.en_G[n])

    return (state = state, time = t_step, sensors_end = d.time[n], filter_start = d.time[k_first],
            T_top_measured = d.T_top[n], T_top_filtered = twin.plant.tank.h(s_last, twin.pt)[1])
end


## 2. build_dynamics
"""
    build_dynamics(::Karno, o, digital_twin, sensors, forecasts) -> NamedTuple

The plant and its state at the step (FlexOPTi's `dynamics`, in `OX`):
- `plant`, `pt`, `ph`: the twin's plant and its tank and heat-pump parameters (`plant_from_digital_twin`)
- `state`, `time`: the plant state and its time, the step time `o.compute_datetime` (`estimate_plant_state`)
- `plc`: the PLC parameters at that time (`KarnoMPC.PLCParameters`: SP_sup, off1, off2)
- `held`: what the forecasts do not give, held over the horizon: the GSHP brine `T_src` [°C], the priority `geo` (the
  GSHP first) and the availabilities `avail_A`, `avail_G`
- `sensors_end`, `filter_start`, `T_top_measured`, `T_top_filtered`: for the log

The last sensor row must be at most 15 min before the step (`o.compute_datetime`) and not after it, and the flags of
`PLC_FLAGS` must be logged at that row (`check_plc_flags`).
"""
function build_dynamics(::Karno, o::O, digital_twin::Dict{String,Any}, sensors::Vector{Dict{String,Any}}, forecasts)
    twin = plant_from_digital_twin(digital_twin)

    # -- The loaders' tables of the sensor window --
    raw  = sensor_raw_table(sensors)
    check_plc_flags(raw)
    t0   = first(raw.UTC_DateTime)
    t1   = last(raw.UTC_DateTime) + Minute(5)                       # the grid ends at the last row
    d    = KarnoPlantModel.load_karno(raw, twin.ph; t0 = t0, t1 = t1, tsup = :trap)
    plc  = KarnoPlantModel.load_plc(raw; t0 = t0, t1 = t1)
    hp   = KarnoPlantModel.load_heat_pumps(raw; t0 = t0, t1 = t1)

    # -- The age of the sensors against the step, and the state at the step --
    t_step      = utc_datetime(o.compute_datetime)
    sensors_end = last(d.time)
    if sensors_end > t_step || t_step - sensors_end > Minute(15)
        error("Karno: the sensors end at $sensors_end, the step is at $t_step (they must end at most 15 min before it)")
    end
    est = estimate_plant_state(twin, d, plc, hp, t_step)

    # -- The PLC parameters and the held values: their last logged values --
    plc_parameters = KarnoMPC.PLCParameters(last_value(plc.SP_sup), last_value(plc.off1), last_value(plc.off2))
    held           = (T_src = last_value(hp.T_src), geo = plc.geo[end], avail_A = true, avail_G = true)

    return (plant = twin.plant, pt = twin.pt, ph = twin.ph, state = est.state, time = est.time, plc = plc_parameters,
            held = held, sensors_end = est.sensors_end, filter_start = est.filter_start,
            T_top_measured = est.T_top_measured, T_top_filtered = est.T_top_filtered)
end
