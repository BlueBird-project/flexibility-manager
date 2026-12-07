# The digital twin file: what the dt hands to the controller (FlexOPTi, pilot Karno) after training. FlexOPTi runs from
# this file alone. The model is nonlinear, so the file cannot hold it as matrices: it names the equations (FlexOPTi has
# them as code, a copy of this module's tank model and heat-pump laws), gives every number they need, and carries a
# check: an open-loop run of the tank and the COP laws on a grid of conditions, which FlexOPTi computes again through its
# copy and must reproduce. The closed loop (PLC relay, Hoval loop) is FlexOPTi's only: the dt trains its parameters.
#
# The format (JSON; time in hours, every parameter with its unit) is described in FlexOPTi's
# pilots/karno/parse_digital_twin.jl (the file) and pilots/karno/model/model_check.jl (the check).
#
# Two plant constants of this code go into the file as heat-pump parameters, so that FlexOPTi takes them from there:
# the ASHP flow while it runs `flow_A` = NOM_FLOW [m³/h] and the interval of the discrete Hoval law `hoval_step` = DT [h]
# (FlexOPTi's Hoval loop: κ = −ln(1 − γ)/hoval_step).
#
# Sections: 1. names, units and versions   2. parameter lists   3. the check   4. the file

export write_digital_twin_file


## 1. Names, units and versions
"Name of the equation set (FlexOPTi: KarnoPlantModel.EQUATIONS)."
const DIGITAL_TWIN_EQUATIONS = "karno_e_jet"

"Version of the equation set: a change of the equations here and in FlexOPTi goes with a new version."
const DIGITAL_TWIN_EQUATIONS_VERSION = "1.0.0"

"Version of the file format (1.1.0: the check of the tank and the COP laws; FlexOPTi: KARNO_DIGITAL_TWIN_FILE_VERSION)."
const DIGITAL_TWIN_FILE_VERSION = "1.1.0"

"Units of the tank model's inputs, in the order of `INPUTS` (H, T_sup, q, T_r, V_dist, sig, flow_A)."
const TANK_INPUT_UNITS = ("m³/h", "°C", "kW", "°C", "m³/h", "-", "m³/h")

"Unit of a tank state: the front position in m³, the log front thickness in log m³, the temperatures in °C."
state_unit(name::Symbol) = name == :x ? "m³" : name == :lw ? "log m³" : "°C"

"UTC DateTime as ISO 8601 with a trailing Z."
iso_utc(t::DateTime) = Dates.format(t, dateformat"yyyy-mm-ddTHH:MM:SS") * "Z"


## 2. Parameter lists
"""
    csv_units_and_info(csv) -> Dict{Symbol,Tuple{String,String}}

Unit and meaning of each parameter of a parameter file (written by `save_pars`: name, value, lower, upper, fit, "unit",
"info"), by name.
"""
function csv_units_and_info(csv::String)
    out = Dict{Symbol,Tuple{String,String}}()
    for (i, line) in enumerate(eachline(csv))
        if i == 1
            continue                                                # header
        end
        quoted = match(r"\"([^\"]*)\",\"([^\"]*)\"\s*$", line)      # the two quoted fields at the end
        if quoted === nothing
            error("csv_units_and_info: no quoted unit and info in line $i of $csv")
        end
        out[Symbol(strip(split(line, ',')[1], '"'))] = (quoted.captures[1], quoted.captures[2])
    end
    return out
end

"""
    parameter_list(values, units_and_info) -> Vector{NamedTuple}

The parameters `values` (a NamedTuple, in its order) as a list of (name, value, unit, info) for the file.
"""
function parameter_list(values::NamedTuple, units_and_info::Dict{Symbol,Tuple{String,String}})
    list = NamedTuple{(:name, :value, :unit, :info),Tuple{String,Float64,String,String}}[]
    for (name, value) in pairs(values)
        if !haskey(units_and_info, name)
            error("parameter_list: no unit for $name")
        end
        unit, info = units_and_info[name]
        push!(list, (name = string(name), value = Float64(value), unit = unit, info = info))
    end
    return list
end


## 3. The check
"""
    tank_check(model, pt, raw; start, hours) -> NamedTuple

The tank part of the check: an open-loop run of the mean equation of the tank model `model` (parameters `pt`) over
`hours` of logged 5-min inputs from `start` (UTC), with the state filter's mean step (`GreyBox.mean_step`: RK4 with
sub-steps of at most DT/20, as in the fits and in FlexOPTi's filter), from the prior of the first readings.

Working principle:
1. the logged inputs `INPUTS` of the check's intervals (`load_karno` from the day before, for the counters' differences);
2. the initial state x_0: the prior mean of the first readings T_top, T_bot (`initial_state`);
3. x_k = mean_step(x_{k−1}, u_k) for k = 1…n, the input u_k held over interval k, and the outputs y_k = observe(x_k);
4. the noise standard deviations of the SDE, σx (per state) and σy (per output).
An error when an input, a first reading or a result is missing (JSON has no NaN).
"""
function tank_check(model::TankModel, pt::NamedTuple, raw::AbstractDataFrame; start::DateTime, hours::Integer)
    # -- 1. The logged inputs of the check's intervals --
    d  = load_karno(raw; t0 = start - Day(1), t1 = start + Hour(hours), tsup = :trap)
    k0 = findfirst(==(start), d.time)
    if k0 === nothing
        error("tank_check: no sample at $start")
    end
    rows = k0:nrow(d)
    if length(rows) != 12 * hours
        error("tank_check: $(length(rows)) intervals from $start, expected $(12 * hours)")
    end
    inputs = NamedTuple{INPUTS}(Tuple(collect(d[rows, name]) for name in INPUTS))
    for name in INPUTS
        if any(isnan, inputs[name])
            error("tank_check: the input $name is missing in an interval from $start (choose another check day)")
        end
    end

    # -- 2. The initial state: the prior mean of the first readings --
    if isnan(d.T_top[k0]) || isnan(d.T_bot[k0])
        error("tank_check: T_top or T_bot missing at $start")
    end
    x0, _ = initial_state(model, d.T_top[k0], d.T_bot[k0])

    # -- 3. The run: one mean step per interval, then the outputs --
    sde      = tank_sde(model)
    names    = state_names(model)
    n_inputs = length(INPUTS)
    hmax     = DT / 20                                              # the fits' and FlexOPTi's sub-step
    n        = length(rows)
    states   = Matrix{Float64}(undef, n, length(names))
    outputs  = Matrix{Float64}(undef, n, length(OUTPUTS))
    x        = x0
    for k in 1:n
        u             = SVector{n_inputs}(ntuple(j -> inputs[j][k], n_inputs))     # held over interval k
        x             = GreyBox.mean_step(sde, x, u, pt, DT, hmax)
        states[k, :]  = x
        outputs[k, :] = sde.h(x, pt)
    end
    if any(isnan, states) || any(isnan, outputs)
        error("tank_check: a NaN in the run from $start")
    end

    # -- 4. The block of the file --
    return (interval_h    = DT,
            hmax_h        = hmax,
            initial_state = collect(x0),
            inputs        = inputs,
            states        = NamedTuple{Tuple(names)}(Tuple(states[:, j] for j in eachindex(names))),
            outputs       = NamedTuple{OUTPUTS}(Tuple(outputs[:, j] for j in eachindex(OUTPUTS))),
            sigma_x       = collect(sde.σx(pt)),
            sigma_y       = collect(sde.σy(pt)))
end

"""
    heat_pump_check(ph) -> NamedTuple

The heat-pump part of the check: the COP laws with the parameters `ph` on a grid of operating conditions, every 5 °C
and 10 kW (ASHP `cop_ashp`: supply 30–50 °C, air −10–20 °C, heat 0–40 kW; GSHP `cop_gshp`: brine 0–20 °C, supply
30–50 °C), and the heat capacity flow of the running ASHP `MCP_A` = NOM_FLOW × RHO_CP [kW/K].
"""
function heat_pump_check(ph::NamedTuple)
    # -- The ASHP: every combination of supply, air and heat --
    ashp_points = [(T_sup, T_air, Q) for T_sup in 30.0:5.0:50.0 for T_air in -10.0:5.0:20.0 for Q in 0.0:10.0:40.0]
    T_sup_A     = [point[1] for point in ashp_points]
    T_air_A     = [point[2] for point in ashp_points]
    Q_A         = [point[3] for point in ashp_points]

    # -- The GSHP: every combination of brine and supply --
    gshp_points = [(T_src, T_sup) for T_src in 0.0:5.0:20.0 for T_sup in 30.0:5.0:50.0]
    T_src_G     = [point[1] for point in gshp_points]
    T_sup_G     = [point[2] for point in gshp_points]

    return (ashp  = (T_sup = T_sup_A, T_air = T_air_A, Q = Q_A, cop = cop_ashp.(T_sup_A, T_air_A, Q_A, Ref(ph))),
            gshp  = (T_src = T_src_G, T_sup = T_sup_G, cop = cop_gshp.(T_src_G, T_sup_G, Ref(ph))),
            mcp_A = MCP_A)
end

"""
    digital_twin_check(model, pt, ph, raw; start, hours = 24, tolerance = 1e-6) -> NamedTuple

The check block of the file: the tank's open-loop run over `hours` of the raw table `raw` from `start` (`tank_check`)
and the COP laws on their grid (`heat_pump_check`), so that a copy of the equations on another machine reproduces every
value to rounding (within `tolerance`).
"""
function digital_twin_check(model::TankModel, pt::NamedTuple, ph::NamedTuple, raw::AbstractDataFrame; start::DateTime,
                            hours::Integer = 24, tolerance::Real = 1e-6)
    return (description = "The dt's tank model (open-loop run of its mean equation over $hours h of logged inputs from " *
                          "$(iso_utc(start)), from the prior of the first readings) and its COP laws (on a grid of " *
                          "conditions); FlexOPTi computes them again and must reproduce every value.",
            start       = iso_utc(start),
            tolerance   = Float64(tolerance),
            tank        = tank_check(model, pt, raw; start = start, hours = hours),
            heat_pumps  = heat_pump_check(ph))
end


## 4. The file
"""
    write_digital_twin_file(file, raw; tank_csv, hp_csv, tank_parameters, training_windows, check_start,
                            check_hours = 24) -> file

Write the digital twin file of the trained model: the tank model e_jet (one hot and three cold layers, the thickness
state, heat-conserving) with the parameters of `tank_csv` (on the table `tank_parameters`, as the scripts load them),
the heat-pump parameters of `hp_csv` plus `flow_A` and `hoval_step` (see the file header), and the check: the tank's
open-loop run over `check_hours` of the raw table `raw` from `check_start` and the COP laws (`digital_twin_check`).

`training_windows`: the data the parameters were fitted on, a NamedTuple `(tank = [(start, end), …], heat_pumps = […])`
of DateTime pairs (UTC), for the record.
"""
function write_digital_twin_file(file::String, raw::AbstractDataFrame; tank_csv::String, hp_csv::String, tank_parameters,
                                 training_windows, check_start::DateTime, check_hours::Integer = 24)
    # -- The model and its parameters, as the scripts load them --
    model = TankModel(n_hot = 1, n_cold = 3, thickness = true, bypass = false, conserving = true)
    pt    = parvalues(set_values(check_parameters(model, tank_parameters), load_values(tank_csv); verbose = false))
    tab   = load_values(hp_csv)
    names = [Symbol(strip(split(line, ',')[1], '"')) for (i, line) in enumerate(eachline(hp_csv)) if i > 1]
    ph    = NamedTuple{Tuple(names)}(Tuple(tab[n] for n in names))

    # -- Units and meanings: the tank's from its table, the heat pumps' from their file, the two constants' here --
    tank_info = Dict{Symbol,Tuple{String,String}}(p.name => (p.unit, p.info) for p in tank_parameters.pars)
    hp_info   = csv_units_and_info(hp_csv)
    hp_info[:flow_A]     = ("m³/h", "ASHP flow while on (the dt's NOM_FLOW)")
    hp_info[:hoval_step] = ("h", "interval of the discrete Hoval law: gamma is per this step (the dt's DT)")
    ph_file   = merge(ph, (flow_A = NOM_FLOW, hoval_step = DT))

    # -- The file --
    windows(list) = [(start = iso_utc(a), stop = iso_utc(b)) for (a, b) in list]
    names_states  = state_names(model)
    twin = (metadata = (model_id    = DIGITAL_TWIN_EQUATIONS,
                        model_type  = "Grey-box nonlinear SDE",
                        description = "Karno: buffer tank (front model e_jet: 1 hot and 3 cold layers, heat-conserving), " *
                                      "ASHP (Hoval law, Carnot COP with a load term) and GSHP (on/off, affine COP)",
                        version     = DIGITAL_TWIN_FILE_VERSION,
                        time_unit   = "hours",
                        created     = iso_utc(floor(Dates.now(Dates.UTC), Second)),
                        training_windows = (tank = windows(training_windows.tank),
                                            heat_pumps = windows(training_windows.heat_pumps)),
                        sources     = (tank_parameters = basename(tank_csv), heat_pump_parameters = basename(hp_csv))),
            model    = (equations            = DIGITAL_TWIN_EQUATIONS,
                        equations_version    = DIGITAL_TWIN_EQUATIONS_VERSION,
                        structure            = (n_hot = 1, n_cold = 3, thickness = true, bypass = false, conserving = true),
                        state_names          = string.(names_states),
                        state_units          = state_unit.(names_states),
                        input_names          = string.(collect(INPUTS)),
                        input_units          = collect(TANK_INPUT_UNITS),
                        output_names         = string.(collect(OUTPUTS)),
                        output_units         = ["°C", "°C", "°C"],
                        tank_parameters      = parameter_list(pt, tank_info),
                        heat_pump_parameters = parameter_list(ph_file, hp_info)),
            check    = digital_twin_check(model, pt, ph_file, raw; start = check_start, hours = check_hours))
    write(file, JSON.json(twin; pretty = true))
    return file
end
