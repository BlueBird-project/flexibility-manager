# The check of the digital twin file: the dt's equations and this copy of them must give the same model.
#
# The dt trains the tank model (an SDE) and the heat-pump laws; FlexOPTi has the same equations as code (tank_model.jl,
# heat_pumps.jl, and the state filter's `mean_step`) and runs them inside its own closed loop (plc.jl, twin.jl: the PLC
# relay and the Hoval loop, which exist only here). The file therefore checks the code that exists in both places:
#   - the tank: a 24-h open-loop run of the mean equation on logged inputs, from the prior of the first readings, with
#     `mean_step` (RK4, as the state filter propagates the state); the states and the outputs (`observe`) after every
#     interval, and the noise standard deviations of the SDE (σx, σy);
#   - the heat pumps: the COP laws (`cop_ashp`, `cop_gshp`) on a grid of operating conditions, and the heat capacity flow
#     of the ASHP `mcp_A`.
# FlexOPTi runs the same inputs through this code and compares value by value. The file is refused when a value differs
# by more than the file's tolerance: then the file's parameters, read by the dt's code, do not give the model FlexOPTi
# would control with. Not covered here: the sensor loaders (load_karno, load_plc, load_heat_pumps), also copies of the
# dt's; the one-step check of the pilot covers them (dt/Karno/scripts/pilot_karno_one_step.jl).
#
# The check block of the digital twin file (JSON; times in hours, temperatures in °C, heat in kW):
#
#   "check": {
#     "description": "...",
#     "start":       "2026-11-06T00:00:00Z",              the first interval of the tank run (UTC; for the log only)
#     "tolerance":   1e-6,                                largest absolute difference accepted, any value
#     "tank": {
#       "interval_h":    0.0833333333333333,              length of every interval [h]
#       "hmax_h":        0.0041666666666666666,           longest RK4 sub-step of `mean_step` [h]
#       "initial_state": [...],                           the states at the start, in the order of state_names
#       "inputs":        {"H": [...], ...},               one value per interval, held over it (the names of INPUTS)
#       "states":        {"x": [...], ...},               after every interval (the names of state_names)
#       "outputs":       {"T_top": [...], ...},           `observe` of the states after every interval (names of OUTPUTS)
#       "sigma_x":       [...],                           diffusion standard deviations, in the order of state_names
#       "sigma_y":       [...]                            observation noise standard deviations, in the order of OUTPUTS
#     },
#     "heat_pumps": {
#       "ashp":  {"T_sup": [...], "T_air": [...], "Q": [...], "cop": [...]},    cop_ashp at each point
#       "gshp":  {"T_src": [...], "T_sup": [...], "cop": [...]},                cop_gshp at each point
#       "mcp_A": 3.30885                                                         flow_A × RHO_CP [kW/K]
#     }
#   }
#
# Sections: 1. comparing   2. the tank   3. the heat pumps   4. the check

export check_digital_twin


## 1. Comparing
"""
    largest_difference(worst, name, mine, theirs) -> NamedTuple

The worst difference so far `worst` (difference, output, interval), updated with the values `mine` (this code) against
`theirs` (the file) of the output `name`. A NaN on either side counts as an infinite difference. An error when the two
have different lengths.
"""
function largest_difference(worst::NamedTuple, name::String, mine::AbstractVector, theirs::AbstractVector)
    if length(mine) != length(theirs)
        error("check of the digital twin: $name has $(length(theirs)) values in the file, $(length(mine)) here")
    end
    for i in eachindex(mine, theirs)
        difference = abs(mine[i] - theirs[i])
        if isnan(difference)
            difference = Inf                                        # a NaN on either side fails the check
        end
        if difference > worst.difference
            worst = (difference = difference, output = name, interval = i)
        end
    end
    return worst
end

"The values of `name` in the dictionary `block` of the check, as Float64."
check_values(block::AbstractDict, name) = Float64.(block[string(name)])


## 2. The tank
"""
    run_tank_check(tank_model, pt, tank) -> (states, outputs)

The tank run of the check block `tank` through this code: from the file's initial state, one `mean_step` of the tank's
mean equation (`tank_sde`, parameters `pt`) per interval with the interval's inputs held, then `observe`. Gives the
states (one column per state of `state_names`) and the outputs (one column per output of `OUTPUTS`) after every
interval.
"""
function run_tank_check(tank_model::TankModel, pt::NamedTuple, tank::AbstractDict)
    sde      = tank_sde(tank_model)
    n_states = length(state_names(tank_model))
    n_inputs = length(INPUTS)
    Δt       = Float64(tank["interval_h"])
    hmax     = Float64(tank["hmax_h"])

    # -- The initial state and the inputs --
    initial = Float64.(tank["initial_state"])
    if length(initial) != n_states
        error("check of the digital twin: the initial state has $(length(initial)) values, the tank model $n_states states")
    end
    inputs = [check_values(tank["inputs"], name) for name in INPUTS]             # one vector per input, INPUTS order
    n      = length(inputs[1])
    for (name, values) in zip(INPUTS, inputs)
        if length(values) != n
            error("check of the digital twin: the input $name has $(length(values)) values, $(INPUTS[1]) has $n")
        end
    end

    # -- The run: one mean step per interval, then the outputs --
    states  = Matrix{Float64}(undef, n, n_states)
    outputs = Matrix{Float64}(undef, n, length(OUTPUTS))
    x       = SVector{n_states}(initial)
    for k in 1:n
        u             = SVector{n_inputs}(ntuple(j -> inputs[j][k], n_inputs))     # held over the interval
        x             = mean_step(sde, x, u, pt, Δt, hmax)
        states[k, :]  = x
        outputs[k, :] = sde.h(x, pt)
    end
    return (states = states, outputs = outputs)
end


## 3. The heat pumps
"""
    heat_pump_check_values(ph, heat_pumps) -> NamedTuple

The heat-pump values of the check block `heat_pumps` through this code (parameters `ph`): the ASHP COP and the GSHP COP
at the block's points, and the heat capacity flow of the ASHP.
"""
function heat_pump_check_values(ph::NamedTuple, heat_pumps::AbstractDict)
    ashp  = heat_pumps["ashp"]
    gshp  = heat_pumps["gshp"]
    cop_A = cop_ashp.(check_values(ashp, :T_sup), check_values(ashp, :T_air), check_values(ashp, :Q), Ref(ph))
    cop_G = cop_gshp.(check_values(gshp, :T_src), check_values(gshp, :T_sup), Ref(ph))
    return (cop_ashp = cop_A, cop_gshp = cop_G, mcp_A = mcp_A(ph))
end


## 4. The check
"""
    check_digital_twin(tank_model, pt, ph, check) -> NamedTuple

Run the check block `check` of the digital twin file (a parsed JSON dictionary, see the file header) through this code,
with the file's tank parameters `pt` and heat-pump parameters `ph`, and compare with the dt's values.

Working principle:
1. the tank: `run_tank_check`; every state and every output after every interval against the file's, and the noise
   standard deviations σx, σy against the file's;
2. the heat pumps: `heat_pump_check_values`; the two COPs at every point and `mcp_A` against the file's;
3. the largest absolute difference over all of them.

Gives `ok` (every difference within `check["tolerance"]`, none NaN), `max_difference`, the `worst` value (its name, e.g.
"state T1", "output T_top", "cop_ashp") and its `interval` (1-based; the point for the heat pumps), the number of tank
intervals `n` and the `start` of the tank run.
"""
function check_digital_twin(tank_model::TankModel, pt::NamedTuple, ph::NamedTuple, check::AbstractDict)
    worst = (difference = 0.0, output = "", interval = 0)

    # -- 1. The tank: states, outputs, noise --
    tank = check["tank"]
    run  = run_tank_check(tank_model, pt, tank)
    for (j, name) in enumerate(state_names(tank_model))
        worst = largest_difference(worst, "state $name", run.states[:, j], check_values(tank["states"], name))
    end
    for (j, name) in enumerate(OUTPUTS)
        worst = largest_difference(worst, "output $name", run.outputs[:, j], check_values(tank["outputs"], name))
    end
    worst = largest_difference(worst, "sigma_x", collect(σx(tank_model, pt)), Float64.(tank["sigma_x"]))
    worst = largest_difference(worst, "sigma_y", collect(σy(tank_model, pt)), Float64.(tank["sigma_y"]))

    # -- 2. The heat pumps: COP laws, heat capacity flow --
    heat_pumps = check["heat_pumps"]
    mine       = heat_pump_check_values(ph, heat_pumps)
    worst      = largest_difference(worst, "cop_ashp", mine.cop_ashp, check_values(heat_pumps["ashp"], :cop))
    worst      = largest_difference(worst, "cop_gshp", mine.cop_gshp, check_values(heat_pumps["gshp"], :cop))
    worst      = largest_difference(worst, "mcp_A", [mine.mcp_A], [Float64(heat_pumps["mcp_A"])])

    # -- 3. The verdict --
    tolerance = Float64(check["tolerance"])
    return (ok = worst.difference <= tolerance, max_difference = worst.difference, worst = worst.output,
            interval = worst.interval, n = size(run.states, 1), start = get(check, "start", ""), tolerance = tolerance)
end
