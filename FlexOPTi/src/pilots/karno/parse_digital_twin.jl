# The digital twin of Karno: the file the dt writes after training (dt/Karno, `write_digital_twin_file`), the only thing
# FlexOPTi needs from the dt. The model is nonlinear, so the file cannot hold it as matrices (as the EWH pilot's state
# space): it names the equations, which FlexOPTi has as code (model/, `KarnoPlantModel`), gives every number they need,
# and carries a check that the dt's equations and FlexOPTi's copy give the same model (model/model_check.jl).
#
#   {
#     "metadata": {"model_id": "karno_e_jet", "model_type": "Grey-box nonlinear SDE", "description": "...",
#                  "version": "1.1.0", "time_unit": "hours", "created": "...Z",
#                  "training_windows": {"tank": [{"start": "...Z", "stop": "...Z"}, ...], "heat_pumps": [...]},
#                  "sources": {"tank_parameters": "HYW3u_ej_pars.csv", "heat_pump_parameters": "HP_pars.csv"}},
#     "model":    {"equations": "karno_e_jet", "equations_version": "1.0.0",
#                  "structure": {"n_hot": 1, "n_cold": 3, "thickness": true, "bypass": false, "conserving": true},
#                  "state_names": [...], "state_units": [...], "input_names": [...], "input_units": [...],
#                  "output_names": [...], "output_units": [...],
#                  "tank_parameters":      [{"name": "V_band", "value": 1.02, "unit": "m³", "info": "..."}, ...],
#                  "heat_pump_parameters": [{"name": "Q_min", "value": 12.0, "unit": "kW", "info": "..."}, ...]},
#     "check":    {... see model/model_check.jl ...}
#   }
#
# `metadata.version` is the version of this file format (FlexOPTi reads `KARNO_DIGITAL_TWIN_FILE_VERSION` only);
# `model.equations_version` that of the equations (FlexOPTi refuses another one: KarnoPlantModel.EQUATIONS_VERSION). The
# inputs and outputs are those of the tank model (KarnoPlantModel.INPUTS, OUTPUTS). Times in hours; each parameter has
# its unit.
#
# Sections: 1. reading and checking the file   2. the plant

## 1. Reading and checking the file
"Version of the digital twin file format this code reads (1.1.0: the check of the tank and the COP laws)."
const KARNO_DIGITAL_TWIN_FILE_VERSION = "1.1.0"

"""
    digital_twin_parameter_tuple(list) -> NamedTuple

A parameter list of the digital twin file ({name, value, unit, info}) as a NamedTuple of Float64, in the list's order.
"""
function digital_twin_parameter_tuple(list)
    names  = Tuple(Symbol(p["name"]) for p in list)
    values = Tuple(Float64(p["value"]) for p in list)
    if length(unique(names)) != length(names)
        error("Karno digital twin: a parameter is given twice in $(collect(names))")
    end
    return NamedTuple{names}(values)
end

"""
    parse_digital_twin(::Karno, o, digital_twin_file) -> Dict{String,Any}

The digital twin file (JSON, see the file header) as a dictionary, after checking it against the equations of
`KarnoPlantModel`:
1. the three parts `metadata`, `model` and `check`, and the version of the file format;
2. the equation set and its version, and the structure of the tank model (e_jet: one hot and three cold layers, the
   thickness state, heat-conserving, no bypass): the controller's NLP is written for its 10 states;
3. the names of the states, inputs and outputs of the tank model;
4. the parameters: every one the equations use is given, finite; ρc_p of the tank is the code's `RHO_CP`;
5. the check: the dt's open-loop run of the tank and its COP values, computed again through `KarnoPlantModel`
   (`check_digital_twin`); an error when a value differs by more than the file's tolerance.
The result of the check is added under "check_result" (ok, max_difference, worst, interval, n, start, tolerance).
"""
function parse_digital_twin(::Karno, o::O, digital_twin_file::String)::Dict{String,Any}
    twin   = Dict{String,Any}(JSON.parse(read(digital_twin_file, String)))
    source = "Karno digital twin $digital_twin_file"

    # -- 1. The three parts and the version of the file format --
    for key in ("metadata", "model", "check")
        if !haskey(twin, key)
            error("$source: no \"$key\"")
        end
    end
    if get(twin["metadata"], "version", "") != KARNO_DIGITAL_TWIN_FILE_VERSION
        error("$source: file format $(get(twin["metadata"], "version", "none")); FlexOPTi reads " *
              "$KARNO_DIGITAL_TWIN_FILE_VERSION (write the file again with dt/Karno/scripts/write_digital_twin.jl)")
    end
    model = twin["model"]

    # -- 2. The equations, their version and the structure of the tank model --
    if model["equations"] != KarnoPlantModel.EQUATIONS || model["equations_version"] != KarnoPlantModel.EQUATIONS_VERSION
        error("$source: the equations $(model["equations"]) $(model["equations_version"]); FlexOPTi has " *
              "$(KarnoPlantModel.EQUATIONS) $(KarnoPlantModel.EQUATIONS_VERSION)")
    end
    m = model["structure"]
    if !(m["n_hot"] == 1 && m["n_cold"] == 3 && m["thickness"] == true && m["conserving"] == true && m["bypass"] == false)
        error("$source: the controller needs the tank model e_jet (n_hot = 1, n_cold = 3, thickness, conserving, no " *
              "bypass), the file has $(Dict(m))")
    end
    tank_model = KarnoPlantModel.TankModel(n_hot = 1, n_cold = 3, thickness = true, bypass = false, conserving = true)

    # -- 3. The names of the states, inputs and outputs --
    expected = (state_names  = string.(KarnoPlantModel.state_names(tank_model)),
                input_names  = string.(collect(KarnoPlantModel.INPUTS)),
                output_names = string.(collect(KarnoPlantModel.OUTPUTS)))
    for (key, names) in pairs(expected)
        if string.(model[string(key)]) != names
            error("$source: $key $(model[string(key)]), the equations have $names")
        end
    end

    # -- 4. The parameters --
    pt = digital_twin_parameter_tuple(model["tank_parameters"])
    ph = digital_twin_parameter_tuple(model["heat_pump_parameters"])
    missing_tank = setdiff(KarnoPlantModel.required_parameters(tank_model), keys(pt))
    missing_hp   = setdiff(KarnoPlantModel.HEAT_PUMP_PARAMETERS, keys(ph))
    if !isempty(missing_tank) || !isempty(missing_hp)
        error("$source: parameters missing: tank $missing_tank, heat pumps $missing_hp")
    end
    if !all(isfinite, values(pt)) || !all(isfinite, values(ph))
        error("$source: a parameter is not finite")
    end
    if pt.rho_cp != KarnoPlantModel.RHO_CP
        error("$source: the tank's rho_cp $(pt.rho_cp) differs from the equations' RHO_CP $(KarnoPlantModel.RHO_CP)")
    end

    # -- 5. The check: the dt's values of the tank and the COP laws, computed again here --
    result = KarnoPlantModel.check_digital_twin(tank_model, pt, ph, twin["check"])
    if !result.ok
        error("$source: the check fails: $(result.worst) differs by $(result.max_difference) at value " *
              "$(result.interval) (tolerance $(result.tolerance)). The file's equations are not FlexOPTi's.")
    end
    twin["check_result"] = Dict{String,Any}(string(k) => v for (k, v) in pairs(result))
    return twin
end


## 2. The plant
"""
    plant_from_digital_twin(twin) -> NamedTuple

The plant of the twin (`KarnoPlantModel.Plant`: tank model, PLC relay, Hoval loop and heat pumps) from the parsed digital
twin (`parse_digital_twin`): `plant`, the `tank_model`, the tank parameters `pt` and the heat-pump parameters `ph`
(NamedTuples, in the file's order).
"""
function plant_from_digital_twin(twin::Dict{String,Any})
    model      = twin["model"]
    tank_model = KarnoPlantModel.TankModel(n_hot = 1, n_cold = 3, thickness = true, bypass = false, conserving = true)
    pt         = digital_twin_parameter_tuple(model["tank_parameters"])
    ph         = digital_twin_parameter_tuple(model["heat_pump_parameters"])
    plant      = KarnoPlantModel.Plant(tank_model, pt, ph)
    return (plant = plant, tank_model = tank_model, pt = pt, ph = ph)
end
