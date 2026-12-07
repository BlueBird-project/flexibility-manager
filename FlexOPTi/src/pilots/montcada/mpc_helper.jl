"""
    mpc_power_dynamics(digital_twin::Dict{String, Any}, mpc_step::Int; mode="heat")

Extracts HVAC power dynamics for the MPC problem from a digital twin.

# Arguments
- `digital_twin::Dict{String, Any}`  
  Dictionary containing the digital twin coefficients for energy use and temperature inputs.

- `mpc_step::Int`  
  Current MPC step. Used to extract initial conditions for temperature if `mpc_step == 1`.

- `mode::String = "heat"`  
  Mode of operation:
  - `"heat"` — extract heating power dynamics
  - `"cool"` — extract cooling power dynamics

# Returns
- `HVAC_map::Vector` — Coefficients for HVAC power contribution.
- `T_map::Vector` — Coefficients for temperature-dependent power contribution.
- `T_inputs::Vector` — Initial temperature inputs at `mpc_step`.
- `HVAC_inputs::Vector` — HVAC-related input values including intercept and number of active units.

# Description
This function maps the digital twin's HVAC energy model to the MPC step. It separates the contributions from HVAC power and room temperature changes, and handles initial conditions for temperature when starting the MPC horizon.
"""
function mpc_power_dynamics(digital_twin::Dict{String, Any}, mpc_step::Int, compute_datetime::Union{String,ZonedDateTime};
                              mode="heat")

    if mode  == "heat" 
        colInfoE = digital_twin["CoefsHVACEnergyHeatingColInfo"]
        power_linear_map = digital_twin["CoefsHVACEnergyHeating"]
    elseif mode  == "cool" 
        colInfoE = digital_twin["CoefsHVACEnergyCoolingColInfo"]
        power_linear_map = digital_twin["CoefsHVACEnergyCooling"]
    else
        throw(ArgumentError("Undefined mode $(mode). Choose between 'heat' or 'cool'."))
    end

    # Keep track of the order 
    colnames = getfield.(colInfoE, :name)

    priority = Dict(
        "intercept"       => 0,
        "ComfTempHeating" => 1,
        "ComfTempCooling" => 2,
        "nhvac"           => 3,
    )

    sortable = map(colnames) do name
        if haskey(priority, name)
            # fixed-order items come first
            "AAA_$(priority[name])"
        elseif startswith(name, "IncTemp_")
            n = parse(Int, split(name, "_")[2])
            # IncTemp come after, preserving numeric order
            "IncTemp_$(n + 100)"
        else
            error("Unexpected column name: $name")
        end
    end

    sorted, power_linear_map = reorder_labels(sortable, power_linear_map)

    keys_order = ["intercept", "ComfTempHeating", "ComfTempCooling", "nhvac"]
    HVAC_map = Dict(zip(keys_order, power_linear_map[1:4]))
    T_map    = power_linear_map[5:end]

    # Get the inputs 
    # Initial room temperature 
    if mpc_step == 1
        T_index = find_index_from_datetime(digital_twin["TransformedInputsTemperature"], compute_datetime)
        transformed_inputs = digital_twin["TransformedInputsTemperature"][T_index]
        T0_keys = collect(filter(x -> startswith(x, "AmbTemp") && endswith(x, "l1"), keys(transformed_inputs)))
        T0_val  = get.(Ref(transformed_inputs), T0_keys, missing)
        _, T_inputs = reorder_labels(T0_keys, T0_val)
    else
           T_inputs = Int[]
    end

    hvac_index = find_index_from_datetime(digital_twin["TransformedInputsHVACEnergy"], compute_datetime)
    # HVAC related
    HVAC_info = digital_twin["TransformedInputsHVACEnergy"][hvac_index + mpc_step - 1]
    intercept = HVAC_info["intercept"      ]
    Tbh       = HVAC_info["ComfTempHeating"]
    Tbc       = HVAC_info["ComfTempCooling"]
    Trefh     = HVAC_info["tempref_heating"]
    Trefc     = HVAC_info["tempref_cooling"]
    nHVAC     = HVAC_info["nhvac"          ]
   
    HVAC_inputs = Dict("intercept" => intercept,
                       "Trefh"     => Trefh, 
                       "Trefc"     => Trefc,
                       "Tbh"       => Tbh,
                       "Tbc"       => Tbc,
                       "nhvac"     => nHVAC
    )

    return HVAC_map, T_map, 
        T_inputs, HVAC_inputs
end

"""
    mpc_build_forecast_vector(forecast_json::Dict{String,Any}, forecast_map::Dict{Int,Int}, col_names::Vector{String}, mpc_step::Int)

Builds the forecast vector for the MPC model at a given step.

# Arguments
- `forecast_json::Dict{String,Any}`  
  Dictionary containing forecasted temperature inputs.

- `forecast_map::Dict{Int,Int}`  
  Mapping from forecast column indices to vector positions.

- `col_names::Vector{String}`  
  Names of the columns corresponding to forecast inputs.

- `mpc_step::Int`  
  MPC step for which the forecast vector is constructed.

# Returns
- `forecast_vector::Vector{Float64}` — Vector of forecasted input values for the MPC step.

# Description
This function converts the forecast JSON into a vector arranged according to the forecast map, ensuring the MPC receives forecasted inputs in the correct order.
"""
function mpc_build_forecast_vector(
        forecast_json::Dict{String,Any},
        forecast_map::Dict{Int,Int},
        col_names::Vector{String}, 
        mpc_step::Int)

    start_index = forecast_json["StartIndex"]

    forecast_dict = forecast_json["TransformedInputsTemperature"][start_index + mpc_step - 1]
    
    Nf = length(forecast_map)
    forecast_vector = zeros(Float64, Nf)

    for (col_idx, mapped_pos) in forecast_map
        name = col_names[col_idx]
        if haskey(forecast_dict, name)
            forecast_vector[mapped_pos] = forecast_dict[name]
        else
            error("Missing key '$name' in forecast keys")
        end
    end
    
    return forecast_vector 
end

"""
    mpc_extract_HVAC_info(digital_twin::Dict{String, Any}, backward=0::Int)

Extracts HVAC operating status and mode for rooms from the digital twin.

# Arguments
- `digital_twin::Dict{String, Any}`  
  Dictionary containing HVAC status information and room order.

- `backward::Int = 0`  
  Number of time steps behind the current MPC step to extract HVAC status.

# Returns
- `status::Vector{Bool}` — Boolean vector indicating whether each HVAC unit is active.
- `mode::Vector{Bool}` — Boolean vector indicating whether each HVAC unit is in heating/cooling mode (`true` if operating mode ≥ 3).

# Description
This function parses the HVAC status dictionary for the given step and returns structured vectors representing unit activity and mode for MPC constraints.
"""
function mpc_HVAC_info(digital_twin::Dict{String, Any}, backward=0::Int)

    # Warning the hvac with no power are already discarded in the json !

    # Helper function to extract the number
    extract_index(s) = parse(Int, split(s, "_")[end])

    # Get the room order
    room_order = digital_twin["CoefsTempHeatingRowNames"]
    # Extract the hvac of the current MPC step (backward = 1: one step before, -1: one step ahead)
    hvac_dict  = digital_twin["HVACStatus"][hvac_status_index(digital_twin) - backward]

    status = get.(Ref(hvac_dict), "PW_"     .* string.(extract_index.(room_order)), missing)
    mode   = get.(Ref(hvac_dict), "OpMode_" .* string.(extract_index.(room_order)), missing)

    return Float64.(status), Int.(mode .≤ 2) # status ∈ [0,1]: fraction of the step the HVAC was ON
end


"""
    hvac_status_index(digital_twin) -> Int

Index of the `HVACStatus` entry of the current MPC step: the one that ends with the
DT row matched to compute_datetime (`LastEndDateTime`).
"""
function hvac_status_index(digital_twin::Dict{String, Any})::Int
    idx = findfirst(d ->
        ZonedDateTime(d["end"]) == digital_twin["LastEndDateTime"],
        digital_twin["HVACStatus"]
    )
    isnothing(idx) && error("No HVACStatus entry ends at $(digital_twin["LastEndDateTime"]) (DT row of compute_datetime).")
    return idx
end


"""
    mpc_HVAC_status_horizon(digital_twin, Hu) -> Matrix{Float64}

HVAC status Φ (Hu × Nr, rooms in the row order) for the MPC steps k = 1:Hu,
read from the `HVACStatus` entries from the current step on.
If `HVACStatus` ends before the horizon, the last status is kept (with a warning).
"""
function mpc_HVAC_status_horizon(digital_twin::Dict{String, Any}, Hu::Int)::Matrix{Float64}

    n_ahead = length(digital_twin["HVACStatus"]) - hvac_status_index(digital_twin) # Entries after the current step
    n_ahead < Hu - 1 && @warn "HVACStatus covers $(n_ahead + 1) of the $Hu MPC steps; " *
                              "the last status is kept for the remaining steps."

    Φ = zeros(Hu, digital_twin["NumberRooms"])
    for k in 1:Hu
        status, _ = mpc_HVAC_info(digital_twin, -min(k - 1, n_ahead))
        Φ[k, :]   = status
    end

    return Φ
end


"""
    forecast_series(forecast_json, key, field, start_time, Hu) -> Vector{Float64}

Read `Hu` consecutive values of `field` in the list `forecast_json[key]` (entries with
"start" / "end"), starting from the entry matching `start_time`.
e.g. forecast_series(forecast_json, "NonHVACEnergyPredicted", "NonHVACEnergy", start_time, Hu)
"""
function forecast_series(forecast_json::Dict{String, Any}, key::String, field::String,
                         start_time::Union{String, ZonedDateTime}, Hu::Int)::Vector{Float64}
    haskey(forecast_json, key) || error("Missing '$key' in the forecasts (needed with use_pv = true).")
    list = forecast_json[key]
    idx  = find_index_from_datetime(list, start_time)
    idx + Hu - 1 ≤ length(list) || error("'$key' has $(length(list) - idx + 1) steps from $start_time, Hu = $Hu needed.")

    values  = [get(list[idx + k - 1], field, nothing) for k in 1:Hu]
    k_empty = findfirst(isnothing, values)
    isnothing(k_empty) || error("'$key' has no value of '$field' at $(list[idx + k_empty - 1]["start"]) (MPC step $k_empty).")

    return Float64.(values)
end


function transform_setpoint(SP, SP_part, input_dict, digital_twin)
        
    # Find the past operating modes
    op_modes = digital_twin["HVACStatus"]
    idx_op = hvac_status_index(digital_twin)

    idx = parse(Int, SP_part[2])
    if length(SP_part) ≥ 3
        lag = parse(Int, lstrip(SP_part[3],'l'))
        key = "AmbTemp_$(idx)_l$(lag+1)" # Temperature at the step before the setpoint (DT definition)
        idx_op = idx_op - lag 
    else
        key = "AmbTemp_$(idx)_l1"
    end

    T = input_dict[key]
    
    op_mode = op_modes[idx_op]["OpMode_$idx"]
    Φ       = op_modes[idx_op]["PW_$idx"] # HVAC status at the setpoint step

    # Setpoint transform (DT definition): Θ = (T_t-1 - SP)⋅Φ (cooling), (SP - T_t-1)⋅Φ (heating), 0 if inactive
    if (op_mode ≥ 3) & (SP - T - SENSITIVITY ≤ 0)
        return (T - SP) * Φ
    elseif (op_mode ≤ 2) & (SP - T + SENSITIVITY ≥ 0)
        return (SP - T) * Φ
    end

    return 0.0
end