"""
    mpc_update_montcada(o::O, ox::OX)

Builds and solves a Model Predictive Control (MPC) optimization problem
for building temperature and HVAC power management.

# Arguments
- `o::O` — MPC options and configuration, including control horizon,
  solver selection, MILP settings, objective parameters, output file name,
  and optional start datetime.

- `ox::OX` — MPC execution context containing:
  - Digital twin model parameters,
  - Sensor measurements,
  - Forecast data,
  - Operational constraints,
  - Initial state information.

# Returns
- `oy::Dict{Symbol,Any}` — Dictionary containing MPC optimization results:

  ## Objective & Status
  - `:OPT_cost` — Optimal objective value. With `o.soft_temperature == true`
    this includes the comfort-violation penalty, so it is not a monetary cost.
  - `:OPT_energy_cost` — Energy cost alone, always comparable across runs.
  - `:OPT_status` — Solver termination status.
  - `:o` — MPC options used.
  - `:ox` — MPC execution context.

  ## Temperature & Setpoints
  - `:T` — Predicted room temperatures over the horizon (Hu × Nr).
  - `:SP` — Raw HVAC temperature setpoints (Hu × Nr).
  - `:SP_transformed` — Transformed setpoints Θ = a⋅Φ⋅(T_prev - SP) (cooling) or a⋅Φ⋅(SP - T_prev) (heating), in K (Hu × Nr).
  - `:SP_active` — Binary activation matrix for setpoints (Hu × Nr).

  ## Power & Energy
  - `:p_HVAC` — Total HVAC electrical power consumption.
  - `:p_grid` — Power purchased from the grid.
  - `:PVused` — PV power used.
  - `:PVcurt` — PV power curtailed.

  ## Hybrid Mode & Thermal Contributions
  - `:balance_heat` — Binary heating balance indicator per time step.
  - `:balance_cool` — Binary cooling balance indicator per time step.
  - `:Tbh` — Heating-related temperature driving term.
  - `:Tbc` — Cooling-related temperature driving term.

  ## Comfort Violations
  - `:T_slack` — Temperature band violation per step and room (Hu × Nr), in K.
    Compare `:T` against the bounds to see the direction of a violation.

  A zero matrix when `o.soft_temperature == false`, since the bounds are then
  enforced as hard constraints.

# Description
This function constructs and solves a full hybrid MPC optimization model
for multi-room HVAC control. The formulation includes:

- Temperature state dynamics for both heating and cooling modes,
- Hybrid HVAC mode switching (MILP formulation),
- Setpoint activation logic via Big-M constraints,
- HVAC electrical power dynamics based on thermal response,
- PV and grid power balance constraints,
- Transformer and operational bounds,
- Optional soft temperature bounds (`o.soft_temperature`), where comfort
  violations are penalised in the objective rather than forbidden,
- Time-of-Use (ToU) energy cost minimization objective.

The optimization problem is solved using the selected solver,
and structured results are returned for downstream analysis,
logging, or actuation.
"""
function mpc_update(::Montcada, o::O, ox::OX,
                    oy_prev::Union{Dict{Symbol,Any}, Nothing} = nothing)::Dict{Symbol, Any}

    digital_twin  = ox.digital_twin
    sensors_json  = ox.sensors
    forecast_json = ox.forecast

    Hu = o.Hu
    Δt = digital_twin["DeltaTimeInHours"] 
    Nr = digital_twin["NumberRooms"     ]   

    threshold = fld(Nr,2) + 1 # Majority threshold
    o.warm_start && @warn "warm_start is not supported by the Montcada pilot and is ignored."
    # Use compute_datetime from options if provided, otherwise use current time
    if o.compute_datetime !== nothing
        mpc_start_time = o.compute_datetime
    else
        # Format current time with timezone to match expected format
        mpc_start_time = ZonedDateTime(Dates.now())
    end

    # Miscelanous 
    # TODO : Change transformer limits with real values 
    transformer_lim = 1e8
    P_max_total = 1e8

    # PV and rest of the building consumption [W] (forecasts in energy per step [Wh])
    if o.use_pv
        PV     = forecast_series(forecast_json, "PVEnergyPredicted",      "PVEnergyPredicted", mpc_start_time, Hu) .* 1000 ./ Δt # PV in kWh
        p_rest = forecast_series(forecast_json, "NonHVACEnergyPredicted", "NonHVACEnergy",     mpc_start_time, Hu) ./ Δt         # in Wh
    else
        PV     = zeros(Hu) # No PV used
        p_rest = zeros(Hu) # Rest of the building consumption not accounted
    end

    # Market prices, one per MPC step (see fetch_market_prices)
    ToU_price = ox.prices

    # If MILP then the operating mode is a decision variable
    hvac_status, h = mpc_HVAC_info(digital_twin)
    hvac_status = mpc_HVAC_status_horizon(digital_twin, Hu) # Φ per MPC step (Hu × Nr)
    power_mode = Int.(sum(h) > threshold) |> x -> fill(x, Hu)
    @info "Energy model: $(power_mode[1] == 1 ? "heating" : "cooling") ($(round(Int, sum(h))) of $Nr rooms in heating mode)."
    h = repeat(h', Hu)

    model = initialize_model(o)

    # Asset constraints
    constraints = ox.constraints
    T_low   = constraints[:T_low  ]
    T_high  = constraints[:T_high ]
    p_low   = constraints[:p_low  ]
    p_high  = constraints[:p_high ]
    SP_low  = constraints[:SP_low ]
    SP_high = constraints[:SP_high]

    # Decision Variables
    if o.soft_temperature
        # Soft comfort band: T may leave [T_low, T_high], at a price (see objective).
        # One slack per room and step — a room cannot breach both bounds at once,
        # so a single symmetric variable covers either direction. It must stay
        # per-room: a shared slack would be paid for once and then widen the band
        # for every room at every step for free.
        @info "Temperature constraints: SOFT — band [$(round(T_low - KELVIN_OFFSET, digits=2)), " *
              "$(round(T_high - KELVIN_OFFSET, digits=2))] °C penalised at $(o.slack_penalty) W/K × peak price."
        T_min, T_max = KELVIN_OFFSET + 0.0, KELVIN_OFFSET + 50.0 # Physical range [K], keeps the big-M below finite
        @variable(model, T_min ≤     T[k=1:Nr*Hu] ≤ T_max         ) # Room temperature
        @variable(model, 0      ≤    s[k=1:Nr*Hu]                 ) # Comfort violation [K]
        @constraint(model, T .≥ T_low  .- s)
        @constraint(model, T .≤ T_high .+ s)
    else
        @info "Temperature constraints: HARD — band [$(round(T_low - KELVIN_OFFSET, digits=2)), " *
              "$(round(T_high - KELVIN_OFFSET, digits=2))] °C enforced; the solve fails if it cannot be met."
        T_min, T_max = T_low, T_high
        @variable(model, T_low ≤     T[k=1:Nr*Hu] ≤ T_high       ) # Room temperature
    end
    @variable(model, p_low  ≤ p_HVAC[k=1:Hu   ] ≤ p_high         ) # Room power consumption
    @variable(model, SP_low ≤     SP[k=1:Nr*Hu] ≤ SP_high        ) # HVAC temperature setpoint
    @variable(model, 0      ≤ p_grid[k=1:Hu   ] ≤ transformer_lim) # Power bought from the grid (no export: extra PV is curtailed)
    @variable(model, 0      ≤ PVused[k=1:Hu   ] ≤ PV[k]          ) # PV used
    @variable(model, 0      ≤ PVcurt[k=1:Hu   ] ≤ PV[k]          ) # PV curtailed

    @variable(model, bh[k=1:Hu], Bin)   # Balance cool
    @variable(model, bc[k=1:Hu], Bin)   # Balance heat

    # PV constraints and grid
    @constraint(model, PVused .+ PVcurt .== PV)
    @constraint(model, p_grid .+ PVused .== p_HVAC .+ p_rest)

    ## Transformation of the setpoints 
    @variable(model, SP_transformed[1:Nr*Hu])  # Θ = a⋅Φ⋅(T_prev - SP) cooling, a⋅Φ⋅(SP - T_prev) heating [K]
    @variable(model, a[1:Nr*Hu], Bin)          # a = 1 ⇒ setpoint active | a = 0 ⇒ Θ = 0

    # MILP horizon: binaries only on the first milp_horizon steps, relaxed to [0,1] for the rest
    # (0 = full LP, Hu = full MILP). Only the first step is applied, the rest is a relaxed forecast.
    milp_steps = clamp(o.milp_horizon, 0, Hu)
    for k in milp_steps+1:Hu
        for v in [bh[k]; bc[k]; a[(k-1)*Nr+1 : k*Nr]] # a of step k (same order as SP_transformed)
            unset_binary(v)
            set_lower_bound(v, 0.0)
            set_upper_bound(v, 1.0)
        end
    end










    # Get the previous temperatures
    inputs = digital_twin["TransformedInputsTemperature"]
    inputs_data_idx = find_index_from_datetime(inputs, mpc_start_time)
    # Select only the 1 lag ambient temperature
    prev_temp = filter(inputs[inputs_data_idx]) do (k,v)
                    startswith(k,"AmbTemp") && endswith(k, "l1")
                end
    prev_temp = [kv[2] for kv in sort(collect(prev_temp); by = kv -> parse(Int, match(r"AmbTemp_(\d+)_l1", kv[1]).captures[1]))]

    SP_mat = reshape(SP, Nr, Hu)'
    T_mat_full = reshape(T, Nr, Hu)'
    a_mat_full = reshape(a, Nr, Hu)'

    # Big-M of the activation constraints, smallest valid value: |SP - T_prev ± SENSITIVITY| ≤ M
    # for SP ∈ [SP_low, SP_high] and T_prev ∈ [T_min, T_max] (or the measured prev_temp at step 1)
    M = max(SP_high - min(T_min, minimum(prev_temp)), max(T_max, maximum(prev_temp)) - SP_low) + SENSITIVITY

    ## Select the right domain
    # For itereation 1 use the known previous temperature
    @constraint(model, SP_mat[1,:] .- prev_temp .- SENSITIVITY .≤  M*h[1,:]        .+ M*(1 .- a_mat_full[1,:])) # Cooling mode
    @constraint(model, SP_mat[1,:] .- prev_temp .+ SENSITIVITY .≥ -M*(1 .- h[1,:]) .- M*(1 .- a_mat_full[1,:])) # Heating mode
    # For itereation ≥ 2 use the decision temperature
    @constraint(model, [i=2:Hu], SP_mat[i,:] .- T_mat_full[i-1,:] .- SENSITIVITY .≤  M*h[i,:]        .+ M*(1 .- a_mat_full[i,:])) # Cooling mode
    @constraint(model, [i=2:Hu], SP_mat[i,:] .- T_mat_full[i-1,:] .+ SENSITIVITY .≥ -M*(1 .- h[i,:]) .- M*(1 .- a_mat_full[i,:])) # Heating mode
    # Reverse implication (a = 0 ⇒ setpoint inactive) so that a is fully determined by SP and T
    @constraint(model,           SP_mat[1,:] .- prev_temp         .- SENSITIVITY .≥ -M*h[1,:]        .- M*a_mat_full[1,:]) # Cooling mode
    @constraint(model,           SP_mat[1,:] .- prev_temp         .+ SENSITIVITY .≤  M*(1 .- h[1,:]) .+ M*a_mat_full[1,:]) # Heating mode
    @constraint(model, [i=2:Hu], SP_mat[i,:] .- T_mat_full[i-1,:] .- SENSITIVITY .≥ -M*h[i,:]        .- M*a_mat_full[i,:]) # Cooling mode
    @constraint(model, [i=2:Hu], SP_mat[i,:] .- T_mat_full[i-1,:] .+ SENSITIVITY .≤  M*(1 .- h[i,:]) .+ M*a_mat_full[i,:]) # Heating mode

    # Select the right control law (DT definition): Θ = a⋅Φ⋅ΔT with
    #   ΔT = T_prev - SP (cooling) or SP - T_prev (heating), T_prev = temperature at the step before
    # a⋅ΔT is written as the McCormick envelope with ΔT ∈ [ΔT_low, ΔT_high] (exact for a ∈ {0,1}),
    # then multiplied by the HVAC status Φ ≥ 0 (data), so that Θ = 0 when the HVAC is off.
    T_prev_mat = [k == 1 ? AffExpr(prev_temp[r]) : 1.0 * T_mat_full[k-1, r] for k in 1:Hu, r in 1:Nr] # Hu × Nr
    sgn_mat    = 1 .- 2 .* h                                                  # +1 cooling, -1 heating
    ΔT         = reshape((sgn_mat .* (T_prev_mat .- SP_mat))', :)             # Same order as SP_transformed
    Φ_vec      = reshape(hvac_status', :)

    T_prev_low  = min(T_min, minimum(prev_temp))
    T_prev_high = max(T_max, maximum(prev_temp))
    ΔT_low      = min(T_prev_low  - SP_high, SP_low  - T_prev_high) # Valid in both modes
    ΔT_high     = max(T_prev_high - SP_low,  SP_high - T_prev_low )

    @constraint(model, SP_transformed .≤  Φ_vec .* (a .* ΔT_high)               )
    @constraint(model, SP_transformed .≥  Φ_vec .* (a .* ΔT_low )               )
    @constraint(model, SP_transformed .≤  Φ_vec .* (ΔT .- (1 .- a) .* ΔT_low )  )
    @constraint(model, SP_transformed .≥  Φ_vec .* (ΔT .- (1 .- a) .* ΔT_high)  )
    # Same with indicator constraints
    # @constraint(model,  a .⇒{SP_transformed .== SP})
    # @constraint(model, ¬a .⇒{SP_transformed .== 0})


    # Batch dynamics 
    #function dynamics_constraints!(model, ox, power_mode)
        # Each room evolves with the model of its own operation mode (DT definition)
        Mr  = ox.dynamics["room"].M
        Ξr  = ox.dynamics["room"].Ξ
        Ψr  = ox.dynamics["room"].Ψ
        ξ1  = ox.dynamics["room"].ξ1
        Δ   = ox.dynamics["room"].Δ

        Mdyn = 1000 # Big-M
        h_vec = reshape(h', :)
        # @constraint(model, T - Ξh * SP_transformed - Mh * ξ1 - Ψh * Δ .≤   Mdyn *   h_vec      )  # Heating Mode 
        # @constraint(model, T - Ξh * SP_transformed - Mh * ξ1 - Ψh * Δ .≥ - Mdyn *   h_vec      )  # Heating Mode 
        # @constraint(model, T - Ξc * SP_transformed - Mc * ξ1 - Ψc * Δ .≤   Mdyn *  (1 .- h_vec))  # Colling Mode 
        # @constraint(model, T - Ξc * SP_transformed - Mc * ξ1 - Ψc * Δ .≥ - Mdyn *  (1 .- h_vec))  # Colling Mode

        @constraint(model, T - Ξr * SP_transformed - Mr * ξ1 - Ψr * Δ .==   0      )
        # Todo : We want the dynamic to evolve first according to the real mode, but then to switch all to the majority mode
        #TODO : Make sure the heating cooling mode is logical. If wrong mode for someone, change the mode

        # selecta = 37
        # count   = 1
        # for i in 1:size(Mc, 2)
        #     if Mc[selecta, i] != 0
        #         @printf("%-5d | %-5d | %10.5f | %10.5f\n", count, i, Mc[selecta, i], ξ1[i])
        #         count += 1 
        #     end
        # end

        # println("-------------------------------------------")

        # for i in 1:size(Ψc, 2)
        #     if Ψc[selecta, i] != 0
        #         @printf("%-5d | %-5d | %10.5f | %10.5f\n", count, i, Ψc[selecta, i], Δ[i])
        #         count += 1 
        #     end
        # end

        #return nothing
    #end

    #dynamics_constraints!(model, ox, power_mode)

    ################
    ### debugging ##
    ################
    # Debug function 
    # function fake_setpoints(jsonfile::String, Hu::Int, Nr::Int)
    
    #     data = JSON.parse(read(jsonfile, String))  # Vector{Dict{String,Any}}
    
    #     target = ZonedDateTime(mpc_start_time)
    
    #     # convert the stored start string into ZonedDateTime
    #     idx = findfirst(r -> ZonedDateTime(r["start"]) == target, data)
    #     idx === nothing && error("Timestamp $(target) not found in log")
    
    #     future_sensors = data[idx:idx+Hu-1]  
    
    #     # Extract and order the temperature setpoints
    #     SP_fake = zeros(Float64, Hu, Nr)
    #     for (i,sensor_data) ∈ enumerate(future_sensors)
    #         SP_fake[i,:] = [
    #         sensor_data[k] for k in sort(
    #             filter(k -> startswith(k, "TempSP_") && k != "TempSP_22", collect(keys(sensor_data))),
    #             by = k -> parse(Int, split(k, "_")[2])
    #         )
    #         ] 
    #     end
    
    #     return SP_fake .+ KELVIN_OFFSET 
    
    # end

    # fakesensorfile = "/home/kahka/DTU/BlueBird/flexmanager/FM/data/df_predict.json"
    # SP_low  = fake_setpoints(fakesensorfile, Hu, Nr)
    # @constraint(model, SP .== SP_low) # Could be 0 or fake setpoint

    # active = [31, 33, 35];
    # # @constraint(model, [ii = 1:Nr; ii ∉ active], SP_transformed[1, ii] == SP[1, ii])
    # # @constraint(model, [ii ∈ active], SP_transformed[1, ii] == 0)

    # @constraint(model, [ii = 1:Nr; ii ∉ active], SP_transformed[2, ii] == SP[2, ii])
    # @constraint(model, [ii ∈ active], SP_transformed[2, ii] == 0)
    ################
    ################


    # Balance indicators: bh (bc) = 1 iff at least one heating (cooling) room has an active setpoint
    # TODO : ADD Φ check if the hvac is working or not
    # TODO : If h is a decision variable this is not linear
    @constraint(model, a_mat_full .* h        .≤ bh)
    @constraint(model, bh .≤ sum(a_mat_full .* h,        dims=2))
    @constraint(model, a_mat_full .* (1 .- h) .≤ bc)
    @constraint(model, bc .≤ sum(a_mat_full .* (1 .- h), dims=2))

    # Batch power model (see build_power_batch), energy per step [Wh]
    Ph  = ox.dynamics["power_heat"]
    Pc  = ox.dynamics["power_cool"]
    Tbh = @expression(model, Ph.Wbh * bh + Ph.tbh0) # Heating balance temperature
    Tbc = @expression(model, Ph.Wbc * bc + Ph.tbc0) # Cooling balance temperature
    p_heat_expr = @expression(model, Ph.e0 + Ph.ΓT * T + Ph.βh * Tbh + Ph.βc * Tbc)
    p_cool_expr = @expression(model, Pc.e0 + Pc.ΓT * T + Pc.βh * Tbh + Pc.βc * Tbc)

    # Power equations: energy per step [Wh] / Δt [h] = power [W]
    @constraint(model, power_constraint,
        p_HVAC .== (power_mode .* p_heat_expr .+ (1 .- power_mode) .* p_cool_expr) ./ Δt
    )

    # Objectif
    energy_cost = @expression(model, Δt*sum(p_grid .* ToU_price))

    if o.soft_temperature
        # Exact penalty: o.slack_penalty is set well above the largest shadow
        # price of the temperature bounds (see default_code_parameter), so the
        # optimizer gains nothing by buying comfort and the solution matches the
        # hard-constrained one whenever that one exists. When it does not, the
        # band is left by the smallest amount that restores feasibility, because
        # the penalty is linear in the violation.
        # o.slack_penalty is in W/K: 1 K of violation in one room during one step
        # costs like o.slack_penalty W bought at the horizon's highest price, so
        # it follows the price level and the step length like energy_cost does.
        λ = o.slack_penalty * maximum(abs, ToU_price) * Δt # [EUR per K⋅step]
        @objective(model, Min, energy_cost + λ*sum(s))
    else
        @objective(model, Min, energy_cost)
    end

    # Solve
    optimize!(model)

    status = termination_status(model)

    has_solution = (termination_status(model) == MOI.OPTIMAL || 
                    termination_status(model) == MOI.LOCALLY_SOLVED ||
                    primal_status(model) == MOI.FEASIBLE_POINT)
    gap = try relative_gap(model) catch; NaN end

    if has_solution && status == MOI.TIME_LIMIT
        @warn "Time limit of $(o.time_limit) s reached: returning the best solution found " *
              "(gap $(round(100*gap, digits=2)) %)."
    end

    if has_solution
        # Comfort violations — zeros when the band is enforced as a hard constraint
        T_slack = o.soft_temperature ? reshape(value.(s), Nr, Hu)' : zeros(Hu, Nr)
        max_violation = maximum(T_slack)
        if max_violation > EPSILON
            # Which room and step took the worst hit — the operator needs both.
            worst_step, worst_room = Tuple(argmax(T_slack))
            n_violating = count(>(EPSILON), T_slack)
            room_names, _ = reorder_labels(digital_twin["CoefsTempCoolingRowNames"], collect(1:Nr)) # MPC room order
            room_name  = replace(room_names[worst_room], "AmbTemp_" => "room ")
            t_worst    = digital_twin["LastStartDateTime"] + Millisecond(round(Int, (worst_step - 1) * Δt * 3600e3))
            side       = value(T[(worst_step - 1)*Nr + worst_room]) < T_low ? "below" : "above"
            @warn "Comfort band violated by up to $(round(max_violation, digits=3)) K " *
                  "($room_name $side the band at $t_worst); $n_violating of $(Hu*Nr) room-steps outside the band."
        elseif o.soft_temperature
            @info "Comfort band held at every room and step; no slack used."
        end

        # TODO : Rename the symbols as string and use a convention
        oy = Dict(
            :OPT_cost       => objective_value(model),
            :OPT_energy_cost => value(energy_cost),
            :T              => reshape(value.(T),  Nr, Hu)',
            :SP             => reshape(value.(SP), Nr, Hu)',
            :SP_transformed => reshape(value.(SP_transformed), Nr, Hu)',
            :p_HVAC         => value.(p_HVAC),
            :p_grid         => value.(p_grid),
            :PVused         => value.(PVused),
            :PVcurt         => value.(PVcurt),
            :SP_active      => reshape(value.(a), Nr, Hu)',
            :balance_heat   => value.(bh),
            :balance_cool   => value.(bc),
            :Tbh            => value.(Tbh),
            :Tbc            => value.(Tbc),
            :T_slack        => T_slack,
            :OPT_status     => status,
            :OPT_gap        => gap,
            :o              => o, 
            :ox             => ox
        );
    else
       @warn "Solver failed: $status. Returning NaN/Empty dict."
       infeasible = status in (MOI.INFEASIBLE, MOI.INFEASIBLE_OR_UNBOUNDED)
       if infeasible && !o.soft_temperature
           @warn "Temperature constraints are HARD — an unreachable comfort band is a likely cause. " *
                 "Set soft_temperature = true to penalise violations instead and keep a usable solution."
       elseif infeasible
           @warn "Infeasible although the comfort band is soft: another constraint is the cause — the physical " *
                 "0–50 °C bound on the room temperatures, the power bounds or the setpoint activation. " *
                 "Check the DT predictions for non-physical temperatures or negative energy."
       end
      
       oy = Dict(
           :OPT_cost       => NaN,
           :OPT_energy_cost => NaN,
           :T              => fill(NaN, Hu, Nr),
           :SP             => fill(NaN, Hu, Nr),
           :SP_transformed => fill(NaN, Hu, Nr),
           :p_HVAC         => NaN,
           :p_grid         => NaN,
           :PVused         => NaN,
           :PVcurt         => NaN,
           :SP_active      => fill(NaN, Hu, Nr),
           :balance_heat   => fill(NaN, Hu),
           :balance_cool   => fill(NaN, Hu),
           :Tbh            => fill(NaN, Hu),
           :Tbc            => fill(NaN, Hu),
           :T_slack        => fill(NaN, Hu, Nr),
           :OPT_status     => status,
           :OPT_gap        => NaN,
           :o              => o, 
           :ox             => ox
       )
    end

    # Debug
    if lowercase(o.loglevel) == "debug"
        lp_file = joinpath(pkgdir(@__MODULE__), "data", "model_dump.lp")
        JuMP.write_to_file(model, lp_file)
        @debug "Model written to $lp_file"
    end
    opt_output_to_file(joinpath(@__DIR__, "../../..", "data", o.output_file), oy; kelvin = false)

    return oy 

end # function,  

