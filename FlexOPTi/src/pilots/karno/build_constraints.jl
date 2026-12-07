# The settings of the Karno controller that are not in FlexOPTi's options `O`. FlexOPTi passes every keyword argument of
# `optimize` that is not a field of `O` to `build_constraints`, so these are the pilot's tuning knobs. The horizon, the
# write period and the step's time budget come from `O` (`Hu`, `Δt`, `time_limit`, see `controller_settings`).

"""
    build_constraints(::Karno; n_extra = 8, start_cost = 0.0, max_iter = KarnoMPC.MPCSettings().max_iter,
                      max_remesh = 1, D_arc = 0.25, SP_lo_offset = 3.0, P_min = 30.0, P_max = 45.0,
                      SP_stock_plc = 35.0, SP_PAC_plc = 37.0, setpoint_validity = 2) -> Dict{Symbol,Any}

The settings of the Karno controller (KarnoMPC.MPCSettings, and what the pilot adds around it):

- `n_extra`: numbers of charges swept, from the PLC's own count to that count + `n_extra`
- `start_cost`: cost of a charge that starts inside the horizon [€] (compressor wear; 0 = none)
- `max_iter`: Ipopt iterations of one solve at most (an iteration cap: the plan does not depend on the computer's load)
- `max_remesh`: re-meshes of the shooting grid per number of charges
- `D_arc`: shortest inner arc of a plan [h] (0.25: at most one switch per 15-min write period)
- `SP_lo_offset`: SP_stock between charges = SP_sup + this [K]: low enough that the relay never starts on its own, high
  enough that lowering SP_stock to it stops a charge
- `P_min`, `P_max`: range of the SP_PAC of a charge [°C] (SP_stock = SP_PAC while it runs)
- `SP_stock_plc`, `SP_PAC_plc`: the setpoints the PLC uses on its own, without the MPC [°C]. The PLC's own operation over
  the horizon starts the sweep over the number of charges.
- `setpoint_validity`: how long a written setpoint holds, in write periods. When the controller stops, the site goes back
  to its default control law after this time (2: one missed step is bridged).
"""
function build_constraints(::Karno; n_extra::Integer = 8, start_cost::Real = 0.0,
                           max_iter::Integer = KarnoMPC.MPCSettings().max_iter, max_remesh::Integer = 1,
                           D_arc::Real = 0.25, SP_lo_offset::Real = 3.0, P_min::Real = 30.0, P_max::Real = 45.0,
                           SP_stock_plc::Real = 35.0, SP_PAC_plc::Real = 37.0, setpoint_validity::Integer = 2)::Dict{Symbol,Any}
    # -- Checks --
    if n_extra < 0
        throw(ArgumentError("Karno: n_extra = $n_extra must be ≥ 0"))
    end
    if start_cost < 0
        throw(ArgumentError("Karno: start_cost = $start_cost € must be ≥ 0"))
    end
    if max_iter < 1
        throw(ArgumentError("Karno: max_iter = $max_iter must be ≥ 1"))
    end
    if P_min > P_max
        throw(ArgumentError("Karno: P_min = $P_min °C is above P_max = $P_max °C"))
    end
    if SP_stock_plc > SP_PAC_plc
        throw(ArgumentError("Karno: SP_stock_plc = $SP_stock_plc °C is above SP_PAC_plc = $SP_PAC_plc °C (the PLC needs SP_stock ≤ SP_PAC)"))
    end
    if setpoint_validity < 1
        throw(ArgumentError("Karno: setpoint_validity = $setpoint_validity must be at least one write period"))
    end

    return Dict{Symbol,Any}(:n_extra           => Int(n_extra),
                            :start_cost        => Float64(start_cost),
                            :max_iter          => Int(max_iter),
                            :max_remesh        => Int(max_remesh),
                            :D_arc             => Float64(D_arc),
                            :SP_lo_offset      => Float64(SP_lo_offset),
                            :P_min             => Float64(P_min),
                            :P_max             => Float64(P_max),
                            :SP_stock_plc      => Float64(SP_stock_plc),
                            :SP_PAC_plc        => Float64(SP_PAC_plc),
                            :setpoint_validity => Int(setpoint_validity))
end
