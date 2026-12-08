# One step of the Karno controller: the switching-time MPC of KarnoMPC (mpc/) from the plant state of
# build_dynamics, the forecasts and the prices.
#
# Working principle (KarnoMPC.mpc_step!):
#   1. the PLC's own operation over the horizon (the twin with the PLC's own setpoints) gives its charges;
#   2. for every number of charges from the PLC's count to that count + n_extra, the switching-time NLP (the start and
#      stop times and the SP_PAC of each charge, the PLC's relay rules as constraints) is solved with Ipopt, from the
#      PLC's charges with one more added at each count, and from the last step's plan (the warm start) when there is
#      one; the plan with the lowest electricity cost − value of the heat left + start cost × starts is kept;
#   3. the whole-°C SP_stock and SP_PAC whose relay, simulated over the write period, reproduces the plan's switches.
# When no NLP converges, the setpoints are handed back to the site's default control law (parse_output.jl).
#
# The warm start needs the last step's plan: FlexOPTi's `optimize` is one call per step, so the caller passes the last
# output as `optimize(...; oy_prev, warm_start = true)`; it is used when it was made exactly one write period before.
#
# Sections: 1. settings   2. the forecast of the horizon   3. the warm start   4. mpc_update

## 1. Settings
"""
    controller_settings(o, constraints) -> KarnoMPC.MPCSettings

The settings of KarnoMPC from FlexOPTi's options and the pilot's `build_constraints`: the write period is the MPC step
`o.Δt` (a multiple of 15 min), the horizon `o.Hu` steps, the time budget of the whole controller step `o.time_limit`
(a safety for a slow computer; 600 s when there is none); the rest, with the iteration cap of one Ipopt solve, from the
constraints.
"""
function controller_settings(o::O, c::Dict{Symbol,Any})
    write         = o.Δt / 3600                                     # [h]
    horizon       = o.Hu * write                                    # [h]
    max_step_wall = isfinite(o.time_limit) ? o.time_limit : 600.0   # [s]
    return KarnoMPC.MPCSettings(horizon = horizon, write = write, D_arc = c[:D_arc], n_extra = c[:n_extra],
                                start_cost = c[:start_cost], max_iter = c[:max_iter], max_step_wall = max_step_wall,
                                max_remesh = c[:max_remesh], SP_lo_offset = c[:SP_lo_offset], P_min = c[:P_min],
                                P_max = c[:P_max])
end


## 2. The forecast of the horizon
"""
    horizon_forecast(o, ox, settings, t_state) -> (forecast::KarnoMPC.Forecast, t_first::DateTime)

The forecast of the horizon on the controller's 15-min grid, from the block that contains the state's time `t_state`
(the step time; `t_first` is the start of that block):
- q, T_r, V_dist, T_air: the forecasting engine (`forecast_blocks`)
- price [€/kWh]: FlexOPTi's prices (`ox.prices`, EUR/Wh per MPC step of `o.Δt` from the step time), each held over the
  15-min blocks of its step
- T_src, the priority and the availabilities: their last logged values, held (`build_dynamics`)
- the PLC's own SP_stock and SP_PAC: the constraints `SP_stock_plc`, `SP_PAC_plc`
"""
function horizon_forecast(o::O, ox::OX, settings::KarnoMPC.MPCSettings, t_state::DateTime)
    n     = round(Int, settings.horizon / KarnoMPC.BLOCK)           # 15-min blocks of the horizon
    fb    = forecast_blocks(ox.forecast, t_state, n)
    held  = ox.dynamics.held
    c     = ox.constraints

    # -- Prices: MPC step of each block, EUR/Wh → €/kWh --
    blocks_per_step = round(Int, settings.write / KarnoMPC.BLOCK)
    if length(ox.prices) * blocks_per_step < n
        error("Karno: $(length(ox.prices)) prices of $(o.Δt) s cover less than the $(settings.horizon) h horizon")
    end
    price = [1000 * ox.prices[div(b - 1, blocks_per_step) + 1] for b in 1:n]

    forecast = KarnoMPC.Forecast(q = fb.q, T_r = fb.T_r, V_dist = fb.V_dist, T_air = fb.T_air,
                                 T_src = fill(held.T_src, n), price = price, geo = fill(held.geo, n),
                                 avail_A = fill(held.avail_A, n), avail_G = fill(held.avail_G, n),
                                 SP_stock = fill(c[:SP_stock_plc], n), SP_PAC = fill(c[:SP_PAC_plc], n))
    return (forecast = forecast, t_first = fb.t_first)
end


## 3. The warm start
"""
    warm_start!(mpc, o, oy_prev, t_state) -> Bool

Give the controller the last step's plan and SP_PAC (from the last output `oy_prev`) when `o.warm_start` is set and that
plan was made exactly one write period before `t_state`. KarnoMPC shifts it to this step. True when it was given.
"""
function warm_start!(mpc::KarnoMPC.MPC, o::O, oy_prev, t_state::DateTime)
    if !o.warm_start || oy_prev === nothing
        return false
    end
    plan   = get(oy_prev, :plan, nothing)
    t_plan = get(oy_prev, :plan_time, nothing)
    write  = Millisecond(round(Int, mpc.settings.write * 3.6e6))
    if !(plan isa KarnoMPC.Schedule) || t_plan != t_state - write
        return false
    end
    mpc.plan   = plan
    mpc.SP_PAC = oy_prev[:SP_PAC]
    return true
end


## 4. mpc_update
"""
    mpc_update(::Karno, o, ox, oy_prev = nothing) -> Dict{Symbol,Any}

One step of the Karno controller (see the file header) from the inputs `ox` of FlexOPTi (`ox.dynamics` from
`build_dynamics`). Gives:
- `:SP_stock`, `:SP_PAC`: the setpoints for the coming write period [°C]; `:hand_back`: no converged plan, the site's
  default control law takes over (the setpoints are not written)
- `:valid_from`, `:valid_until`: their validity (the step time + `setpoint_validity` write periods)
- `:OPT_status` ("LOCALLY_SOLVED" or "NO_CONVERGED_PLAN"), `:OPT_cost` (electricity cost of the plan, its own model
  [€]), `:OPT_objective` (the plan's score [€]), `:OPT_gap` (NaN: an NLP has no gap)
- `:plan`, `:plan_time`: the plan (a KarnoMPC.Schedule from the step time), for the next step's warm start
- `:forecast_start`: the start of the first forecast block of the plan (the block that contains the step time)
- `:charges`, `:solves`, `:out_of_time`, `:warm_start`, `:step_time` [s], `:T_top_measured`, `:T_top_filtered`: for the
  log (`:out_of_time`: the step's time budget stopped the sweep)
- `:o`, `:ox`: FlexOPTi's options and inputs
"""
function mpc_update(::Karno, o::O, ox::OX, oy_prev::Union{Dict{Symbol,Any},Nothing} = nothing)::Dict{Symbol,Any}
    c        = ox.constraints
    dyn      = ox.dynamics
    settings = controller_settings(o, c)
    fc, forecast_start = horizon_forecast(o, ox, settings, dyn.time)

    # -- The controller step --
    mpc  = KarnoMPC.MPC(dyn.plant; settings)
    warm = warm_start!(mpc, o, oy_prev, dyn.time)
    out  = KarnoMPC.mpc_step!(mpc, dyn.state, fc, dyn.plc)

    # -- The plan's cost (its own model), and the validity of the setpoints --
    plan_cost   = out.best === nothing ? NaN : KarnoMPC.plan_totals(out.best.P, out.best.z).cost
    valid_until = dyn.time + Millisecond(round(Int, c[:setpoint_validity] * settings.write * 3.6e6))

    return Dict{Symbol,Any}(:SP_stock       => out.SP_stock,
                            :SP_PAC         => out.SP_PAC,
                            :hand_back      => !out.ok,
                            :valid_from     => dyn.time,
                            :valid_until    => valid_until,
                            :OPT_status     => out.ok ? "LOCALLY_SOLVED" : "NO_CONVERGED_PLAN",
                            :OPT_cost       => plan_cost,
                            :OPT_objective  => out.score,
                            :OPT_gap        => NaN,
                            :plan           => out.plan,
                            :plan_time      => dyn.time,
                            :forecast_start => forecast_start,
                            :charges        => KarnoMPC.n_charges(out.plan),
                            :solves         => length(out.runs),
                            :out_of_time    => out.out_of_time,
                            :warm_start     => warm,
                            :step_time      => out.time,
                            :T_top_measured => dyn.T_top_measured,
                            :T_top_filtered => dyn.T_top_filtered,
                            :o              => o,
                            :ox             => ox)
end
