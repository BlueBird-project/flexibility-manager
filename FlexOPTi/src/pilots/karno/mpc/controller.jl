# The receding horizon: one controller step at the start of every write period (15 min by default; any multiple of
# 15 min, e.g. 1 h). The controller keeps its last plan, shifts it to the new step as a warm start, plans the horizon
# again from the plant's state, and writes whole-°C SP_stock and SP_PAC for the coming write period.
#
# Why a realisation step: the plan switches the heat pump at any minute, but the setpoints change only every write
# period. A switch inside the period must come from the PLC's relay itself (T_top crossing SP_stock − off1 to start, or
# SP_stock to stop), so the controller picks the setpoints whose relay crossing falls where the plan switches.
#
# Sections: 1. settings and the controller   2. the twin over the horizon   3. the step's problem
#           4. realising the first write period   5. one controller step

export MPCSettings, MPC, mpc_step!, plc_schedule, step_problem, realise, relay_switches, n_running, cop_ref, block_input


## 1. Settings and the controller
"""
    MPCSettings(; horizon = 24.0, write = 0.25, D_arc = 0.25, n_extra = 8, start_cost = 0.0, max_iter = 500,
                  max_step_wall = 600.0, max_remesh = 1, SP_lo_offset = 3.0, P_min = 30.0, P_max = 45.0)

The tuning of the controller:
- `horizon`: planning horizon [h], a multiple of 15 min; the forecasts must cover it
- `write`: write period [h], a multiple of 15 min (15 min now; 1 h possible)
- `D_arc`: shortest inner arc of a plan [h] (15 min: at most one switch per 15-min write period)
- `n_extra`: the numbers of charges swept, from the PLC's own count to that count + `n_extra` (`sweep_count`)
- `start_cost`: cost of a charge that starts inside the horizon [€], for the compressor wear; 0 = none
- `max_iter`: Ipopt iterations of one solve at most; a solve stopped by it is discarded. An iteration cap, not a
  wall-time cap, so that the plan does not depend on the computer's load. 500: all 76 solves of six steps (28 Oct 0, 6,
  12, 18 h; 8 Nov 6, 18 h) converged without a cap in at most 328 iterations (median 90, 95 % 244); about 0.05 s each
- `max_step_wall`: time budget of one controller step [s], a safety for a slow computer: no solve starts after it and a
  running solve is cut at it (600 s: the setpoints are written well inside the 15-min write period)
- `max_remesh`: re-meshes per schedule shape (`solve_schedule`)
- `SP_lo_offset`: SP_stock between charges = SP_sup + this [K] (notes M8): low enough that the relay never starts on its
  own (T_top stays above SP_sup + 1 > SP_lo − off1), high enough to stop a charge by lowering SP_stock
- `P_min`, `P_max`: range of a charge's SP_PAC (= SP_stock while it runs) [°C]; also P ≥ SP_lo
"""
Base.@kwdef struct MPCSettings
    horizon::Float64       = 24.0
    write::Float64         = 0.25
    D_arc::Float64         = 0.25
    n_extra::Int           = 8
    start_cost::Float64    = 0.0
    max_iter::Int          = 500
    max_step_wall::Float64 = 600.0
    max_remesh::Int        = 1
    SP_lo_offset::Float64  = 3.0
    P_min::Float64         = 30.0
    P_max::Float64         = 45.0
end

"""
    MPC(plant; settings = MPCSettings())

The controller: the twin's `Plant` (the controller predicts with the same tank model, heat pumps and relay), its
settings, and what it remembers between steps: the last `plan` (a `Schedule` from the last step's origin; `nothing`
before the first step) and the `SP_PAC` written last (NaN before the first step).
"""
mutable struct MPC{PL<:Plant}
    plant::PL
    settings::MPCSettings
    plan::Union{Nothing,Schedule}
    SP_PAC::Float64
end

function MPC(plant::Plant; settings = MPCSettings())
    for (name, v) in (("horizon", settings.horizon), ("write", settings.write))
        if abs(v / BLOCK - round(v / BLOCK)) > 1e-9 || v <= 0
            error("MPCSettings: $name = $v h is not a positive multiple of 15 min")
        end
    end
    if settings.write >= settings.horizon
        error("MPCSettings: the write period must be shorter than the horizon")
    end
    return MPC(plant, settings, nothing, NaN)
end

"Number of 15-min blocks of the horizon."
horizon_blocks(mpc::MPC) = round(Int, mpc.settings.horizon / BLOCK)


## 2. The twin over the horizon
"""
    block_input(fc, plc, b, SP_stock, SP_PAC) -> TwinInput

The twin input of block b of the forecast with the setpoints (SP_stock, SP_PAC), held over the 15-min block.
"""
block_input(fc::Forecast, plc::PLCParameters, b::Int, SP_stock, SP_PAC) =
    TwinInput(BLOCK, fc.q[b], fc.T_r[b], fc.V_dist[b], fc.T_air[b], fc.T_src[b], SP_stock, SP_PAC, plc.off1, plc.off2,
              plc.SP_sup, fc.geo[b], fc.avail_A[b], fc.avail_G[b])

"""
    relay_switches(events, n0) -> Vector{Float64}

Times [h] of the priority relay's switches in a twin run that starts with `n0` machines running: the times where the
number of running machines goes from 0 to more, or back to 0 (events at the same time taken together). A machine swap at
a priority change (one stops, the other starts) and the second heat pump starting or stopping while the first runs are
not relay switches.
"""
function relay_switches(events, n0::Integer)
    out = Float64[]
    n   = n0                                                        # machines running
    i   = 1
    ev  = sort(events; by = e -> e.t)
    while i <= length(ev)
        t   = ev[i].t
        was = n > 0
        while i <= length(ev) && abs(ev[i].t - t) < 1e-9            # all events at this time
            n += ev[i].kind == :start ? 1 : -1
            i += 1
        end
        if (n > 0) != was
            push!(out, t)
        end
    end
    return out
end

"Machines running in a plant state (0, 1 or 2)."
n_running(st::PlantState) = st.z_A + st.z_G

"""
    plc_schedule(mpc, st, fc, plc) -> Schedule

The PLC's own operation over the horizon as a plan: the twin from the plant state `st`, with the forecasts and the PLC's
own setpoints (`fc.SP_stock`, `fc.SP_PAC`). Its relay switches (`relay_switches`) are the switch times; each charge gets
the PLC's own SP_PAC of the block where it starts. A last arc shorter than D_arc is merged into the one before it (the
horizon end cut it). The first arc runs if the priority relay is on now (`st.relay.prio`). Not yet well-formed for the
NLP: see `tidy`.
"""
function plc_schedule(mpc::MPC, st::PlantState, fc::Forecast, plc::PLCParameters)
    S      = mpc.settings
    N_H    = horizon_blocks(mpc)
    inputs = [block_input(fc, plc, b, fc.SP_stock[b], fc.SP_PAC[b]) for b in 1:N_H]
    out    = simulate_twin(mpc.plant, st, inputs; method = :ros2, atol = 0.01, margin = MARGIN)
    τ      = [0.0; relay_switches(out.events, n_running(st)); S.horizon]
    while length(τ) > 2 && τ[end] - τ[end-1] < S.D_arc
        deleteat!(τ, length(τ) - 1)
    end
    on0    = st.relay.prio
    block  = t -> clamp(floor(Int, t / BLOCK) + 1, 1, N_H)          # block of time t
    P      = [fc.SP_PAC[block(τ[a])] for a in 1:length(τ)-1 if arc_on(on0, a)]
    return Schedule(on0, τ, P)
end


## 3. The step's problem
"""
    cop_ref(fc, ph) -> COP

COP of the priority heat pump at a 35 °C outlet (the ASHP at 20 kW), averaged over the blocks of a forecast. With the mean
price it values the heat left in the tank at the end of the horizon.
"""
cop_ref(fc::Forecast, ph) = mean(g > 0.5 ? cop_gshp(T_src, 35.0, ph) : cop_ashp(35.0, T_air, 20.0, ph)
                                 for (g, T_air, T_src) in zip(fc.G, fc.T_air, fc.T_src))

"""
    step_problem(mpc, st, fc, plc) -> make

The STOProblem builder of the step: `make(sc; P_lo, P_hi)` is the NLP of the schedule `sc` with
- the arc model with the forecasts of the horizon, started from the plant state `st` (tank state and Hoval heat);
- the PLC parameters `plc`, SP_lo = SP_sup + SP_lo_offset, SP_PAC in [max(P_min, SP_lo), P_max] by default;
- the terminal value c_term = mean price / `cop_ref` [€/kWh]: the heat left at the end is worth what it would cost to make
  again at the mean price and a typical COP; counted above the mean district return temperature (`tank_heat`);
- the shortest inner arc D_arc.
"""
function step_problem(mpc::MPC, st::PlantState, fc::Forecast, plc::PLCParameters)
    S      = mpc.settings
    fc_h   = forecast_window(fc, 0, horizon_blocks(mpc))
    model  = ArcModel(mpc.plant, fc_h)
    T_ref  = mean(fc_h.T_r)
    c_term = mean(fc_h.price) / cop_ref(fc_h, mpc.plant.ph)
    SP_lo  = plc.SP_sup + S.SP_lo_offset
    P_low  = max(S.P_min, SP_lo)
    s      = pop(st.y)                                              # tank state
    Q      = st.y[end]                                              # Hoval heat
    return (sc; P_lo = fill(P_low, n_charges(sc)), P_hi = fill(S.P_max, n_charges(sc))) ->
           STOProblem(model, sc, s, Q, S.horizon, plc.SP_sup, SP_lo, plc.off1, plc.off2, c_term, T_ref; P_lo, P_hi, D_min = S.D_arc)
end


## 4. Realising the first write period
"""
    realise(mpc, st, fc, plc, sc) -> (SP_stock, SP_PAC, planned, seen, score)

The whole-°C setpoints to write now, for the plan `sc`. For SP_PAC in {⌊P⌋, ⌈P⌉} (P = the SP_PAC of the plan's first
charge: the one running now, or the next one; the last written when the plan has none) and every SP_stock from SP_lo to
SP_PAC, the twin is run over the write period from the plant state `st` with the forecasts. The pair whose relay switches
(`relay_switches`) best reproduce the plan's switches in the period is kept, by the lowest

    score = 100·|count difference| + 1000·(second heat pump on) + 60·Σ|switch time error| [h → min, when the counts agree]
            + 0.2·|SP_PAC − P| − 0.01·SP_stock if the plan runs at the end of the period, + 0.01·SP_stock if not

(the last term: the margin against an unplanned relay switch right after the period). `planned` and `seen` are the switch
times [h] in the period, of the plan and of the twin with the chosen setpoints.
"""
function realise(mpc::MPC, st::PlantState, fc::Forecast, plc::PLCParameters, sc::Schedule)
    S       = mpc.settings
    W       = S.write
    n_W     = round(Int, W / BLOCK)                                 # blocks in the write period
    SP_lo   = plc.SP_sup + S.SP_lo_offset
    planned = [τ for τ in sc.τ[2:end-1] if τ < W - 1e-9]            # the plan's switches in the period
    P_last  = isnan(mpc.SP_PAC) ? fc.SP_PAC[1] : mpc.SP_PAC
    P       = n_charges(sc) > 0 ? sc.P[1] : P_last
    on_end  = arc_on(sc.on0, searchsortedlast(sc.τ, W - 1e-9))      # the plan runs at the end of the period
    P_range = (ceil(max(S.P_min, SP_lo)), floor(S.P_max))           # whole-°C SP_PAC, never below SP_lo
    best    = (score = Inf, SP_stock = NaN, SP_PAC = NaN, seen = Float64[])
    for SP_PAC in unique(clamp.([floor(P), ceil(P)], P_range...)), SP_stock in SP_lo:SP_PAC
        events = TwinEvent[]
        s      = st
        second = false                                              # the second heat pump was enabled
        for b in 1:n_W
            s, _    = advance(mpc.plant, s, block_input(fc, plc, b, SP_stock, SP_PAC); method = :ros2, atol = 0.01,
                              margin = MARGIN, t0 = (b - 1) * BLOCK, events)
            second |= s.relay.second
        end
        seen   = relay_switches(events, n_running(st))
        timing = length(seen) == length(planned) ? 60 * sum(abs.(seen .- planned); init = 0.0) : 0.0
        score  = 100 * abs(length(seen) - length(planned)) + 1000 * second + timing + 0.2 * abs(SP_PAC - P) +
                 (on_end ? -0.01 : 0.01) * SP_stock
        if score < best.score
            best = (score = score, SP_stock = SP_stock, SP_PAC = SP_PAC, seen = seen)
        end
    end
    return (SP_stock = best.SP_stock, SP_PAC = best.SP_PAC, planned = planned, seen = best.seen, score = best.score)
end


## 5. One controller step
"""
    mpc_step!(mpc, st, fc, plc) -> NamedTuple

One step of the receding horizon, at the start of a write period, from the plant state `st` (the filtered tank state,
the Hoval heat, the relay and the machines running), the forecasts `fc` from now (at least the horizon) and the PLC
parameters `plc`:

1. the PLC's own operation over the horizon (`plc_schedule`), made well-formed (`tidy`);
2. the warm start: the last plan shifted by the write period (`shift_schedule`), if there is one;
3. the plan: the sweep over the number of charges from the PLC's count to + n_extra, with the start cost
   (`sweep_count`); if no solve converges, the PLC's own operation is the plan (feasible by construction, and it keeps
   charges in the horizon for the next warm start);
4. the setpoints for the write period (`realise`).

Gives the setpoints to write (`SP_stock`, `SP_PAC`), the `plan` (a Schedule from now), `ok` (the plan is a converged
solve), the chosen solve `best`, where its start came `from` and its `score`, the sweep's `runs`, `out_of_time` (the
step's time budget `max_step_wall` stopped the sweep), the switches `planned` and `seen` in the period, and the wall
`time` of the step [s]. Updates the controller's memory (its plan and the SP_PAC written).
"""
function mpc_step!(mpc::MPC, st::PlantState, fc::Forecast, plc::PLCParameters)
    S = mpc.settings
    if n_blocks(fc) < horizon_blocks(mpc)
        error("mpc_step!: the forecast has $(n_blocks(fc)) blocks, the horizon needs $(horizon_blocks(mpc))")
    end
    step_time = @elapsed begin
        deadline = time() + S.max_step_wall                         # the step's time budget (wall clock)
        make   = step_problem(mpc, st, fc, plc)
        sc_plc = tidy(make, plc_schedule(mpc, st, fc, plc); D_min = S.D_arc)
        warm   = mpc.plan === nothing ? nothing : shift_schedule(mpc.plan, S.write, st.relay.prio, mpc.SP_PAC, S.horizon)
        sweep  = sweep_count(make, sc_plc, S.n_extra; warm, start_cost = S.start_cost, D_min = S.D_arc,
                             max_iter = S.max_iter, deadline, max_remesh = S.max_remesh)
        plan   = sweep.best === nothing ? sc_plc : sweep.best.sc
        wr     = realise(mpc, st, fc, plc, plan)
    end
    mpc.plan   = plan
    mpc.SP_PAC = wr.SP_PAC
    return (SP_stock = wr.SP_stock, SP_PAC = wr.SP_PAC, plan = plan, ok = sweep.best !== nothing, best = sweep.best,
            from = sweep.from, score = sweep.score, runs = sweep.runs, out_of_time = sweep.out_of_time, planned = wr.planned,
            seen = wr.seen, time = step_time)
end
