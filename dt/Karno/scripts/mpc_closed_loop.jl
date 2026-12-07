# Closed-loop test of the MPC (KarnoMPC) on the logged data. The twin (e_jet tank, PLC relay, Hoval) is the plant; the
# controller writes SP_stock and SP_PAC every write period; the result is compared with the PLC's own operation (the
# logged setpoints) on the same plant over the same time. The prices are synthetic (a day-ahead-like daily profile).
# The plant and the controller are the pilot's (FlexOPTi/src/pilots/karno: KarnoPlantModel, KarnoMPC), the plant built
# from the dt's digital twin file (results/digital_twin_karno.json, scripts/write_digital_twin.jl); the dt gives the data
# and the filter of the start state.
# Run block by block (## cells), or as a whole:
#     MPC_ORIGIN=2026-10-28T00:00 MPC_START_COST=0.0 nice julia -t 4 scripts/mpc_closed_loop.jl
# Times are UTC. Units: m³, h, kW, °C, €.
#
# What this run does not test: forecast errors (the forecasts are the 15-min means of the logged data), the filter (the
# controller sees the plant's state), model error (plant and controller both use e_jet).
#
# 0. setup   1. data   2. models and the start state   3. forecasts and prices   4. the closed loop
# 5. the PLC's own operation   6. report

## 0. Setup
import Pkg; Pkg.activate(joinpath(@__DIR__, ".."))
using Dates, DataFrames, Printf, Statistics, StaticArrays
include(joinpath(@__DIR__, "../src/GreyBox.jl")); include(joinpath(@__DIR__, "../src/Karno.jl"))
using .GreyBox, .Karno                                              # the dt: data, filter of the start state
import .Karno: DT
include(joinpath(@__DIR__, "../src/flexopti_stand_in.jl"))          # the pilot: plant model and controller
const FO = FlexOPTiStandIn
const KP = FO.KarnoPlantModel                                       # the pilot's plant model
using .FlexOPTiStandIn.KarnoMPC                                     # the pilot's controller
import .FlexOPTiStandIn.KarnoMPC: BLOCK, MARGIN
RESULTS = joinpath(@__DIR__, "../results")
PATH    = joinpath(@__DIR__, "../data/karno-410708_raw_k0001_20261001.parquet")

ORIGIN     = DateTime(get(ENV, "MPC_ORIGIN", "2026-10-28T00:00"))     # start of the closed loop (UTC)
RUN_H      = parse(Float64, get(ENV, "MPC_RUN_H", "24"))             # length of the closed loop [h]
START_COST = parse(Float64, get(ENV, "MPC_START_COST", "0"))         # € per start (0: none)
SETTINGS   = MPCSettings(start_cost = START_COST)                    # 24-h horizon, writes every 15 min, counts PLC … + 8
N_H        = round(Int, SETTINGS.horizon / BLOCK)                    # blocks in the horizon
N_STEPS    = round(Int, RUN_H / SETTINGS.write)                      # controller steps
N_SUB      = round(Int, SETTINGS.write / DT)                         # 5-min plant intervals per write period
N_BLOCKS   = round(Int, RUN_H / BLOCK) + N_H                         # data: the run plus the last horizon


## 1. Data on one 5-min grid
T0, T1 = DateTime(2026, 10, 1), DateTime(2026, 11, 10, 11, 25)
raw = read_raw_table(PATH)
d   = load_karno(raw; t0 = T0, t1 = T1, tsup = :trap)             # tank inputs and observations
plc = KP.load_plc(raw; t0 = T0, t1 = T1)                          # setpoints, priority, enables (the pilot's loader)
hp  = load_heat_pumps(raw; t0 = T0, t1 = T1)                      # heat-pump snapshots (heat, power, brine)
@assert d.time == plc.time == hp.time

"Each missing value replaced by the last logged one (the first logged one before it): a parameter holds until changed."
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

# The ASHP was out of service during the GSHP runs of 31 Oct – 2 Nov: there the priority falls to the GSHP (`running`)
ASHP_OFF = [("2026-10-31 05:30", "2026-11-02 12:25", "GSHP runs, ASHP not enabled although its relay flag was set")]

# Logged inputs of the twin, one row per 5-min interval (as twin_check.jl)
logged = DataFrame(q = d.q, T_r = d.T_r, V_dist = d.V_dist, T_air = Karno.fill_na(d.T_air), T_src = Karno.fill_na(hp.T_src),
                   SP_stock = hold_last(plc.SP_stock), SP_PAC = hold_last(plc.SP_PAC), off1 = hold_last(plc.off1),
                   off2 = hold_last(plc.off2), SP_sup = hold_last(plc.SP_sup), geo = plc.geo,
                   avail_A = .!in_windows(d.time, ASHP_OFF), avail_G = trues(nrow(d)))

# Left out of the filter, as in fit_tank.jl: (start, stop, why), half-open [start, stop)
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
usable = .!isnan.(d.T_top) .& .!isnan.(d.T_bot) .& .!in_windows(d.time, EXCLUDE) .& .!pump_only(d)


## 2. Models and the start state
# -- The plant: the pilot's, from the dt's digital twin file (e_jet tank, heat pumps, PLC relay; its check run) --
TWIN = FO.plant_from_digital_twin(FO.parse_digital_twin(FO.Karno(), FO.karno_options(compute_datetime = ORIGIN),
                                                        joinpath(RESULTS, "digital_twin_karno.json")))
pl   = TWIN.plant
pt   = TWIN.pt
ph   = TWIN.ph

# -- The dt's tank model, for the filter of the start state (the same equations and parameters) --
model = TankModel(n_cold = 3, conserving = true)

# -- The filtered state at the origin: UKF over its segment up to the origin --
k0   = findfirst(==(ORIGIN), d.time)
rows = k0:k0+3*N_BLOCKS-1                                           # the 5-min intervals of the run and the last horizon
segr = segments(in_windows(d.time, TEST_FILTER) .& usable; min_length = 12)
seg  = segr[findfirst(r -> k0 in r, segr)]
filt = llpf(tank_sde(model), pt, tank_segments(model, d, [first(seg):k0])[1]; filter = :ukf, hmax = DT / 20, store = true)
s0   = filt.x_post[end]
@assert all(!isnan, Matrix(logged[rows, [:q, :T_r, :V_dist, :T_air, :T_src]])) "missing inputs in the run"

"The relay at sample k from the logged enables: the priority machine (`running` with the logged priority and availability) is `prio`."
function logged_relay(k)
    gshp_first = logged.avail_G[k] && (plc.geo[k] || !logged.avail_A[k])
    return gshp_first ? KP.Relay(plc.en_G[k], plc.en_A[k]) : KP.Relay(plc.en_A[k], plc.en_G[k])
end
Q_start = isnan(hp.Q_A[k0]) || !plc.en_A[k0] ? ph.Q_0 : hp.Q_A[k0]
st0     = KP.plant_state(s0, Q_start, logged_relay(k0), plc.en_A[k0], plc.en_G[k0])


## 3. Forecasts and prices
"""
    synthetic_price(t) -> €/kWh

A day-ahead-like price at the UTC time t, from the Belgian local hour h (UTC + 1 in winter): a base of 95 €/MWh, a morning
peak (+45 at 8 h), an evening peak (+80 at 19 h), a midday solar dip (−40 at 13:30) and a night dip (−25 at 3:30).
"""
function synthetic_price(t::DateTime)
    h    = mod(hour(t) + minute(t) / 60 + 1, 24)                     # local hour
    bump(μ, w) = exp(-0.5 * ((h - μ) / w)^2)
    eur_mwh = 95 + 45 * bump(8, 1.5) + 80 * bump(19, 1.8) - 40 * bump(13.5, 2.5) - 25 * bump(3.5, 2.0)
    return eur_mwh / 1000
end

"Mean of the logged column `c` over the three 5-min intervals of each block, and its first value."
block_mean(c)  = [mean(logged[rows[3j+1:3j+3], c]) for j in 0:N_BLOCKS-1]
block_first(c) = [logged[rows[3j+1], c] for j in 0:N_BLOCKS-1]

# -- The forecasts of the whole run (perfect: the 15-min means of the logged data); each step takes its horizon --
FORECAST = Forecast(q = block_mean(:q), T_r = block_mean(:T_r), V_dist = block_mean(:V_dist), T_air = block_mean(:T_air),
                    T_src = block_mean(:T_src), price = [synthetic_price(d.time[rows[3j+1]]) for j in 0:N_BLOCKS-1],
                    geo = block_first(:geo), avail_A = block_first(:avail_A), avail_G = block_first(:avail_G),
                    SP_stock = block_first(:SP_stock), SP_PAC = block_first(:SP_PAC))

# -- The PLC parameters: constant over the run and the last horizon --
for c in (:SP_sup, :off1, :off2)
    if length(unique(block_first(c))) > 1
        error("$c changes inside the run ($(unique(block_first(c)))): PLCParameters hold one value per horizon")
    end
end
PLC = PLCParameters(only(unique(block_first(:SP_sup))), only(unique(block_first(:off1))), only(unique(block_first(:off2))))
@printf("run %s + %.0f h: T_air %.1f–%.1f °C, GSHP priority in %d of %d blocks, price %.0f–%.0f €/MWh, SP_sup %.0f, off1/off2 %.0f/%.0f K\n",
        ORIGIN, RUN_H, minimum(FORECAST.T_air), maximum(FORECAST.T_air), count(>(0.5), FORECAST.G), N_BLOCKS,
        1000minimum(FORECAST.price), 1000maximum(FORECAST.price), PLC.SP_sup, PLC.off1, PLC.off2)


## 4. The closed loop
mpc    = MPC(pl; settings = SETTINGS)
st     = st0
steps  = DataFrame(t = Float64[], time = Float64[], solves = Int[], charges = Int[], starts = Int[], from = String[],
                   ok = Bool[], score = Float64[], SP_stock = Float64[], SP_PAC = Float64[], n_planned = Int[],
                   n_seen = Int[], err_min = Float64[])
runs   = DataFrame(step = Int[], n = Int[], from = String[], status = String[], f = Float64[], score = Float64[], time = Float64[])
totals = KP.StepTotals[]
events = KP.TwinEvent[]
first_step = nothing

t_loop = @elapsed for k in 0:N_STEPS-1
    global st, first_step
    t   = k * SETTINGS.write
    fc  = forecast_window(FORECAST, round(Int, t / BLOCK), N_H)
    out = mpc_step!(mpc, st, fc, PLC)
    if k == 0
        first_step = out
    end

    # -- The plant over the write period: the logged 5-min disturbances with the written setpoints --
    r5 = rows[1]+N_SUB*k:rows[1]+N_SUB*(k+1)-1
    for (j, i) in enumerate(r5)
        w = KP.TwinInput(DT, logged.q[i], logged.T_r[i], logged.V_dist[i], logged.T_air[i], logged.T_src[i], out.SP_stock,
                      out.SP_PAC, logged.off1[i], logged.off2[i], logged.SP_sup[i], logged.geo[i], logged.avail_A[i],
                      logged.avail_G[i])
        st, acc = KP.advance(pl, st, w; method = :ros2, atol = 0.01, margin = MARGIN, t0 = t + (j - 1) * DT, events)
        push!(totals, acc)
    end

    # -- Bookkeeping --
    err  = length(out.seen) == length(out.planned) && !isempty(out.planned) ? 60 * maximum(abs.(out.seen .- out.planned)) : NaN
    from = out.ok ? string(out.from) : "fallback"                  # where the chosen plan's start came from
    push!(steps, (t, out.time, length(out.runs), n_charges(out.plan), n_starts(out.plan), from, out.ok, out.score,
                  out.SP_stock, out.SP_PAC, length(out.planned), length(out.seen), err))
    for r in out.runs
        push!(runs, (k, r.n, string(r.from), string(r.status), r.f, r.score, r.time))
    end
    if k % 8 == 0
        @printf("%s  %2d charges (%s), step %5.1f s, SP_stock %2.0f, SP_PAC %2.0f, switches planned %d / realised %d, T_top %.2f\n",
                Dates.format(ORIGIN + Minute(round(Int, 60t)), "dd HH:MM"), n_charges(out.plan), from, out.time,
                out.SP_stock, out.SP_PAC, length(out.planned), length(out.seen), KP.t_top(pl, st.y))
        flush(stdout)
    end
end


## 5. The PLC's own operation
run_rows = rows[1]:rows[1]+3*round(Int, RUN_H / BLOCK)-1
base     = KP.simulate_twin(pl, st0, KP.twin_inputs(logged[run_rows, :]); method = :ros2, atol = 0.01, margin = MARGIN)


## 6. Report
N_RUN   = round(Int, RUN_H / BLOCK)                                 # blocks of the run
price_5 = [FORECAST.price[div(i - rows[1], 3)+1] for i in run_rows] # price of each 5-min interval of the run
fc_run  = forecast_window(FORECAST, 0, N_RUN)
T_REF   = mean(fc_run.T_r)
C_TERM  = mean(fc_run.price) / cop_ref(fc_run, ph)

"Cost, electricity, heat, starts, shortfall, heat left at the end, the cost less the value of that heat, and that plus the start cost."
function summary(E, H, starts_A, starts_G, short, y_end)
    heat_end = tank_heat(pt, pop(y_end), T_REF)
    cost     = sum(price_5 .* E)
    net      = cost - C_TERM * heat_end
    return (cost = cost, E = sum(E), heat = sum(H), starts_A = starts_A, starts_G = starts_G, short = sum(short),
            heat_end = heat_end, net = net, net_starts = net + START_COST * (starts_A + starts_G))
end
s_base = summary(base.table.E_A .+ base.table.E_G, base.table.H_A .+ base.table.H_G, sum(base.table.starts_A),
                 sum(base.table.starts_G), base.table.deficit, base.states[end].y)
s_mpc  = summary([a.E_A + a.E_G for a in totals], [a.H_A + a.H_G for a in totals], sum(a.starts_A for a in totals),
                 sum(a.starts_G for a in totals), [a.deficit for a in totals], st.y)

@printf("\nclosed loop %s + %.0f h, writes every %.0f min, horizon %.0f h, counts PLC … + %d, start cost %.3f €; %d steps in %.0f s\n",
        ORIGIN, RUN_H, 60SETTINGS.write, SETTINGS.horizon, SETTINGS.n_extra, START_COST, N_STEPS, t_loop)
@printf("step time: median %.1f s, 90 %% %.1f s, max %.1f s; solves per step median %.0f; steps without a converged plan %d\n",
        median(steps.time), quantile(steps.time, 0.9), maximum(steps.time), median(steps.solves), count(!, steps.ok))
@printf("chosen plan from: %s\n", join(["$(f) $(count(==(f), steps.from))" for f in unique(steps.from)], ", "))
@printf("charges in the chosen plan: median %.0f, %d–%d\n", median(steps.charges), minimum(steps.charges), maximum(steps.charges))
timing_errors = filter(!isnan, steps.err_min)                       # empty when no period had a planned switch
@printf("realisation: %d periods with a planned switch, %d with the same count in the twin, timing error median %.1f min, max %.1f min;\n",
        count(>(0), steps.n_planned), count(i -> steps.n_planned[i] > 0 && steps.n_seen[i] == steps.n_planned[i], 1:nrow(steps)),
        isempty(timing_errors) ? NaN : median(timing_errors), isempty(timing_errors) ? NaN : maximum(timing_errors))
@printf("             %d periods with a switch the plan did not have, %d with a planned switch missing\n",
        count(i -> steps.n_seen[i] > steps.n_planned[i], 1:nrow(steps)), count(i -> steps.n_seen[i] < steps.n_planned[i], 1:nrow(steps)))
println("\n                          cost €  elec kWh  heat kWh  starts A/G  shortfall K·h  end heat kWh  net €   net + starts €")
for (name, s) in [("PLC, logged setpoints", s_base), ("MPC, receding horizon", s_mpc)]
    @printf("  %-22s  %6.3f  %7.1f   %7.1f    %3d / %-3d     %6.2f        %6.1f    %6.3f   %6.3f\n", name, s.cost, s.E,
            s.heat, s.starts_A, s.starts_G, s.short, s.heat_end, s.net, s.net_starts)
end
@printf("  net = cost − value of the end heat (%.4f €/kWh above %.1f °C); net + starts adds %.3f € per start\n",
        C_TERM, T_REF, START_COST)
let r = first_step.best
    if r !== nothing
        tot = plan_totals(r.P, r.z)
        @printf("  first plan (open loop, its own model): cost %.3f €, electricity %.1f kWh, %d charges\n",
                tot.cost, tot.E, n_charges(r.sc))
    end
end

# -- Per-step table and the sweep's solves --
tag = Dates.format(ORIGIN, "mmdd_HHMM") * (START_COST > 0 ? @sprintf("_sc%.2f", START_COST) : "")
for (name, tbl) in (("steps", steps), ("runs", runs))
    file = joinpath(RESULTS, "mpc_closed_loop_$(tag)_$(name).csv")
    open(file, "w") do io
        println(io, join(names(tbl), ","))
        for r in eachrow(tbl)
            println(io, join(r, ","))
        end
    end
    println("written: ", file)
end
