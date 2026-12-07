# Fit the Karno tank model (front model with variable thickness) by maximum likelihood, check its
# identifiability and score its multi-step forecasts. Run block by block (## cells), or as a whole:
#     julia -t 3 scripts/fit_tank.jl     (RUN, N_HOT, N_COLD, FILTER, START, CONSERVING can be set as environment variables)
# Times are UTC. Units: m³, h, kW, °C.

## 0. Setup
import Pkg; Pkg.activate(joinpath(@__DIR__, ".."))
using Dates, DataFrames, Printf
include(joinpath(@__DIR__, "../src/GreyBox.jl")); include(joinpath(@__DIR__, "../src/Karno.jl"))
using .GreyBox, .Karno
RESULTS = joinpath(@__DIR__, "../results")

## 1. Configuration
RUN    = get(ENV, "RUN", "HYW1")                      # results go to results/RUN_*.csv
N_HOT  = parse(Int, get(ENV, "N_HOT", "1"))           # layers in the hot zone above the front
N_COLD = parse(Int, get(ENV, "N_COLD", "1"))          # layers in the cold zone below the front
FILTER = Symbol(get(ENV, "FILTER", "cdekf"))          # likelihood: cdekf (as ctsmTMB), ukf or iekf (LowLevelParticleFilters)
START  = get(ENV, "START", "")                        # parameter CSV in results/ to start from ("" = the table)
CONSERVING = get(ENV, "CONSERVING", "false") == "true"  # true: the heat-conserving model e_jet (see TankModel)
model  = TankModel(n_hot = N_HOT, n_cold = N_COLD, thickness = true, bypass = false, conserving = CONSERVING)
println(RUN, ": states ", join(state_names(model), ", "))

## 2. Data (5-min grid; supply temperature = interval mean of the two bounding readings)
d = load_karno(joinpath(@__DIR__, "../data/karno-410708_raw_k0001_20261001.parquet"); tsup = :trap)

## 3. Selection of the data
# Left out of fit and test: (start, stop, why), half-open [start, stop)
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
DROP_PUMP_ONLY = true        # also leave out every HP pump episode with ≥ 25 min of pump without compressor (from 4 Nov)
FIT = [
    ("2026-10-13", "2026-10-17", "ASHP"),
    ("2026-10-19", "2026-10-24", "ASHP, identification campaign"),
    ("2026-11-01 09:10", "2026-11-02 12:25", "GSHP cycles"),
    ("2026-11-04 08:00", "2026-11-08 12:00", "ASHP + GSHP"),
]
TEST = [                     # name => windows; forecasts start every full hour in these
    "oldN"  => [("2026-10-09", "2026-10-13")],
    "oldC"  => [("2026-10-24", "2026-10-27")],
    "new"   => [("2026-10-27", "2026-10-30 05:45")],
    "gshpA" => [("2026-10-31 05:30", "2026-11-01 01:15")],
    "gshpB" => [("2026-11-01 09:10", "2026-11-02 12:25")],   # inside the fit days
    "nov"   => [("2026-11-08 12:00", "2026-11-10 11:25")],   # fresh, after the fit days
]
TEST_FILTER = [("2026-10-07", "2026-10-13"), ("2026-10-22 06:00", "2026-10-30 05:45"), ("2026-10-31 05:30", "2026-11-01 01:15"),
               ("2026-11-01 09:10", "2026-11-02 12:25"), ("2026-11-04 08:00", "2026-11-10 11:25")]   # filter warm-up for the tests

usable = .!isnan.(d.T_top) .& .!isnan.(d.T_bot) .& .!in_windows(d.time, EXCLUDE)
DROP_PUMP_ONLY && (usable .&= .!pump_only(d))
fit_segs = segments(in_windows(d.time, FIT) .& usable; min_length = 12)
segment_table(d.time, fit_segs);

## 4. Parameters (table in tank_parameters.jl: value, bounds, fixed or fitted)
include(joinpath(@__DIR__, "tank_parameters.jl"))
ps = check_parameters(model, TANK_PARAMETERS)
if CONSERVING
    ps = set_fit(ps, :k)                              # e_jet: the tank loss rate is estimated
end
isempty(START) || (ps = set_values(ps, load_values(joinpath(RESULTS, START))))   # start from an earlier fit
# ps = set_fit(ps, :Vw; fit = true)                                     # estimate a fixed parameter
display(ps)

## 5. Likelihood: filter FILTER, inputs held over each 5-min interval, 20 RK4 sub-steps,
# the first 6 h (72 samples) of each segment filtered but kept out of the likelihood
prob = Problem(tank_sde(model), tank_segments(model, d, fit_segs); hmax = Karno.DT / 20, inputs = :hold, burn = 72, filter = FILTER)
@time println("NLL at the start values: ", nll(prob, ps))

## 6. Fit
ps_hat, nll_hat, msg = fit(prob, ps; iterations = 400, time_limit = 6 * 3600, save_path = joinpath(RESULTS, "$(RUN)_pars.csv"))
display(ps_hat)

## 7. Identifiability (Hessian at the estimate)
idf = identifiability(prob, ps_hat)

## 8. Forecast errors on the test sets, start values against the estimate
scores = vcat([insertcols!(score_sets(model, p, d, usable, TEST_FILTER, TEST; filter = FILTER), 1, :fit => name) for (name, p) in ("start" => ps, RUN => ps_hat)]...)
show(scores[:, [:fit, :set, :n, :n6, :T_top_1h, :T_top_6h, :T_top_24h, :T_bot_1h, :T_bot_6h, :T_bot_24h, :T_ret_1h, :T_ret_6h]], allrows = true)
open(joinpath(RESULTS, "$(RUN)_scores.csv"), "w") do io
    println(io, join(names(scores), ","))
    for r in eachrow(scores); println(io, join(r, ",")); end
end
