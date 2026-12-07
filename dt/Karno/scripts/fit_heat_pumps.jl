# Identify the two heat pumps (notes v2 §5.6): the ASHP Hoval inner loop and its COP, the GSHP COP.
# The maps are in src/karno/heat_pumps.jl. Run block by block (## cells), or as a whole:
#     julia scripts/fit_heat_pumps.jl
# Times are UTC. Units: kW, °C, kWh.

## 0. Setup
import Pkg; Pkg.activate(joinpath(@__DIR__, ".."))
using Dates, DataFrames, Printf, Statistics
include(joinpath(@__DIR__, "../src/GreyBox.jl")); include(joinpath(@__DIR__, "../src/Karno.jl"))
using .GreyBox, .Karno
RESULTS = joinpath(@__DIR__, "../results")

## 1. Configuration
FIT  = [("2026-10-02", "2026-11-08 12:00")]            # fitted on these samples
SETS = [                                               # name => windows; scores per set
    "2-18 Oct"        => [("2026-10-02", "2026-10-19")],
    "campaign"        => [("2026-10-19", "2026-10-27 06:00")],          # SP_PAC 38-45 °C: the identification data
    "27 Oct-8 Nov"    => [("2026-10-27 06:00", "2026-11-08 12:00")],
    "test 8-10 Nov"   => [("2026-11-08 12:00", "2026-11-10 11:25")],    # not fitted
]

## 2. Data (5-min snapshots, 2 Oct - 10 Nov)
d   = load_heat_pumps(joinpath(@__DIR__, "../data/karno-410708_raw_k0001_20261001.parquet"))
fit = in_windows(d.time, FIT)

## 3. Runs and samples
# ASHP: pump at full flow (as the notes; z_ASHP lags the flow at a stop while the compressor still draws ~2 kW).
# GSHP: pump at full flow and compressor drawing power (it also circulates without compressor at GSHP priority).
on_A   = d.dV_A .> 2500
on_G   = (d.dV_G .> 2500) .& (d.P_G .> 2)
runs_A = run_index(on_A)
runs_G = run_index(on_G)
heat_A = on_A .& .!isnan.(d.Q_A) .& (d.Q_A .> -2)                         # defrost (heat taken back) left out
cop_A  = steady(on_A, (d.P_A .> 1.5) .& (d.Q_A .> 0) .& .!isnan.(d.T_outA) .& .!isnan.(d.T_air))
full_A = steady(on_A, (d.nu_A .>= 99) .& (d.Q_A .> 0) .& .!isnan.(d.T_air))
cop_G  = steady(on_G, (d.Q_G .> 20) .& .!isnan.(d.T_outG) .& .!isnan.(d.T_src))   # on/off at ~41 kW: below 20 kW the
                                                                                     # heat snapshot is stale (4 Nov 15:45: 0.6 kW at 8.4 kW power)
@printf("ASHP: %d runs, %d samples on, %d defrost; median flow %.2f m³/h (ṁc_p = %.3f kW/K)\n",
        maximum(runs_A), count(on_A), count(on_A .& (d.Q_A .< -2)), median(filter(!isnan, d.dV_A[on_A])) / 1000, Karno.MCP_A)
@printf("GSHP: %d runs, %d samples on\n", maximum(runs_G), count(on_G))

## 4. ASHP full-speed heat: Q_max = qmax0 + qmax1·T_air
qmax = fit_qmax(d, full_A .& fit, runs_A)
print_fit("Q_max (full-speed heat, $(qmax.f.n) samples in $(qmax.f.G) runs, rms $(round(qmax.f.rms; digits = 2)) kW)",
          ["qmax0", "qmax1"], qmax.f.β, qmax.f.se, qmax.f.cor; cond = qmax.f.cond)
@printf("  Q_max at 0 / 5 / 10 / 15 °C air: %s kW\n", join([@sprintf("%.1f", qmax.qmax0 + qmax.qmax1 * T) for T in (0, 5, 10, 15)], " / "))

## 5. ASHP Hoval law: Q_min, Q_0, γ by grid search on the heat
hov = fit_hoval(d, on_A, heat_A .& fit, qmax)
@printf("Hoval law: Q_min %.2f kW, Q_0 %.1f kW, γ %.2f per 5 min; heat RMSE %.2f kW\n", hov.p.Q_min, hov.p.Q_0, hov.p.gamma, hov.rmse)
for name in (:Q_min, :Q_0, :gamma)                    # profile: values within 1 % of the best RMSE
    g, r = hov.grid[name], hov.profile[name]
    near = g[r .<= 1.01 * hov.rmse]
    @printf("  profile %-6s within 1 %% of the best RMSE: %.3g to %.3g (grid %.3g to %.3g)\n", name, minimum(near), maximum(near), first(g), last(g))
end

## 6. ASHP COP: η and b by linear least squares on the power
ca = fit_cop_ashp(d, cop_A .& fit, runs_A)
print_fit("ASHP COP = η(T_sup + 273.15)/(T_sup − T_air + b·Q)   ($(ca.f.n) samples in $(ca.f.G) runs, power rms $(round(ca.f.rms; digits = 2)) kW)",
          ["eta", "b"], [ca.eta, ca.b], ca.se, ca.cor; cond = ca.f.cond)

## 7. GSHP COP: affine in T_src and T_sup, weighted to the power
cg = fit_cop_gshp(d, on_G, cop_G .& fit, runs_G)
print_fit("GSHP COP = cop0 + cop_src·T_src + cop_sup·T_sup   ($(cg.f.n) samples in $(cg.f.G) runs, power rms ≈ $(round(cg.f.rms; digits = 2)) kW)",
          ["cop0", "cop_src", "cop_sup"], cg.f.β, cg.f.se, cg.f.cor; cond = cg.f.cond)
@printf("  GSHP heat Q_G = %.1f kW, flow %.2f m³/h (medians while on); T_src %.1f to %.1f °C, T_sup %.1f to %.1f °C on the fit samples\n",
        cg.Q_G, cg.flow_G, extrema(d.T_src[cop_G .& fit])..., extrema(d.T_outG[cop_G .& fit])...)

## 8. Parameter table
HP_PARS = ParSet([
    #   name      value          lower upper fit    unit     meaning
    Par(:Q_min,   hov.p.Q_min,   0,    0,    false, "kW",    "ASHP minimum-speed heat"),
    Par(:Q_0,     hov.p.Q_0,     0,    0,    false, "kW",    "ASHP heat in the first sample of a run"),
    Par(:gamma,   hov.p.gamma,   0,    0,    false, "-",     "Hoval integral gain per 5-min step"),
    Par(:qmax0,   qmax.qmax0,    0,    0,    false, "kW",    "ASHP full-speed heat at 0 °C air"),
    Par(:qmax1,   qmax.qmax1,    0,    0,    false, "kW/K",  "ASHP full-speed heat per K of air"),
    Par(:eta,     ca.eta,        0,    0,    false, "-",     "ASHP share of the Carnot COP"),
    Par(:b,       ca.b,          0,    0,    false, "K/kW",  "ASHP extra lift per kW of heat"),
    Par(:cop0,    cg.cop0,       0,    0,    false, "-",     "GSHP COP at 0 °C brine and outlet"),
    Par(:cop_src, cg.cop_src,    0,    0,    false, "1/K",   "GSHP COP per K of brine into the evaporator"),
    Par(:cop_sup, cg.cop_sup,    0,    0,    false, "1/K",   "GSHP COP per K of outlet"),
    Par(:Q_G,     cg.Q_G,        0,    0,    false, "kW",    "GSHP heat while on"),
    Par(:flow_G,  cg.flow_G,     0,    0,    false, "m³/h",  "GSHP flow while on"),
])
display(HP_PARS)
p = parvalues(HP_PARS)

## 9. Checks per sample and per run, given the measured intake temperature (as notes v2 Table 'tab:v2chain')
# ASHP chain: Hoval heat → outlet → COP → power. GSHP: the COP map on the measured heat and outlet, and the
# on/off chain (constant heat Q_G, outlet from the intake).
Q_hat = hoval_heat(d.SP_PAC, d.T_inA, d.T_air, on_A, p)
chain = ashp_power(Q_hat, d.T_inA, d.T_air, p)
P_map = d.Q_A ./ cop_ashp.(d.T_outA, d.T_air, d.Q_A, Ref(p))                     # the COP map alone
P_Gm  = d.Q_G ./ cop_gshp.(d.T_src, d.T_outG, Ref(p))
P_Gc  = gshp_power(d.T_inG, d.T_src, p).P
ok_G  = on_G .& .!isnan.(d.Q_G) .& .!isnan.(d.T_inG) .& .!isnan.(d.T_src)

checks = DataFrame(set = String[], what = String[], n = Int[], runs = Int[], rmse = Float64[], r2 = Float64[], ratio = Float64[], cor = Float64[])
for (name, w) in SETS
    inset = in_windows(d.time, w)
    for (what, meas, pred, sel, runs) in (("ASHP heat, law", d.Q_A, Q_hat, heat_A, runs_A),
                                          ("ASHP power, chain", d.P_A, chain.P, heat_A .& .!isnan.(chain.P), runs_A),
                                          ("ASHP power, COP map", d.P_A, P_map, cop_A, runs_A),
                                          ("GSHP power, COP map", d.P_G, P_Gm, cop_G, runs_G),
                                          ("GSHP power, chain", d.P_G, P_Gc, ok_G, runs_G))
        if count(sel .& inset) < 10
            continue
        end
        s = hp_scores(meas, pred, sel .& inset, runs)
        push!(checks, (name, what, s.n, s.n_runs, s.rmse, s.r2, s.ratio, s.cor))
    end
end
show(checks, allrows = true, allcols = true); println()

## 10. Save
save_pars(joinpath(RESULTS, "HP_pars.csv"), HP_PARS)
open(joinpath(RESULTS, "HP_checks.csv"), "w") do io
    println(io, join(names(checks), ","))
    for r in eachrow(checks); println(io, join(r, ",")); end
end
