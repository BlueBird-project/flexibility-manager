# Karno heat pumps: from the setpoints and the tank intake temperature to the electrical power (notes v2 §5.6).
#   ASHP (modulated)  heat   Q_k = clip(Q_{k−1} + γ·(ṁc_p·(SP_PAC − T_in,k) − Q_{k−1}), Q_min, Q_max,k),  Q = Q_0 at a start,
#                            Q_max,k = qmax0 + qmax1·T_air,k                        (Hoval inner loop)
#                     COP    η·(T_sup + 273.15)/(T_sup − T_air + b·Q)               (Carnot with a load term)
#   GSHP (on/off)     heat   Q_G
#                     COP    cop0 + cop_src·T_src + cop_sup·T_sup                   (affine)
#   both              T_sup = T_in + Q/ṁc_p,  P = Q/COP
# The fits are least squares on the 5-min snapshots of the heat meters and the electricity meters. Units: kW, °C, L/h.
#
# Sections: 1. constants and data   2. runs and samples   3. the maps   4. linear least squares and identifiability
#           5. the fits   6. checks

export load_heat_pumps, run_index, steady, hoval_heat, cop_ashp, cop_gshp, ashp_power, gshp_power, linear_fit,
       fit_qmax, fit_hoval, fit_cop_ashp, fit_cop_gshp, per_run, hp_scores, print_fit


## 1. Constants and data
const T_K    = 273.15               # 0 °C [K]
const RHO_CP = 1.161                # volumetric heat capacity of water [kWh/(m³K)] (rho_cp of the tank table)
const MCP_A  = NOM_FLOW * RHO_CP    # ASHP flow × heat capacity: 2.85 m³/h → 3.31 kW/K

"""
    load_heat_pumps(path_or_raw; t0 = DateTime(2026, 10, 2), t1 = DateTime(2026, 11, 10, 11, 25)) -> DataFrame

From the parquet (a path) or the raw table (`read_raw_table`): the heat-pump signals on the 5-min grid `t0, t0 + 5 min, …, t1 − 5 min` (UTC), as logged: each value is the
snapshot at its time stamp (no counter differences, no interpolation; missing = NaN). Heat and power must be
taken at the same instant as the temperatures here, which is why this does not reuse `load_karno`.

Columns (kW, °C, L/h, %):
- `time`, `T_air` outdoor air, `SP_PAC` ASHP outlet setpoint: SP_ASHP_Max when f_SP_cold is set (cold mode),
  else SP_ASHP_Min (a missing flag counts as mild mode)
- ASHP: `dV_A` flow, `Q_A` heat (dQ_ASHP), `P_A` electricity (P_el_ASHP / 1000), `T_inA` intake from the
  tank (return meter T_ASHP_ret_TM), `T_outA` outlet (T_ASHP_sup_TM), `nu_A` compressor speed
- GSHP: `dV_G`, `Q_G`, `P_G`, `T_inG`, `T_outG` (same meters), `T_src` brine into the evaporator (T_GSHP_evap_in)
"""
load_heat_pumps(path::AbstractString; kw...) = load_heat_pumps(read_raw_table(path); kw...)

function load_heat_pumps(raw::AbstractDataFrame; t0 = DateTime(2026, 10, 2), t1 = DateTime(2026, 11, 10, 11, 25))
    # -- 1. The row of each time stamp of the raw table (the first match, as in load_karno) --
    row_of = Dict{DateTime,Int}()
    for (i, τ) in enumerate(raw.UTC_DateTime)
        if !ismissing(τ) && !haskey(row_of, τ)
            row_of[τ] = i
        end
    end

    # -- 2. The 5-min grid; a column on the grid (NaN where missing) and a flag (false where missing) --
    grid = collect(t0:Minute(5):t1-Minute(5))
    col(name)  = [haskey(row_of, τ) && !ismissing(raw[row_of[τ], name]) ? Float64(raw[row_of[τ], name]) : NaN for τ in grid]
    flag(name) = [haskey(row_of, τ) && coalesce(raw[row_of[τ], name], false) for τ in grid]

    # -- 3. The data frame --
    return DataFrame(time = grid, T_air = col(:T_air), SP_PAC = ifelse.(flag(:f_SP_cold), col(:SP_ASHP_Max), col(:SP_ASHP_Min)),
                     # ASHP
                     dV_A = col(:dV_ASHP), Q_A = col(:dQ_ASHP), P_A = col(:P_el_ASHP) ./ 1000,
                     T_inA = col(:T_ASHP_ret_TM), T_outA = col(:T_ASHP_sup_TM), nu_A = col(:nu_ASHP),
                     # GSHP
                     dV_G = col(:dV_GSHP), Q_G = col(:dQ_GSHP), P_G = col(:P_el_GSHP) ./ 1000,
                     T_inG = col(:T_GSHP_ret_TM), T_outG = col(:T_GSHP_sup_TM), T_src = col(:T_GSHP_evap_in))
end


## 2. Runs and samples
"""
    run_index(on) -> Vector{Int}

The run of each sample: 1, 2, … for the stretches of consecutive `on` samples in time order, 0 outside them.
Used to sum per run and as the clusters of the standard errors.
"""
function run_index(on)
    idx = zeros(Int, length(on))
    for (j, r) in enumerate(segments(on; min_length = 1))
        idx[r] .= j
    end
    return idx
end

"""
    steady(on, ok; skip = 1) -> BitVector

Samples where `ok` holds, inside a run of `on`, after its first `skip` samples. The first sample of a run
contains the start somewhere inside its 5 minutes, so its heat and power snapshots are not at steady
operation (GSHP heat median 38 kW there against 41 kW later).
"""
function steady(on, ok; skip = 1)
    keep = falses(length(on))
    for r in segments(on; min_length = 1)
        keep[first(r)+skip:last(r)] .= true             # empty when the run is not longer than `skip`
    end
    return keep .& ok
end


## 3. The maps (p: a NamedTuple of parameter values, e.g. parvalues of the saved table)
"""
    hoval_heat(SP, T_in, T_air, on, p) -> Vector{Float64}

ASHP heat [kW] of each 5-min sample from the Hoval inner loop (notes v2 §5.6, steps 2–3), NaN while off:

    Q_k = Q_0                                                              first sample of a run
    Q_k = min(max(Q_{k−1} + γ·(ṁc_p·(SP_k − T_in,k) − Q_{k−1}), Q_min), Q_max,k)   after it
    Q_max,k = qmax0 + qmax1·T_air,k                                        full speed falls with the outdoor air

with ṁc_p = `MCP_A` and γ = `p.gamma`. The gap ṁc_p·(SP − T_in) − Q equals ṁc_p·(SP − T_out): integral
action on the outlet temperature, written in heat units. min/max (rather than clamp) pass a NaN input on,
so a missing reading makes the rest of its run NaN instead of a silent value.
"""
function hoval_heat(SP, T_in, T_air, on, p)
    Q = fill(NaN, length(on))
    for k in eachindex(on)
        if !on[k]
            continue
        end
        if k == 1 || !on[k-1]
            Q[k] = p.Q_0                                        # first sample of a run
        else
            need = MCP_A * (SP[k] - T_in[k])                    # heat that would put the outlet at SP
            Qmax = p.qmax0 + p.qmax1 * T_air[k]
            Q[k] = min(max(Q[k-1] + p.gamma * (need - Q[k-1]), p.Q_min), Qmax)
        end
    end
    return Q
end

"""
    cop_ashp(T_sup, T_air, Q, p)

ASHP COP (notes v2 §5.6, step 5): the Carnot COP between the outlet water and the outdoor air, with an extra
lift b·Q inside the heat exchangers that grows with the heat rate:

    COP = η·(T_sup + 273.15)/(T_sup − T_air + b·Q)          η = p.eta, b = p.b [K/kW]
"""
cop_ashp(T_sup, T_air, Q, p) = p.eta * (T_sup + T_K) / (T_sup - T_air + p.b * Q)

"""
    cop_gshp(T_src, T_sup, p)

GSHP COP, affine in the brine temperature into the evaporator and the outlet temperature:

    COP = cop0 + cop_src·T_src + cop_sup·T_sup
"""
cop_gshp(T_src, T_sup, p) = p.cop0 + p.cop_src * T_src + p.cop_sup * T_sup

"""
    ashp_power(Q, T_in, T_air, p) -> (T_sup, COP, P)

The rest of the ASHP chain for a heat Q (steps 4–6): outlet T_sup = T_in + Q/ṁc_p, COP from `cop_ashp`,
electrical power P = Q/COP [kW]. Element-wise on vectors.
"""
function ashp_power(Q, T_in, T_air, p)
    T_sup = T_in .+ Q ./ MCP_A
    COP   = cop_ashp.(T_sup, T_air, Q, Ref(p))
    return (T_sup = T_sup, COP = COP, P = Q ./ COP)
end

"""
    gshp_power(T_in, T_src, p) -> (T_sup, COP, P)

The GSHP chain while it runs: heat Q_G, outlet T_sup = T_in + Q_G/(flow_G·ρc_p), COP from `cop_gshp`,
P = Q_G/COP [kW]. Element-wise on vectors.
"""
function gshp_power(T_in, T_src, p)
    T_sup = T_in .+ p.Q_G / (p.flow_G * RHO_CP)
    COP   = cop_gshp.(T_src, T_sup, Ref(p))
    return (T_sup = T_sup, COP = COP, P = p.Q_G ./ COP)
end


## 4. Linear least squares and identifiability
"""
    linear_fit(X, y; w = ones(length(y)), groups = 1:length(y)) -> NamedTuple

Weighted least squares  min_β Σ_k w_k·(y_k − X_k·β)²  (QR of √w·X), with what shows whether β is identified:

- `β`, `se`: estimate and standard error. The covariance is the cluster-robust sandwich
      V = A⁻¹·(Σ_g s_g s_gᵀ)·A⁻¹ · G/(G − 1)·(n − 1)/(n − p),   A = Xᵀ W X,   s_g = Σ_{k ∈ g} w_k·e_k·X_kᵀ
  with one cluster g per heat-pump run: the residuals of one run are correlated, so treating the 5-min
  samples as independent would understate the errors.
- `cor`: correlation matrix of β (from V).
- `cond`: condition number of √w·X with its columns scaled to unit length (collinearity of the
  regressors, whatever their units; above about 1e3 the data hardly separate the coefficients).
- `rms` = √(mean of w·e²), `e` residuals, `n` samples, `G` clusters.
"""
function linear_fit(X, y; w = ones(length(y)), groups = collect(1:length(y)))
    n, p = size(X)
    sw   = sqrt.(w)
    Xw   = sw .* X
    β    = qr(Xw) \ (sw .* y)
    e    = y .- X * β

    # Cluster-robust covariance: scores summed per cluster
    cluster = Dict(g => j for (j, g) in enumerate(unique(groups)))     # cluster label → 1..G
    G       = length(cluster)
    S       = zeros(G, p)
    for k in 1:n
        S[cluster[groups[k]], :] .+= w[k] * e[k] .* X[k, :]
    end
    Ainv = inv(Symmetric(Xw' * Xw))
    V    = Ainv * (S' * S) * Ainv * (G / (G - 1)) * ((n - 1) / (n - p))
    se   = sqrt.(diag(V))

    Xs = Xw ./ sqrt.(sum(abs2, Xw; dims = 1))                           # unit-length columns
    return (β = β, se = se, V = V, cor = V ./ (se * se'), cond = cond(Xs), rms = sqrt(mean(w .* e .^ 2)), e = e, n = n, G = G)
end

"""
    print_fit(title, names, est, se, cor; cond = NaN, extra = "")

Estimate, standard error, relative standard error and correlation matrix of a fit, one line per parameter.
"""
function print_fit(title, names, est, se, cor; cond = NaN, extra = "")
    println(title, isnan(cond) ? "" : @sprintf("   (condition number %.3g)", cond), extra)
    @printf("  %-8s %11s %10s %7s   correlation\n", "", "estimate", "se", "se/|θ|")
    for i in eachindex(names)
        corr = join([@sprintf("%6.2f", cor[i, j]) for j in 1:i], " ")
        @printf("  %-8s %11.5g %10.3g %6.1f%%   %s\n", names[i], est[i], se[i], 100 * se[i] / abs(est[i]), corr)
    end
end


## 5. The fits
"""
    fit_qmax(d, sel, groups) -> NamedTuple

Full-speed heat of the ASHP, affine in the outdoor air: Q_A = qmax0 + qmax1·T_air, least squares on the
samples `sel` (full speed, steady), clusters `groups` (the run of each sample). Gives `qmax0`, `qmax1` and the
`linear_fit` result `f`.
"""
function fit_qmax(d, sel, groups)
    X = [ones(count(sel)) d.T_air[sel]]
    f = linear_fit(X, d.Q_A[sel]; groups = groups[sel])
    return (qmax0 = f.β[1], qmax1 = f.β[2], f = f)
end

"""
    fit_hoval(d, on, sel, qmax; Q_min = 10:0.25:14, Q_0 = 8:0.5:22, gamma = 0.1:0.01:0.6) -> NamedTuple

The other three parameters of `hoval_heat` (Q_min, Q_0, γ), with Q_max(T_air) from `fit_qmax`, by a grid
search on the heat RMSE over the samples `sel` (the ASHP pump on, `on`; defrost left out). The law is a
recursion with a clip, not smooth in its parameters, hence the grid (as the notes).

Gives `p` (the five parameters), `rmse` [kW], and `profile`: for each of the three, the best RMSE over the other
two at each grid value. A flat profile around the minimum means a weakly identified parameter.
"""
function fit_hoval(d, on, sel, qmax; Q_min = 10:0.25:14, Q_0 = 8:0.5:22, gamma = 0.1:0.01:0.6)
    grid = (Q_min = Q_min, Q_0 = Q_0, gamma = gamma)
    R    = fill(Inf, length(Q_min), length(Q_0), length(gamma))        # RMSE at each grid point
    for (i, a) in enumerate(Q_min), (j, b) in enumerate(Q_0), (l, c) in enumerate(gamma)
        p = (Q_min = a, Q_0 = b, gamma = c, qmax0 = qmax.qmax0, qmax1 = qmax.qmax1)
        e = hoval_heat(d.SP_PAC, d.T_inA, d.T_air, on, p)[sel] .- d.Q_A[sel]
        R[i, j, l] = sqrt(mean(abs2, e))
    end
    if any(isnan, R)
        error("fit_hoval: NaN heat on the selected samples (a missing SP_PAC, T_inA or T_air inside a run)")
    end
    i, j, l = Tuple(argmin(R))
    p       = (Q_min = Q_min[i], Q_0 = Q_0[j], gamma = gamma[l], qmax0 = qmax.qmax0, qmax1 = qmax.qmax1)
    profile = (Q_min = vec(minimum(R; dims = (2, 3))), Q_0 = vec(minimum(R; dims = (1, 3))), gamma = vec(minimum(R; dims = (1, 2))))
    return (p = p, rmse = R[i, j, l], grid = grid, profile = profile)
end

"""
    fit_cop_ashp(d, sel, groups) -> NamedTuple

η and b of `cop_ashp` by least squares on the electrical power. With θ1 = 1/η and θ2 = b/η,

    P = Q/COP = θ1·Q·(T_sup − T_air)/(T_sup + 273.15) + θ2·Q²/(T_sup + 273.15)

is linear in (θ1, θ2), so `linear_fit` gives the exact least-squares estimate from the measured heat Q_A,
outlet T_outA, air T_air and power P_A of the samples `sel`. Then η = 1/θ1, b = θ2/θ1, and their covariance by
the delta method, J·V_θ·Jᵀ with J = ∂(η, b)/∂(θ1, θ2) = [−1/θ1²  0; −θ2/θ1²  1/θ1].
"""
function fit_cop_ashp(d, sel, groups)
    Q, Ts, Ta = d.Q_A[sel], d.T_outA[sel], d.T_air[sel]
    X = [Q .* (Ts .- Ta) ./ (Ts .+ T_K)  Q .^ 2 ./ (Ts .+ T_K)]
    f = linear_fit(X, d.P_A[sel]; groups = groups[sel])
    θ1, θ2 = f.β
    J  = [-1/θ1^2 0; -θ2/θ1^2 1/θ1]
    V  = J * f.V * J'
    se = sqrt.(diag(V))
    return (eta = 1 / θ1, b = θ2 / θ1, se = se, cor = V ./ (se * se'), f = f)
end

"""
    fit_cop_gshp(d, on, sel, groups) -> NamedTuple

cop0, cop_src, cop_sup of `cop_gshp` by weighted least squares on the measured COP = Q_G/P_G of the samples
`sel` (outlet T_outG, brine T_src), weight w = (P²/Q)² per sample. To first order the error in power is

    P̂ − P = Q/COP̂ − Q/COP ≈ (COP − COP̂)·P²/Q,

so √w times the COP residual is the error in electrical power [kW]: the fit stays linear in the coefficients
and minimises Σ (P̂ − P)² to first order (`f.rms` ≈ RMS power error). Also the median heat `Q_G` [kW] and
flow `flow_G` [m³/h] over the samples `on` (compressor running), for the on/off chain `gshp_power`.
"""
function fit_cop_gshp(d, on, sel, groups)
    Q, P = d.Q_G[sel], d.P_G[sel]
    X = [ones(count(sel)) d.T_src[sel] d.T_outG[sel]]
    f = linear_fit(X, Q ./ P; w = (P .^ 2 ./ Q) .^ 2, groups = groups[sel])
    heat = filter(!isnan, d.Q_G[on])
    flow = filter(!isnan, d.dV_G[on]) ./ 1000
    return (cop0 = f.β[1], cop_src = f.β[2], cop_sup = f.β[3], Q_G = median(heat), flow_G = median(flow), f = f)
end


## 6. Checks
"""
    per_run(runs, sel, meas, pred) -> DataFrame

Measured and predicted energy [kWh] of each run: the sum over its samples in `sel` times the 5-min step.
`runs` is the run of each sample (`run_index`). Columns: `run`, `first` (its first sample in `sel`), `meas`, `pred`.
"""
function per_run(runs, sel, meas, pred)
    out = DataFrame(run = Int[], first = Int[], meas = Float64[], pred = Float64[])
    for j in sort(unique(runs[sel]))
        rows = findall(k -> sel[k] && runs[k] == j, eachindex(runs))
        push!(out, (j, rows[1], sum(meas[rows]) * DT, sum(pred[rows]) * DT))
    end
    return out
end

"""
    hp_scores(meas, pred, sel, runs) -> NamedTuple

How well `pred` follows `meas` on the samples `sel`. Per sample: `rmse` and `r2` = 1 − MSE/var(meas).
Per run (`per_run`): `ratio` = Σ pred/Σ meas over the runs and `cor`, the correlation of the run energies;
`n` samples, `n_runs` runs.
"""
function hp_scores(meas, pred, sel, runs)
    e  = pred[sel] .- meas[sel]
    pr = per_run(runs, sel, meas, pred)
    return (rmse = sqrt(mean(abs2, e)), r2 = 1 - mean(abs2, e) / var(meas[sel]), ratio = sum(pr.pred) / sum(pr.meas),
            cor = nrow(pr) > 2 ? cor(pr.meas, pr.pred) : NaN, n = count(sel), n_runs = nrow(pr))
end
