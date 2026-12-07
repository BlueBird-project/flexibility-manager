# Karno buffer tank TK6.01: front model with a variable front thickness (HYW), any number of hot and cold layers.
# Port of build_hy in ~/karno_layered_search/code/hybrid/lib_hybrid.R (options fw = thickness, byp = bypass), and
# its heat-conserving form e_jet (conserving = true; study variant c2j in ~/karno_layered_search/julia_check/startfix).
#
# Sections: 1. the model and its configuration   2. the drift   3. the drift of the heat-conserving model (e_jet)
#           4. outputs and noise   5. the model for the filter, prior and data segments

export TankModel, state_names, required_parameters, tank_sde, initial_state, tank_segments, tank_trajectory, INPUTS, OUTPUTS

"Model inputs, in the order of the input vector `u`."
const INPUTS = (:H, :T_sup, :q, :T_r, :V_dist, :sig, :flow_A)

"Observed outputs, in the order of the output vector `y`."
const OUTPUTS = (:T_top, :T_bot, :T_ret)


## 1. The model and its configuration
"""
    TankModel(; n_hot = 1, n_cold = 1, thickness = true, bypass = false, conserving = false)

Front model of the 2.5 m³ tank. `conserving = true` gives the heat-conserving model e_jet (see the end of
this docstring); `conserving = false` the original HYW model below. Volumes in m³, flows in m³/h, time in h, heat in kW, temperatures in °C.

Geometry (from the top): cap V1 above the top port (TT6.01) │ band V_band between the two ports │
stirred layer V_b at the bottom port (TT6.02) │ foot V4. The HP supply enters at the top port, the
district draws there; the HP intake and the district return are at the bottom port.

The band holds a hot zone above a front and a cold zone below it. `x` is the volume between the top port
and the front (x < 0: front above the port, x > V_band: front at the bottom). The hot zone (volume V_h)
is split into `n_hot` layers, the cold zone (V_c) into `n_cold` layers of equal volume; layer boundaries
stretch with the front, so the front itself never smears numerically.

# States (`state_names`)
    x               front position [m³ below the top port]
    Th1 … Th_nhot   hot layers, Th1 at the top port, Th_nhot at the front
    C1 … C_ncold    cold layers, C1 at the front, C_ncold at the band bottom (HP intake)
    Tb              stirred layer at the bottom port (TT6.02, district return)
    T1              cap above the top port
    T4              foot below the bottom port
    Tm              ASHP return meter (pipe volume Vm, sees C_ncold while the ASHP flows)
    lw              log of the front thickness at TT6.01 [log m³] (only with `thickness = true`)

# Inputs (`INPUTS`)
    H = flow_A + flow_G   HP flow;  T_sup supply temperature;  q district heat [kW];  T_r district return;
    V_dist district flow;  sig = min(H/2.85, 1);  flow_A ASHP flow

# Outputs (`OUTPUTS`), each with white noise of sd s_top, s_bot, s_ret
    T_top = T_tp = C1 + (Th1 − C1)·σ(x/w)    (w = exp(lw), or the constant wt)
    T_bot = Tb
    T_ret = Tm

# Algebraic relations (σ(z) = 1/(1 + e⁻ᶻ), sp(z) = log(1 + eᶻ))
    sj     = σ((x − V_band)/wj)                 front at the band bottom
    s_ind  = σ(−x/w_indic)                      front above the top port
    s_in   = (1 − sj)(1 − s_ind)                front inside the band
    x_stop = σ((x + x_min)/we)                  the draw stops lifting the front at x = −x_min
    f      = σ((T_sup − T1)/wf)                 inflow hotter than the cap: it rises into the cap
    fc     = f·(1 − H²/(H² + Hb²))  with bypass, else fc = f   (share through the cap)
    T_feed = (1 − fc)·T_sup + fc·T1             water entering the hot zone at the top port
    e      = β·H·(1 − σ(x/we))                  entrainment of cold water, front above the port
    V_h    = V_h_min + we·sp(x/we)
    V_c    = V_c_min + we·sp((V_band − V_h + V_h_min)/we)
    ΔT     = 1 + wT·sp((T_tp − T_r − 1)/wT)     district temperature drop (> 1 K)
    D_q    = (q + ua_p·(T_tp − T_amb))/(ρc·ΔT)  district flow implied by the heat
    D      = D_q + (V_dist − D_q)·σ(−(V_dist − D_q)/wD)   = soft min(D_q, V_dist)
    Fu, Fd = wS·sp((D − H)/wS), wS·sp((H − D)/wS)         net up / down flow in the band
    G1     = g1 + g1H·H                         cap ↔ port-level exchange flow
  front thickness (thickness = true):
    Rf     = (0.1 + wR2·sp((T_sup − C_ncold)/wR2))/(H² + 0.1)     inlet Richardson number
    lw_eq  = log(wr) − nw·log(Rf/0.75), softly clipped to [log 0.02, log 0.4]  → lw_eqc

# Dynamics  (each layer also loses k·(T_amb − T) to the room; dw: independent Wiener processes)
    dx  = (H(1 − sj) − D·x_stop + e) dt + s_x dw
    hot layer i (volume V_h/n_hot):  dTh_i = (Σ flows_i)/(V_h/n_hot) dt + s_Th dw
        top port (i = 1):   H(T_feed − Th1) + e(C1 − Th1) + (1 − s_ind)·G1·(T1 − Th1)
        interface j|j+1:    Fd·a_j·(Th_j − Th_{j+1}) into j+1,  Fu·a_j·(Th_{j+1} − Th_j) into j,  a_j = 1 − (j/n_hot)·s_in
                            plus exchange X_j·(difference) both ways, X_j = kd·n_hot/V_h + ginv·σ((Th_{j+1} − Th_j)/wb)
    cold layer i (volume V_c/n_cold): dC_i = (Σ flows_i)/(V_c/n_cold) dt + s_Tc dw
        from above (front for i = 1, from Th_nhot):  Fd·b_{i−1}·(T_above − C_i),  b_j = j/n_cold + (1 − j/n_cold)(1 − s_in)
        interface i|i+1:    Fu·b_i·(C_{i+1} − C_i) into i,  exchange X_i·(difference) both ways, X_i = kd·n_cold/V_c + ginv·σ((C_{i+1} − C_i)/wb)
        bottom (i = n_cold): (D + K·sig + eps_b·D)·(Tb − C_ncold);   front above the port (i = 1): s_ind·G1·(T1 − C1)
    dTb = (D(T_r − Tb) + (K·sig + eps_b·D)(C_ncold − Tb) + g4(T4 − Tb))/V_b dt + s_Tb dw
    dT1 = (fc·H(T_sup − T1) + G1(T_tp − T1))/V1 dt + s_T1 dw
    dT4 = g4(Tb − T4)/V4 dt + s_T4 dw
    dTm = (flow_A(C_ncold − Tm)/Vm + km(T_amb − Tm)) dt + s_Tm dw          (km replaces k)
    dlw = H/Vw·(lw_eqc − lw) dt + s_lw dw

The grid-relative flow factors a_j, b_j: while the front moves with the water (s_in = 1) no water crosses
the front, and the share crossing a layer boundary grows linearly to the full net flow at the fixed
end (top port for the hot zone, band bottom for the cold zone); with the front at rest (s_in = 0) the
full net flow crosses every boundary. With n_hot = 1 this is exactly build_hy of the R study code (any n_cold).

# The heat-conserving model e_jet (`conserving = true`; no bypass)
The original model loses heat at the top port (cap exchange weights, entrainment with the front pinned) and at
the band bottom. e_jet keeps the states, outputs and noise above and changes three things:

1. Volumes and band flows from the volume balance of every layer:
       V_h = V_h_min + we·sp(x/we) − we·sp((x − V_band)/we)     (capped at the band bottom),  V_c = V_band + V_h_min + V_c_min − V_h
   The draw D leaves through the top port as ω·D from Th1 and (1 − ω)·D from C1, ω = σ(x/w) (the weight of
   Th1 in the TT6.01 reading). The flow across each layer boundary is what the layers above it gain minus
   the growth of their volume (dV_h = V_h'(x)·dx, shared equally by the layers of a zone), carried upwind:
   a downward flux K brings the water of the layer above, an upward one that of the layer below
   (K split into down / up parts by the smooth max wS·sp(±K/wS)).
2. One jet ratio ε (`eps_j`) for all mixing by the heat pump inflow at the top port, in place of β and g1H:
       cap exchange       G1 = g1 + ε·H, with Th1 (weight ω) and C1 (weight 1 − ω)
       entrainment        e  = ε·H·(1 − ω), water of C1 into the hot zone (moves the front by e)
3. The tank loss rate `k` is meant to be fitted (the original model's internal losses are gone).

Front position: dx = H(1 − sj) − D·x_stop + e. Hot layer 1 gets H(T_feed − Th1) + e(C1 − Th1) + ω·G1(T1 − Th1);
C1 gets (1 − ω)·G1(T1 − C1); the bottom, cap, foot, meter and thickness equations are those above.
The heat content V1·T1 + (V_h/n_hot)·ΣTh_i + (V_c/n_cold)·ΣC_i + V_b·Tb + V4·T4 then changes only by the heat pumps
H(T_sup − C_ncold), the district D(T_r − T_tp) and the losses k·V(T_amb − T) (checked to 1e-13 on random states).
Fitted with the UKF on the fit data (n_cold = 3): ε = 8.08, NLL 978.7 (results/HYW3u_ej_pars.csv).
"""
struct TankModel{NH,NC,FW,BY,CO} end
function TankModel(; n_hot = 1, n_cold = 1, thickness = true, bypass = false, conserving = false)
    if conserving && bypass
        error("TankModel: the heat-conserving model (conserving = true) has no cap bypass")
    end
    return TankModel{n_hot,n_cold,thickness,bypass,conserving}()
end

"Number of states: x, the hot layers, the cold layers, Tb, T1, T4, Tm, and lw with the thickness state."
nstates(::TankModel{NH,NC,FW}) where {NH,NC,FW} = 5 + NH + NC + FW

"State names in the order of the state vector."
function state_names(::TankModel{NH,NC,FW}) where {NH,NC,FW}
    state_list = [:x]
    for i in 1:NH
        push!(state_list, Symbol("Th$i"))
    end
    for i in 1:NC
        push!(state_list, Symbol("C$i"))
    end
    append!(state_list, [:Tb, :T1, :T4, :Tm])
    if FW
        push!(state_list, :lw)
    end
    return state_list
end

"""
    required_parameters(m) -> Vector{Symbol}

Every parameter the model uses with this configuration (fixed or fitted). `check_parameters` compares a table with it.
"""
function required_parameters(::TankModel{NH,NC,FW,BY,CO}) where {NH,NC,FW,BY,CO}
    p = [:V_band, :V1, :V4, :V_b, :V_h_min, :V_c_min, :Vm, :k, :km, :T_amb, :rho_cp, :ua_p,
         :beta, :g1, :g1H, :g4, :K, :eps_b, :wj, :we, :w_indic, :wf, :x_min, :wT, :wD, :wS,
         :s_x, :s_Th, :s_Tc, :s_Tb, :s_T1, :s_T4, :s_Tm, :s_top, :s_bot, :s_ret]
    if CO
        filter!(n -> !(n in (:beta, :g1H)), p)      # replaced by the jet ratio
        push!(p, :eps_j)
    end
    if NH > 1 || NC > 1
        append!(p, [:kd, :ginv, :wb])               # exchange between layers
    end
    if FW
        append!(p, [:wr, :nw, :Vw, :wR2, :s_lw])    # front thickness as a state
    else
        push!(p, :wt)                               # constant front thickness
    end
    if BY
        push!(p, :Hb)                               # bypass of the cap
    end
    return p
end


## 2. The drift
σ(z)  = 1 / (1 + exp(-z))           # logistic switch
sp(z) = log1p(exp(z))               # softplus, a smooth max(z, 0)

"""
    drift(m, s, u, p) -> SVector

dx/dt of the tank (see `TankModel`). `s`: state vector, `u`: input vector (`INPUTS` order), `p`: parameter NamedTuple.
"""
function drift(m::TankModel{NH,NC,FW,BY,false}, s, u, p) where {NH,NC,FW,BY}
    # -- States --
    x  = s[1]                                           # front position
    Th = ntuple(i -> s[1+i], Val(NH))                   # hot layers: Th[1] at the top port … Th[NH] at the front
    C  = ntuple(i -> s[1+NH+i], Val(NC))                # cold layers: C[1] at the front … C[NC] at the band bottom
    Tb = s[2+NH+NC]                                     # stirred layer at the bottom port
    T1 = s[3+NH+NC]                                     # cap
    T4 = s[4+NH+NC]                                     # foot
    Tm = s[5+NH+NC]                                     # ASHP return meter
    lw = FW ? s[6+NH+NC] : log(p.wt)                    # log front thickness

    # -- Inputs --
    H, T_sup, q, T_r, V_dist, sig, flow_A = u

    # -- Algebraic relations --
    sj     = σ((x - p.V_band) / p.wj)                   # front at the band bottom
    s_ind  = σ(-x / p.w_indic)                          # front above the top port
    s_in   = (1 - sj) * (1 - s_ind)                     # front inside the band
    x_stop = σ((x + p.x_min) / p.we)                    # the draw stops lifting the front at x = −x_min
    f      = σ((T_sup - T1) / p.wf)                     # inflow hotter than the cap: it rises into the cap
    fc     = BY ? f * (1 - H^2 / (H^2 + p.Hb^2)) : f    # share of the inflow through the cap
    T_feed = (1 - fc) * T_sup + fc * T1                 # water entering the hot zone at the top port
    T_tp   = C[1] + (Th[1] - C[1]) * σ(x / exp(lw))     # water at the top port (TT6.01)
    e      = p.beta * H * (1 - σ(x / p.we))             # entrainment of cold water, front above the port
    V_h    = p.V_h_min + p.we * sp(x / p.we)            # hot-zone volume
    V_c    = p.V_c_min + p.we * sp((p.V_band - V_h + p.V_h_min) / p.we)    # cold-zone volume
    ΔT     = 1 + p.wT * sp((T_tp - T_r - 1) / p.wT)     # district temperature drop (> 1 K)
    D_q    = (q + p.ua_p * (T_tp - p.T_amb)) / (p.rho_cp * ΔT)            # district flow implied by the heat
    D      = D_q + (V_dist - D_q) / (1 + exp((V_dist - D_q) / p.wD))       # soft min(D_q, V_dist): the draw
    Fu     = p.wS * sp((D - H) / p.wS)                  # net upward flow in the band
    Fd     = p.wS * sp((H - D) / p.wS)                  # net downward flow in the band
    G1     = p.g1 + p.g1H * H                           # cap ↔ port-level exchange flow

    # -- Front position --
    dx = H * (1 - sj) - D * x_stop + e

    # -- Heat flows into each layer [m³/h · K] --
    T  = promote_type(eltype(s), typeof(p.g1))
    rH = zeros(MVector{NH,T})                           # hot layers
    rC = zeros(MVector{NC,T})                           # cold layers

    # Hot layer 1, at the top port: inflow, entrainment, exchange with the cap
    rH[1] += H * (T_feed - Th[1]) + e * (C[1] - Th[1]) + (1 - s_ind) * G1 * (T1 - Th[1])

    # Boundaries inside the hot zone: net flow (grid-relative share a) and exchange X, both ways
    for j in 1:NH-1
        a = 1 - j / NH * s_in
        X = p.kd * NH / V_h + p.ginv * σ((Th[j+1] - Th[j]) / p.wb)
        rH[j+1] += Fd * a * (Th[j] - Th[j+1]) + X * (Th[j] - Th[j+1])
        rH[j]   += Fu * a * (Th[j+1] - Th[j]) + X * (Th[j+1] - Th[j])
    end

    # Cold layers, from the front (i = 1) down to the band bottom (i = NC)
    for i in 1:NC
        # From above: across the front (i = 1, water of the lowest hot layer) or from the cold layer above
        T_above = i == 1 ? Th[NH] : C[i-1]
        b_above = (i - 1) / NC + (1 - (i - 1) / NC) * (1 - s_in)          # grid-relative share b_{i−1}
        rC[i] += Fd * b_above * (T_above - C[i])

        # Boundary with the layer below: net upward flow and exchange
        if i < NC
            b_below = i / NC + (1 - i / NC) * (1 - s_in)                  # b_i
            X_below = p.kd * NC / V_c + p.ginv * σ((C[i+1] - C[i]) / p.wb)
            rC[i] += Fu * b_below * (C[i+1] - C[i]) + X_below * (C[i+1] - C[i])
        end

        # Boundary with the layer above: exchange (its net flow is counted above)
        if i > 1
            X_above = p.kd * NC / V_c + p.ginv * σ((C[i] - C[i-1]) / p.wb)
            rC[i] += X_above * (C[i-1] - C[i])
        end

        # Band bottom: return water through the stirred layer, mixing by the HP intake and by the draw
        if i == NC
            rC[i] += (D + p.K * sig + p.eps_b * D) * (Tb - C[NC])
        end

        # Front above the top port: the top cold layer exchanges with the cap
        if i == 1
            rC[i] += s_ind * G1 * (T1 - C[1])
        end
    end

    # Temperature rates: heat flow / layer volume, and the loss to the room
    dTh = ntuple(i -> rH[i] / (V_h / NH) + p.k * (p.T_amb - Th[i]), Val(NH))
    dC  = ntuple(i -> rC[i] / (V_c / NC) + p.k * (p.T_amb - C[i]), Val(NC))

    # -- Stirred layer, cap, foot, return meter --
    dTb = (D * (T_r - Tb) + (p.K * sig + p.eps_b * D) * (C[NC] - Tb) + p.g4 * (T4 - Tb)) / p.V_b + p.k * (p.T_amb - Tb)
    dT1 = (fc * H * (T_sup - T1) + G1 * (T_tp - T1)) / p.V1 + p.k * (p.T_amb - T1)
    dT4 = p.g4 / p.V4 * (Tb - T4) + p.k * (p.T_amb - T4)
    dTm = flow_A / p.Vm * (C[NC] - Tm) + p.km * (p.T_amb - Tm)

    # -- Front thickness: relaxes to its charging value while the HP flows --
    if FW
        Rf     = (0.1 + p.wR2 * sp((T_sup - C[NC]) / p.wR2)) / (H^2 + 0.1)    # inlet Richardson number
        lw_eq  = log(p.wr) - p.nw * log(Rf / 0.75)                            # target log thickness
        lw_c1  = lw_eq - 0.1 * sp((lw_eq + 0.9163) / 0.1)                     # soft upper clip at log(0.4)
        lw_eqc = -3.912 + 0.1 * sp((lw_c1 + 3.912) / 0.1)                     # soft lower clip at log(0.02)
        dlw    = H / p.Vw * (lw_eqc - lw)
        return SVector(dx, dTh..., dC..., dTb, dT1, dT4, dTm, dlw)
    end
    return SVector(dx, dTh..., dC..., dTb, dT1, dT4, dTm)
end


## 3. The drift of the heat-conserving model (e_jet)
"Softplus log(1 + eᶻ) without overflow for large z (the flux splits of e_jet)."
sp_stable(z) = max(z, zero(z)) + log1p(exp(-abs(z)))

"""
    drift(m::TankModel{NH,NC,FW,false,true}, s, u, p) -> SVector

dx/dt of the heat-conserving model e_jet (see `TankModel`). Same states, inputs and parameters as the
original drift, with `eps_j` in place of `beta` and `g1H`.
"""
function drift(m::TankModel{NH,NC,FW,false,true}, s, u, p) where {NH,NC,FW}
    # -- States --
    x  = s[1]                                           # front position
    Th = ntuple(i -> s[1+i], Val(NH))                   # hot layers: Th[1] at the top port … Th[NH] at the front
    C  = ntuple(i -> s[1+NH+i], Val(NC))                # cold layers: C[1] at the front … C[NC] at the band bottom
    Tb = s[2+NH+NC]                                     # stirred layer at the bottom port
    T1 = s[3+NH+NC]                                     # cap
    T4 = s[4+NH+NC]                                     # foot
    Tm = s[5+NH+NC]                                     # ASHP return meter
    lw = FW ? s[6+NH+NC] : log(p.wt)                    # log front thickness

    # -- Inputs --
    H, T_sup, q, T_r, V_dist, sig, flow_A = u

    # -- Algebraic relations --
    sj     = σ((x - p.V_band) / p.wj)                   # front at the band bottom
    x_stop = σ((x + p.x_min) / p.we)                    # the draw stops lifting the front at x = −x_min
    f      = σ((T_sup - T1) / p.wf)                     # inflow hotter than the cap: it rises into the cap
    T_feed = (1 - f) * T_sup + f * T1                   # water entering the hot zone at the top port
    ω      = σ(x / exp(lw))                             # weight of Th1 in the water at the top port
    T_tp   = C[1] + (Th[1] - C[1]) * ω                  # water at the top port (TT6.01)
    V_h    = p.V_h_min + p.we * sp(x / p.we) - p.we * sp((x - p.V_band) / p.we)     # hot zone, capped at the band bottom
    V_c    = p.V_band + p.V_h_min + p.V_c_min - V_h     # cold zone: the rest of the band
    ΔT     = 1 + p.wT * sp((T_tp - T_r - 1) / p.wT)     # district temperature drop (> 1 K)
    D_q    = (q + p.ua_p * (T_tp - p.T_amb)) / (p.rho_cp * ΔT)            # district flow implied by the heat
    D      = D_q + (V_dist - D_q) / (1 + exp((V_dist - D_q) / p.wD))       # soft min(D_q, V_dist): the draw
    G1     = p.g1 + p.eps_j * H                         # cap exchange: the jet, from above the port
    e      = p.eps_j * H * (1 - ω)                      # entrainment: the jet, from the cold water below the port

    # -- Front position and growth of the hot zone --
    dx  = H * (1 - sj) - D * x_stop + e
    dVh = (σ(x / p.we) - σ((x - p.V_band) / p.we)) * dx                  # dV_h = V_h'(x) dx

    # -- Heat flows into each layer [m³/h · K] --
    T  = promote_type(eltype(s), typeof(p.g1))
    rH = zeros(MVector{NH,T})                           # hot layers
    rC = zeros(MVector{NC,T})                           # cold layers

    # Exchange between neighbouring layers, both ways
    for j in 1:NH-1
        X = p.kd * NH / V_h + p.ginv * σ((Th[j+1] - Th[j]) / p.wb)
        rH[j+1] += X * (Th[j] - Th[j+1])
        rH[j]   += X * (Th[j+1] - Th[j])
    end
    for j in 1:NC-1
        X = p.kd * NC / V_c + p.ginv * σ((C[j+1] - C[j]) / p.wb)
        rC[j+1] += X * (C[j] - C[j+1])
        rC[j]   += X * (C[j+1] - C[j])
    end

    # Band bottom: return water through the stirred layer, mixing by the HP intake and by the draw
    rC[NC] += (D + p.K * sig + p.eps_b * D) * (Tb - C[NC])

    # Top port: inflow and entrainment into hot layer 1, cap exchange with Th1 and C1
    rH[1] += H * (T_feed - Th[1]) + e * (C[1] - Th[1])
    rH[1] += ω * G1 * (T1 - Th[1])
    rC[1] += (1 - ω) * G1 * (T1 - C[1])

    # Hot zone: the flux below layer j is what layers 1 … j gain (H + e − ω·D into layer 1) minus their growth
    K_flux = zero(T)
    for j in 1:NH
        gain    = j == 1 ? H + e - ω * D : zero(T)
        K_flux += gain - dVh / NH
        down    = p.wS * sp_stable(K_flux / p.wS)       # downward part: water of layer j moves down
        up      = p.wS * sp_stable(-K_flux / p.wS)      # upward part: water from below moves up
        T_below = j < NH ? Th[j+1] : C[1]
        if j < NH
            rH[j+1] += down * (Th[j] - Th[j+1])
        else
            rC[1] += down * (Th[NH] - C[1])             # across the front
        end
        rH[j] += up * (T_below - Th[j])
    end

    # Cold zone: C1 loses (1 − ω)·D and the entrained water e; every cold layer shrinks as the hot zone grows
    G_flux = K_flux
    for i in 1:NC-1
        loss    = i == 1 ? -(1 - ω) * D - e : zero(T)
        G_flux += loss + dVh / NC
        down    = p.wS * sp_stable(G_flux / p.wS)
        up      = p.wS * sp_stable(-G_flux / p.wS)
        rC[i+1] += down * (C[i] - C[i+1])
        rC[i]   += up * (C[i+1] - C[i])
    end

    # Temperature rates: heat flow / layer volume, and the loss to the room
    dTh = ntuple(i -> rH[i] / (V_h / NH) + p.k * (p.T_amb - Th[i]), Val(NH))
    dC  = ntuple(i -> rC[i] / (V_c / NC) + p.k * (p.T_amb - C[i]), Val(NC))

    # -- Stirred layer, cap, foot, return meter (as the original model, no bypass) --
    dTb = (D * (T_r - Tb) + (p.K * sig + p.eps_b * D) * (C[NC] - Tb) + p.g4 * (T4 - Tb)) / p.V_b + p.k * (p.T_amb - Tb)
    dT1 = (f * H * (T_sup - T1) + G1 * (T_tp - T1)) / p.V1 + p.k * (p.T_amb - T1)
    dT4 = p.g4 / p.V4 * (Tb - T4) + p.k * (p.T_amb - T4)
    dTm = flow_A / p.Vm * (C[NC] - Tm) + p.km * (p.T_amb - Tm)

    # -- Front thickness: relaxes to its charging value while the HP flows (as the original model) --
    if FW
        Rf     = (0.1 + p.wR2 * sp((T_sup - C[NC]) / p.wR2)) / (H^2 + 0.1)    # inlet Richardson number
        lw_eq  = log(p.wr) - p.nw * log(Rf / 0.75)                            # target log thickness
        lw_c1  = lw_eq - 0.1 * sp((lw_eq + 0.9163) / 0.1)                     # soft upper clip at log(0.4)
        lw_eqc = -3.912 + 0.1 * sp((lw_c1 + 3.912) / 0.1)                     # soft lower clip at log(0.02)
        dlw    = H / p.Vw * (lw_eqc - lw)
        return SVector(dx, dTh..., dC..., dTb, dT1, dT4, dTm, dlw)
    end
    return SVector(dx, dTh..., dC..., dTb, dT1, dT4, dTm)
end


## 4. Outputs and noise
"""
    observe(m, s, p) -> SVector(T_top, T_bot, T_ret)

Noise-free outputs: the TT6.01 reading T_tp (front of thickness w = exp(lw) passing the sensor), Tb, Tm.
"""
function observe(::TankModel{NH,NC,FW}, s, p) where {NH,NC,FW}
    x    = s[1]
    Th1  = s[2]                                         # hot layer at the top port
    C1   = s[2+NH]                                      # cold layer at the front
    Tb   = s[2+NH+NC]                                   # stirred layer (TT6.02)
    Tm   = s[5+NH+NC]                                   # return meter
    w    = FW ? exp(s[6+NH+NC]) : p.wt                  # front thickness
    T_tp = C1 + (Th1 - C1) * σ(x / w)                   # TT6.01
    return SVector(T_tp, Tb, Tm)
end

"Diffusion standard deviations, one per state."
function σx(::TankModel{NH,NC,FW}, p) where {NH,NC,FW}
    s_hot  = ntuple(_ -> p.s_Th, Val(NH))               # one per hot layer
    s_cold = ntuple(_ -> p.s_Tc, Val(NC))               # one per cold layer
    if FW
        return SVector(p.s_x, s_hot..., s_cold..., p.s_Tb, p.s_T1, p.s_T4, p.s_Tm, p.s_lw)
    else
        return SVector(p.s_x, s_hot..., s_cold..., p.s_Tb, p.s_T1, p.s_T4, p.s_Tm)
    end
end

"Observation noise standard deviations of T_top, T_bot, T_ret."
σy(::TankModel, p) = SVector(p.s_top, p.s_bot, p.s_ret)


## 5. The model for the filter, prior and data segments
"""
    tank_sde(m) -> SDEModel

The tank as a generic `SDEModel` for the filter, the fit and the forecasts.
"""
function tank_sde(m::TankModel)
    f(s, u, p) = drift(m, s, u, p)
    h(s, p)    = observe(m, s, p)
    sx(p)      = σx(m, p)
    sy(p)      = σy(m, p)
    return SDEModel(f, h, sx, sy)
end

"""
    initial_state(m, T_top0, T_bot0) -> (x0, P0)

Prior at a segment start from the first readings (as seg_init in the R code): front 0.51 m³ below the
top port, hot layers at T_top0, cold layers, Tb, T4 and Tm at T_bot0, cap 0.5 K above T_top0, thickness 0.117 m³.
"""
function initial_state(::TankModel{NH,NC,FW}, T_top0, T_bot0) where {NH,NC,FW}
    # Mean, in the order x, Th, C, Tb, T1, T4, Tm, lw
    x0 = [0.51; fill(T_top0, NH); fill(T_bot0, NC); T_bot0; T_top0 + 0.5; T_bot0; T_bot0; FW ? [log(0.117)] : Float64[]]
    # Variances, in the same order (the covariance is diagonal)
    v0 = [0.09; fill(1.0, NH); fill(4.0, NC); 0.1; 1.0; 1.0; 4.0; FW ? [0.25] : Float64[]]
    n  = length(x0)
    return SVector{n}(x0), SMatrix{n,n}(diagm(v0))
end

"""
    tank_segments(m, d, ranges) -> Vector{Segment}

One `Segment` per index range of the data frame `d` (from `load_karno`): inputs in `INPUTS` order,
outputs in `OUTPUTS` order, time from 0 at the segment start, prior from `initial_state`.
"""
function tank_segments(m::TankModel, d, ranges)
    segs = map(ranges) do r
        u      = [SVector(ntuple(j -> d[i, INPUTS[j]], length(INPUTS))) for i in r]      # inputs, INPUTS order
        y      = [SVector(ntuple(j -> d[i, OUTPUTS[j]], length(OUTPUTS))) for i in r]    # observations, OUTPUTS order
        x0, P0 = initial_state(m, d.T_top[first(r)], d.T_bot[first(r)])
        t      = d.t[r] .- d.t[first(r)]                                                  # hours since the segment start
        Segment(t, u, y, x0, P0, r)
    end
    return segs
end

"""
    tank_trajectory(m, p, d, ranges; filter = :ukf) -> Trajectory

The filtered states of the tank over the index `ranges` of `d` (as `tank_segments`): `filtered_trajectory` with
20 RK4 sub-steps per sample (as in the fit), the state, output and input names, and the times `d.time`.
For `plot_trajectory` and `forecast_trajectory`; `filter = :cdekf` also gives the standard deviations of the states.
"""
function tank_trajectory(m::TankModel, p, d, ranges; filter = :ukf)
    return filtered_trajectory(tank_sde(m), p, tank_segments(m, d, ranges); filter, hmax = DT / 20,
                               state_names = state_names(m), output_names = OUTPUTS, input_names = INPUTS, time = d.time)
end
