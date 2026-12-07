# The plant as the NLP sees it along one arc of a plan: the priority heat pump running, or no heat pump. The same closed
# loop as the twin (`KarnoPlantModel`, twin.jl), made smooth so that ForwardDiff gives the derivatives in the states, the
# switch times and SP_PAC:
#
#   - no relay: the arc fixes whether the heat pump runs; the PLC's relay rules become constraints of the NLP
#   - the Hoval range limits [Q_min, Q_max(T_air)] are smooth (smooth min / max), not a clip
#   - the forecasts are blended at the 15-min block edges (`blend`), and so is the priority (ASHP or GSHP)
#
#   y = (tank states s, Hoval heat Q, cost, electricity), integrated by RK4 with M sub-steps per shooting interval
#
# Sections: 1. the arc model   2. the right-hand side   3. one shooting interval   4. heat in the tank

export ArcModel, interval_map, tank_heat

const M_SUB    = 60                     # RK4 sub-steps per shooting interval (7.5 s for a 7.5-min interval)
const G_LIM    = 10.0                   # Hoval: rate of approach to a range limit, κ·G_LIM [1/h]
const E_SMOOTH = 0.5                    # Hoval: corner width of the smooth min / max [kW]


## 1. The arc model
"""
    ArcModel(pl::Plant, fc::Forecast; M = M_SUB)

What the arc model needs: the tank model and its parameters, the heat-pump parameters, the position of the HP intake C3
in the tank state, the Hoval rate κ [1/h] and the ASHP electricity map (all from the twin's `Plant`, so the controller
predicts with the same plant), the forecasts of the horizon and the RK4 sub-steps per shooting interval.

The model must be e_jet, `TankModel(n_cold = 3, conserving = true)`: 10 tank states, the intake C3 the 5th.
"""
struct ArcModel{TM,PT,PH,FA}
    tank::TM            # tank model: drift f(s, u, p), outputs h(s, p) = (T_top, T_bot, T_ret)
    pt::PT              # tank parameters
    ph::PH              # heat-pump parameters
    intake::Int         # position of the HP intake temperature (C3) in the tank state
    kappa::Float64      # Hoval rate κ [1/h]
    power_A::FA         # ASHP electricity map (Q, T_sup, T_air, ph) → kW
    fc::Forecast        # forecasts of the horizon
    M::Int              # RK4 sub-steps per shooting interval
end

function ArcModel(pl::Plant, fc::Forecast; M = M_SUB)
    if pl.intake != 5
        error("ArcModel: the NLP is written for e_jet (10 states, intake C3 = 5th), this plant has its intake at $(pl.intake)")
    end
    return ArcModel(pl.tank, pl.pt, pl.ph, pl.intake, pl.kappa, pl.power_A, fc, M)
end


## 2. The right-hand side
"Smooth min and max with a corner of width E_SMOOTH: (a + b ∓ √((a − b)² + e²))/2."
smin(a, b) = (a + b - sqrt((a - b)^2 + E_SMOOTH^2)) / 2
smax(a, b) = (a + b + sqrt((a - b)^2 + E_SMOOTH^2)) / 2

"""
    arc_rhs(c, y, t, on, P_PAC) -> dy/dt

Drift of y = (tank states s, Hoval heat Q, cost, electricity) at time t [h after the step], with the priority heat pump
running (`on`) at SP_PAC = `P_PAC`, or off.

Running. With g = the blended priority (1: the GSHP runs, 0: the ASHP; 0 or 1 except within a minute of a priority change,
where the PLC swaps the machines):

    flows       F_A = (1 − g)·flow_A,  F_G = g·flow_G,  H = F_A + F_G  (≥ flow_A, so sig = 1)
    outlets     T_A = T_in + Q/ṁc_p,  T_G = T_in + Q_G/(ρc_p·flow_G),  T_sup = (F_A·T_A + F_G·T_G)/H   (as the twin)
    Hoval       dQ/dt = (1 − g)·κ·smin(smax(target − Q, G_LIM·(Q_min − Q)), G_LIM·(Q_max − Q)),
                target = ṁc_p·(P_PAC − T_in)
                inside the range this is the twin's law κ·(target − Q); when the target lies beyond a limit, Q is driven
                onto that limit at the fast rate κ·G_LIM (the twin holds it there); frozen while the GSHP runs
    electricity P = (1 − g)·power_A(Q, T_A, T_air) + g·Q_G/COP_G(T_src, T_G)
    cost        price·P

Off: no flow (H = 0, T_sup = T_in, unused), Q frozen, P = 0.
"""
@inline function arc_rhs(c::ArcModel, y, t, on::Bool, P_PAC)
    s      = SVector{10}(ntuple(i -> y[i], Val(10)))                # tank states
    Q      = y[11]                                                  # Hoval heat [kW]
    T_in   = s[c.intake]                                            # HP intake (band bottom)
    q      = blend(c.fc.q, t)
    T_r    = blend(c.fc.T_r, t)
    V_dist = blend(c.fc.V_dist, t)
    price  = blend(c.fc.price, t)
    if on
        g      = blend(c.fc.G, t)                                   # 1: the GSHP runs, 0: the ASHP
        T_air  = blend(c.fc.T_air, t)
        T_src  = blend(c.fc.T_src, t)
        T_A    = T_in + Q / mcp_A(c.ph)                             # ASHP outlet
        T_G    = T_in + c.ph.Q_G / (RHO_CP * c.ph.flow_G)          # GSHP outlet
        F_A    = (1 - g) * c.ph.flow_A                              # ASHP flow
        F_G    = g * c.ph.flow_G                                    # GSHP flow
        H      = F_A + F_G
        T_sup  = (F_A * T_A + F_G * T_G) / H                        # flow-weighted mix into the tank
        u      = SVector(H, T_sup, q, T_r, V_dist, one(H), F_A)     # INPUTS: H, T_sup, q, T_r, V_dist, sig, flow_A
        target = mcp_A(c.ph) * (P_PAC - T_in)                       # heat that puts the ASHP outlet at SP_PAC
        Q_max  = c.ph.qmax0 + c.ph.qmax1 * T_air                    # ASHP full speed at T_air
        dQ     = (1 - g) * c.kappa * smin(smax(target - Q, G_LIM * (c.ph.Q_min - Q)), G_LIM * (Q_max - Q))
        P      = (1 - g) * c.power_A(Q, T_A, T_air, c.ph) + g * gshp_electric(T_G, T_src, c.ph)
    else
        u      = SVector(zero(T_in), T_in, q, T_r, V_dist, zero(T_in), zero(T_in))
        dQ     = zero(Q)
        P      = zero(Q)
    end
    ds = c.tank.f(s, u, c.pt)
    return SVector(ds..., dQ, price * P, P)
end


## 3. One shooting interval
"""
    interval_map(c, s, Q, τa, τb, ℓ, K, on, P_PAC, reset) -> SVector (s⁺, Q⁺, cost, E)

Interval ℓ (0-based) of the K equal intervals of the arc [τa, τb]: RK4 with c.M sub-steps from (s, Q) over
[τa + ℓ·L, τa + (ℓ + 1)·L], L = (τb − τa)/K. Gives the tank state and the Hoval heat at its end, the cost [€] and the
electricity [kWh] over it (integrated from 0).

`reset`: the ASHP starts at the beginning of this interval, so Q starts at Q_0 whatever the node value (the Hoval
restarts its ramp at every start).

Generic in the number type: ForwardDiff differentiates it in (s, Q, τa, τb, P_PAC). Its derivative in τa and τb is the
switching-time sensitivity: the interval moves and stretches with the switch times of its arc.
"""
function interval_map(c::ArcModel, s, Q, τa, τb, ℓ::Int, K::Int, on::Bool, P_PAC, reset::Bool)
    L  = (τb - τa) / K                                              # interval length [h]
    t  = τa + ℓ * L                                                 # interval start
    h  = L / c.M                                                    # RK4 sub-step
    z0 = zero(promote_type(eltype(s), typeof(Q), typeof(τa), typeof(τb), typeof(P_PAC)))
    y  = SVector(s..., (reset ? c.ph.Q_0 : Q) + z0, z0, z0)         # (s, Q, cost = 0, E = 0)
    f  = (y, t) -> arc_rhs(c, y, t, on, P_PAC)
    for _ in 1:c.M
        k1 = f(y, t)
        k2 = f(y + h / 2 * k1, t + h / 2)
        k3 = f(y + h / 2 * k2, t + h / 2)
        k4 = f(y + h * k3, t + h)
        y  = y + h / 6 * (k1 + 2 * k2 + 2 * k3 + k4)
        t  = t + h
    end
    return y
end


## 4. Heat in the tank
"""
    tank_heat(p, s, T_ref) -> kWh

Heat in the e_jet tank above T_ref:

    ρc_p·(V1·(T1 − T_ref) + V_h·(Th1 − T_ref) + V_c/3·Σ_i (C_i − T_ref) + V_b·(Tb − T_ref) + V4·(T4 − T_ref))

over the cap, the hot zone, the three cold layers, the stirred layer and the foot, with the volumes of the e_jet drift:

    V_h = V_h_min + w_e·sp(x/w_e) − w_e·sp((x − V_band)/w_e),  sp(z) = log(1 + eᶻ)   (the hot zone, capped at the band bottom)
    V_c = V_band + V_h_min + V_c_min − V_h                                          (the cold zone: the rest of the band)

In e_jet this heat changes only by the heat pumps, the district and the losses. Its value at the end of the horizon is
the terminal value of a plan.
"""
function tank_heat(p, s, T_ref)
    x, Th1, C1, C2, C3, Tb, T1, T4 = s[1], s[2], s[3], s[4], s[5], s[6], s[7], s[8]
    sp(z) = log1p(exp(z))
    V_h = p.V_h_min + p.we * sp(x / p.we) - p.we * sp((x - p.V_band) / p.we)
    V_c = p.V_band + p.V_h_min + p.V_c_min - V_h
    return p.rho_cp * (p.V1 * (T1 - T_ref) + V_h * (Th1 - T_ref) + V_c / 3 * (C1 + C2 + C3 - 3 * T_ref) +
                       p.V_b * (Tb - T_ref) + p.V4 * (T4 - T_ref))
end
