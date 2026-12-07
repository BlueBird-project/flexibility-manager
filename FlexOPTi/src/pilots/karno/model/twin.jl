# Karno closed loop, "the twin": tank model + PLC storage relay + heat pumps, simulated forward from a state.
# What the MPC predicts with (the plan's trajectories, cost and constraints). FlexOPTi's own: the dt trains the
# parameters (tank, heat-pump laws, the discrete Hoval law) but has no closed loop.
#
# From the digital twin file: the ASHP flow while it runs `ph.flow_A` (also in ṁc_p = `mcp_A(ph)`), and the interval of
# the discrete Hoval law `ph.hoval_step` that the Hoval rate κ = −ln(1 − γ)/hoval_step takes (the dt fits γ per 5 min).
#
#   continuous state  y = (tank states s, Hoval heat Q)            discrete state: the relay, the priority
#   per interval      held: district heat q, return T_r, flow V_dist; T_air; GSHP brine T_src; PLC setpoints; priority;
#                     which machines are available
#
#   tank    ds/dt = f_tank(s, u),  u = (H, T_sup, q, T_r, V_dist, sig, flow_A)   (TankModel INPUTS) with
#             flow_A = ph.flow_A·z_A,  flow_G = flow_G·z_G,  H = flow_A + flow_G,  sig = min(H/ph.flow_A, 1)
#             T_sup  = (flow_A·T_supA + flow_G·T_supG)/H,  T_supA = T_in + Q/ṁc_p,  T_supG = T_in + Q_G/(ρc_p·flow_G)
#             T_in   = the band-bottom cold layer (the HP intake)
#   Hoval   dQ/dt = κ·(ṁc_p·(SP_PAC − T_in) − Q),  Q in [Q_min, Q_max(T_air)],  Q = Q_0 when the ASHP starts
#   relay   PLC block D on T_top = h(s)[1], the switch times located inside the sub-steps
#   power   P_A = Q/COP_A(T_supA, T_air, Q) (any map, `power_A`),  P_G = Q_G/COP_G(T_src, T_supG)
#
# Sections: 1. plant, inputs, state   2. closed-loop right-hand side   3. stiff-stable step (ROS2, small LU)
#           4. one interval with relay switches   5. simulation over a horizon

export Plant, TwinInput, PlantState, StepTotals, TwinEvent, intake_index, twin_inputs, plant_state, t_top, advance, simulate_twin,
       ashp_electric, gshp_electric


## 1. Plant, inputs, state
"Position of the HP intake (the band-bottom cold layer C_ncold) in the state of a `TankModel`."
intake_index(::TankModel{NH,NC}) where {NH,NC} = 1 + NH + NC

"""
    ashp_electric(Q, T_sup, T_air, ph) -> kW

ASHP electricity from the Carnot-with-load-term COP (`cop_ashp`): P = Q/COP. The default `power_A` of a `Plant`;
any function with the same arguments can replace it (e.g. a map on the compressor speed).
"""
ashp_electric(Q, T_sup, T_air, ph) = Q / cop_ashp(T_sup, T_air, Q, ph)

"""
    gshp_electric(T_sup, T_src, ph) -> kW

GSHP electricity while it runs: P = Q_G/COP with the affine `cop_gshp` of the brine and outlet temperatures.
"""
gshp_electric(T_sup, T_src, ph) = ph.Q_G / cop_gshp(T_src, T_sup, ph)

"""
    Plant(m::TankModel, pt, ph; power_A = ashp_electric)
    Plant(tank::SDEModel, intake, pt, ph; power_A = ashp_electric)

The closed loop to simulate: the tank model (`tank_sde(m)`, or any `SDEModel` with the `INPUTS` / `OUTPUTS` of
`TankModel`, `intake` = position of the HP intake temperature in its state), the tank parameters `pt` and the
heat-pump parameters `ph` (NamedTuples, the parameters of the digital twin file), and the ASHP electricity map
`power_A(Q, T_sup, T_air, ph)`.

The Hoval rate κ = −ln(1 − γ)/Δ with Δ = `ph.hoval_step` (5 min): over one step Δ with a constant target, the
continuous law dQ/dt = κ·(target − Q) gives exactly the fitted discrete law Q_k = Q_{k−1} + γ·(target − Q_{k−1}).
"""
struct Plant{M<:SDEModel,PT<:NamedTuple,PH<:NamedTuple,FA}
    tank::M             # tank model: drift f(s, u, p), outputs h(s, p) = (T_top, T_bot, T_ret)
    intake::Int         # position of the HP intake temperature in the tank state
    pt::PT              # tank parameters
    ph::PH              # heat-pump parameters
    kappa::Float64      # Hoval rate κ [1/h]
    power_A::FA         # ASHP electricity map (Q, T_sup, T_air, ph) → kW
end

function Plant(tank::SDEModel, intake::Int, pt::NamedTuple, ph::NamedTuple; power_A = ashp_electric)
    kappa = -log(1 - ph.gamma) / ph.hoval_step
    return Plant(tank, intake, pt, ph, kappa, power_A)
end

Plant(m::TankModel, pt::NamedTuple, ph::NamedTuple; power_A = ashp_electric) =
    Plant(tank_sde(m), intake_index(m), pt, ph; power_A)

"""
    TwinInput(dt, q, T_r, V_dist, T_air, T_src, SP_stock, SP_PAC, off1, off2, SP_sup, geo, avail_A, avail_G)

Everything that holds over one interval of length `dt` [h] (zero-order hold):
- disturbances: district heat `q` [kW], return `T_r` [°C], flow `V_dist` [m³/h]; outdoor air `T_air`; GSHP brine
  into the evaporator `T_src` [°C]
- PLC: the active `SP_stock`, `SP_PAC`, offsets `off1`, `off2` [K] (block B and D), district supply setpoint `SP_sup`
  (for the supply check only), priority `geo` (block C, `true` = GSHP first)
- `avail_A`, `avail_G`: the machine can run (see `running`: an unavailable one never runs, the priority falls to the other)
"""
struct TwinInput
    dt::Float64
    q::Float64
    T_r::Float64
    V_dist::Float64
    T_air::Float64
    T_src::Float64
    SP_stock::Float64
    SP_PAC::Float64
    off1::Float64
    off2::Float64
    SP_sup::Float64
    geo::Bool
    avail_A::Bool
    avail_G::Bool
end

"""
    twin_inputs(tab; dt = DT) -> Vector{TwinInput}

One `TwinInput` per row of the table `tab`, each held over `dt` [h]. Columns: `q`, `T_r`, `V_dist`, `T_air`, `T_src`,
`SP_stock`, `SP_PAC`, `off1`, `off2`, `SP_sup`, `geo`, and optionally `avail_A`, `avail_G` (default: available) — the
logged values, or forecasts and a plan. A missing value (NaN) is an error: the caller fills or cuts the data first.
"""
function twin_inputs(tab; dt = DT)
    cols = (:q, :T_r, :V_dist, :T_air, :T_src, :SP_stock, :SP_PAC, :off1, :off2, :SP_sup)
    for c in cols
        n_nan = count(isnan, tab[!, c])
        if n_nan > 0
            error("twin_inputs: $n_nan missing values in column $c")
        end
    end
    avail_A = hasproperty(tab, :avail_A) ? tab.avail_A : trues(nrow(tab))
    avail_G = hasproperty(tab, :avail_G) ? tab.avail_G : trues(nrow(tab))
    return [TwinInput(dt, tab.q[i], tab.T_r[i], tab.V_dist[i], tab.T_air[i], tab.T_src[i], tab.SP_stock[i], tab.SP_PAC[i],
                      tab.off1[i], tab.off2[i], tab.SP_sup[i], tab.geo[i], avail_A[i], avail_G[i]) for i in 1:nrow(tab)]
end

"""
    PlantState(y, relay, z_A, z_G)

State of the closed loop: `y` = the tank states, then the Hoval heat Q [kW] (frozen while the ASHP is off, set to
Q_0 at its next start); `relay` (PLC block D); `z_A`, `z_G`, the machines running (so that a change of priority or
availability at an interval boundary is seen as a start or a stop).
"""
struct PlantState{N}
    y::SVector{N,Float64}
    relay::Relay
    z_A::Bool
    z_G::Bool
end

"""
    plant_state(s, Q, relay, z_A, z_G) -> PlantState

The closed-loop state from a tank state `s` (e.g. a filtered posterior), the Hoval heat `Q`, the relay and the
machines running.
"""
plant_state(s::SVector, Q, relay::Relay, z_A::Bool, z_G::Bool) = PlantState(push(s, Float64(Q)), relay, z_A, z_G)

"""
    StepTotals

What one interval delivers (energies by the trapezoidal rule on the sub-step ends, split at every switch):
`E_A`, `E_G` electricity [kWh]; `H_A`, `H_G` heat into the tank [kWh]; `on_A`, `on_G` running time [h];
`starts_A`, `starts_G`; `deficit` = ∫ max(0, SP_sup + margin − T_top) dt [K·h], the district supply at risk.
"""
struct StepTotals
    E_A::Float64
    E_G::Float64
    H_A::Float64
    H_G::Float64
    on_A::Float64
    on_G::Float64
    deficit::Float64
    starts_A::Int
    starts_G::Int
end
StepTotals() = StepTotals(0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0, 0)

"A heat pump starting or stopping at time `t` [h]: `hp` = :ASHP or :GSHP, `kind` = :start or :stop."
struct TwinEvent
    t::Float64
    hp::Symbol
    kind::Symbol
end


## 2. Closed-loop right-hand side
"Full-speed heat of the ASHP at the outdoor air T_air [kW], not below the minimum-speed heat (the fit holds above about −13 °C)."
q_max(pl::Plant, T_air) = max(pl.ph.qmax0 + pl.ph.qmax1 * T_air, pl.ph.Q_min)

"T_top (TT6.01), the temperature the PLC relay compares, at the closed-loop state y."
t_top(pl::Plant, y) = pl.tank.h(pop(y), pl.pt)[1]

"""
    plant_rhs(pl, y, z_A, z_G, hold_Q, w) -> dy/dt

Closed-loop drift with the heat pumps `z_A`, `z_G` running (see the file header). `hold_Q = true` freezes the Hoval
heat for the sub-step (it sits at a range limit and the law pushes outward: the clip of the discrete law).
Generic in the element type of `y`, so ForwardDiff gives its Jacobian.
"""
@inline function plant_rhs(pl::Plant, y, z_A::Bool, z_G::Bool, hold_Q::Bool, w::TwinInput)
    # -- States --
    s    = pop(y)                                           # tank states
    Q    = y[end]                                           # Hoval heat
    T_in = s[pl.intake]                                     # HP intake (band bottom)

    # -- Heat-pump flows and supply temperature into the top port --
    flow_A = z_A ? pl.ph.flow_A : 0.0
    flow_G = z_G ? pl.ph.flow_G : 0.0
    H      = flow_A + flow_G
    T_supA = T_in + Q / mcp_A(pl.ph)                        # ASHP outlet
    T_supG = T_in + pl.ph.Q_G / (RHO_CP * pl.ph.flow_G)     # GSHP outlet
    T_sup  = H > 0 ? (flow_A * T_supA + flow_G * T_supG) / H : T_in     # flow-weighted mix (irrelevant at H = 0)
    sig    = min(H / pl.ph.flow_A, 1.0)

    # -- Tank and Hoval --
    u  = SVector(H, T_sup, w.q, w.T_r, w.V_dist, sig, flow_A)          # INPUTS order
    ds = pl.tank.f(s, u, pl.pt)
    if z_A && !hold_Q
        dQ = pl.kappa * (mcp_A(pl.ph) * (w.SP_PAC - T_in) - Q)  # integral action on the outlet error
    else
        dQ = zero(Q)
    end
    return push(ds, dQ)
end

"""
    hoval_hold(pl, y, w) -> Bool

The Hoval heat sits at a range limit and its law pushes outward (Q ≥ Q_max with target above it, or Q ≤ Q_min with
target below it): Q stays there over the sub-step, as the clip of the discrete law keeps it.
"""
function hoval_hold(pl::Plant, y, w::TwinInput)
    Q      = y[end]
    T_in   = y[pl.intake]
    target = mcp_A(pl.ph) * (w.SP_PAC - T_in)               # heat that puts the outlet at SP_PAC
    at_max = Q >= q_max(pl, w.T_air) && target > Q
    at_min = Q <= pl.ph.Q_min && target < Q
    return at_max || at_min
end

"The Hoval heat of `y` clipped to [Q_min, Q_max(T_air)] (only while the ASHP runs)."
function clip_heat(pl::Plant, y, z_A::Bool, w::TwinInput)
    if !z_A
        return y
    end
    Q = clamp(y[end], pl.ph.Q_min, q_max(pl, w.T_air))
    return setindex(y, Q, length(y))
end

"""
    rates(pl, y, z_A, z_G, w, margin) -> (P_A, P_G, Q_A, Q_G, gap)  [kW, kW, kW, kW, K]

Electricity and heat of the running heat pumps at the state y, and the supply shortfall
gap = max(0, SP_sup + margin − T_top): the integrands of `StepTotals`.
"""
function rates(pl::Plant, y, z_A::Bool, z_G::Bool, w::TwinInput, margin)
    T_in = y[pl.intake]
    Q    = y[end]
    P_A  = z_A ? pl.power_A(Q, T_in + Q / mcp_A(pl.ph), w.T_air, pl.ph) : 0.0
    P_G  = z_G ? gshp_electric(T_in + pl.ph.Q_G / (RHO_CP * pl.ph.flow_G), w.T_src, pl.ph) : 0.0
    Q_A  = z_A ? Q : 0.0
    Q_G  = z_G ? pl.ph.Q_G : 0.0
    gap  = max(0.0, w.SP_sup + margin - t_top(pl, y))
    return (P_A, P_G, Q_A, Q_G, gap)
end

"""
    add_piece(acc, pl, y_a, y_b, τ, z_A, z_G, w, margin) -> StepTotals

`acc` plus one piece of length τ [h] with the heat pumps unchanged, by the trapezoidal rule on its two ends.
"""
function add_piece(acc::StepTotals, pl::Plant, y_a, y_b, τ, z_A, z_G, w::TwinInput, margin)
    a = rates(pl, y_a, z_A, z_G, w, margin)
    b = rates(pl, y_b, z_A, z_G, w, margin)
    return StepTotals(acc.E_A + τ / 2 * (a[1] + b[1]),
                      acc.E_G + τ / 2 * (a[2] + b[2]),
                      acc.H_A + τ / 2 * (a[3] + b[3]),
                      acc.H_G + τ / 2 * (a[4] + b[4]),
                      acc.on_A + (z_A ? τ : 0.0),
                      acc.on_G + (z_G ? τ : 0.0),
                      acc.deficit + τ / 2 * (a[5] + b[5]),
                      acc.starts_A, acc.starts_G)
end


## 3. Stiff-stable step (ROS2) and a small LU
"""
    SmallLU(A) -> F

LU factorisation with partial pivoting of a small static matrix, P·A = L·U, packed in one matrix (L below the
diagonal with a unit diagonal, U on and above it) with the row permutation `perm` (row i of P·A = row perm[i] of A).
Allocation-free and about ten times faster than `lu` of StaticArrays at 11 × 11. Solve with `small_solve`.
"""
struct SmallLU{N,L}
    LU::SMatrix{N,N,Float64,L}
    perm::SVector{N,Int}
end

function SmallLU(A::SMatrix{N,N,Float64}) where {N}
    M    = MMatrix(A)
    perm = MVector{N,Int}(ntuple(identity, Val(N)))
    @inbounds for k in 1:N
        # Pivot: the largest |M[i, k]| on or below the diagonal
        piv  = k
        amax = abs(M[k, k])
        for i in k+1:N
            if abs(M[i, k]) > amax
                amax = abs(M[i, k])
                piv  = i
            end
        end
        if piv != k
            for j in 1:N
                M[k, j], M[piv, j] = M[piv, j], M[k, j]
            end
            perm[k], perm[piv] = perm[piv], perm[k]
        end

        # Elimination below the pivot; the multipliers are stored in place of the zeros
        inv_pivot = 1 / M[k, k]
        for i in k+1:N
            l       = M[i, k] * inv_pivot
            M[i, k] = l
            for j in k+1:N
                M[i, j] -= l * M[k, j]
            end
        end
    end
    return SmallLU(SMatrix(M), SVector(perm))
end

"x with A·x = b, from the factors F = SmallLU(A): forward substitution L·z = P·b, then back substitution U·x = z."
function small_solve(F::SmallLU{N}, b::SVector{N}) where {N}
    z = MVector{N,Float64}(undef)
    @inbounds for i in 1:N
        acc = b[F.perm[i]]
        for j in 1:i-1
            acc -= F.LU[i, j] * z[j]
        end
        z[i] = acc
    end
    @inbounds for i in N:-1:1
        acc = z[i]
        for j in i+1:N
            acc -= F.LU[i, j] * z[j]
        end
        z[i] = acc / F.LU[i, i]
    end
    return SVector(z)
end

const ROS2_GAMMA = 1 + 1 / sqrt(2)

"""
    ros2_step(f, y, J, τ) -> (y(t + τ), error estimate)

One step of ROS2 (Verwer, Spee, Blom, Hundsdorfer 1999, SIAM J. Sci. Comput. 20:1456), with γ = 1 + 1/√2 and
W = I − γ·τ·J:

    W·k1 = f(y)
    W·k2 = f(y + τ·k1) − 2·k1
    y⁺   = y + τ·(3/2·k1 + 1/2·k2)

Second order for any matrix J (a W-method: expanding W⁻¹ = I + γτJ + O(τ²) gives y⁺ = y + τf + τ²/2·f′f + O(τ³)
whatever J is), and L-stable when J is the Jacobian ∂f/∂y: the fast decaying modes of the tank (cap and hot-layer
exchange at a charge start, time constants of 10 s to 1 min) are damped at any step length. One LU, two evaluations of f.

The error estimate is the difference to the embedded first-order solution y + τ·k1 (same paper): τ/2·(k1 + k2).
It is what limits the step where the dynamics are fast and not damped: with the heat pumps off and the front at
TT6.01, the draw grows as T_top falls (D = q/(ρc_p·(T_top − T_r))), a self-accelerating mode with a growth rate of
3–10 1/h, and W becomes singular at γτλ = 1 (λ = 7 1/h for τ = 5 min).
"""
function ros2_step(f, y::SVector{N}, J::SMatrix{N,N}, τ) where {N}
    W  = SmallLU(one(J) - (ROS2_GAMMA * τ) * J)
    k1 = small_solve(W, f(y))
    k2 = small_solve(W, f(y + τ * k1) - 2 * k1)
    return y + τ * (1.5 * k1 + 0.5 * k2), τ / 2 * (k1 + k2)
end

"""
    ros2_adaptive(f, y, J, τ, atol; τ_min = 1e-6) -> (y⁺, τ_taken, τ_next)

ROS2 from y with the step τ, shrunk until the error estimate is within `atol` in every component (max norm; `atol` a
number, or one tolerance per state in its own units: m³, K, log m³, kW; `Inf` leaves a state out), then the suggested
next step. Standard controller for an error of order τ²: τ_new = τ·clamp(0.8/√err, 0.2, 2), err = max_i |e_i|/atol_i.
A non-finite step counts as rejected.
"""
function ros2_adaptive(f, y, J, τ, atol; τ_min = 1e-6)
    while true
        y1, e = ros2_step(f, y, J, τ)
        err   = maximum(abs.(e) ./ atol)
        if isfinite(err) && all(isfinite, y1) && err <= 1
            return y1, τ, τ * clamp(0.8 / sqrt(max(err, 1e-12)), 0.2, 2.0)
        end
        if τ <= τ_min
            error("ros2_adaptive: step below τ_min = $τ_min h (error $err)")
        end
        τ = isfinite(err) ? max(τ * clamp(0.8 / sqrt(err), 0.2, 0.9), τ_min) : max(τ / 5, τ_min)
    end
end

"One classical RK4 step of length τ (the reference integrator: stable for the tank only with τ ≲ 15 s)."
function rk4_step(f, y, τ)
    k1 = f(y)
    k2 = f(y + τ / 2 * k1)
    k3 = f(y + τ / 2 * k2)
    k4 = f(y + τ * k3)
    return y + τ / 6 * (k1 + 2k2 + 2k3 + k4)
end


## 4. One interval with relay switches
"Relay switches found inside a sub-step."
@enum Switch NO_SWITCH START_PRIO START_SECOND STOP

"""
    crossing_fraction(g, g0, g1; tol = 1e-7) -> φ in [0, 1]

Root of g on [0, 1] with g(0) = g0 and g(1) = g1 of opposite signs (or g1 = 0), by the Illinois variant of
regula falsi (superlinear, keeps the root bracketed).
"""
function crossing_fraction(g, g0, g1; tol = 1e-7)
    if g1 == 0
        return 1.0
    end
    a, b   = 0.0, 1.0
    ga, gb = g0, g1
    side   = 0
    c      = 1.0
    for _ in 1:60
        c  = (a * gb - b * ga) / (gb - ga)
        gc = g(c)
        if gc == 0
            return c
        elseif gc * gb > 0                                  # c on the side of b: the root is in [a, c]
            b, gb = c, gc
            if side == -1
                ga /= 2
            end
            side = -1
        else                                                # c on the side of a: the root is in [c, b]
            a, ga = c, gc
            if side == +1
                gb /= 2
            end
            side = +1
        end
        if b - a < tol
            break
        end
    end
    return c
end

"""
    first_switch(pl, r, y0, y1, w) -> (Switch, φ, θ)

The first relay threshold θ T_top crosses between y0 and y1 (one step with the relay `r`), and where: the fraction
φ of the step at which T_top(y0 + φ·(y1 − y0)) meets it. The state is interpolated linearly (the front position
moves nearly linearly in time) and T_top, the sharp sigmoid of the front passing TT6.01, is evaluated on it.
Thresholds (PLC block D): starts at SP_stock − off1 (priority) and SP_stock − off2 (second) going down, the stop at
SP_stock going up. A threshold already passed at y0 (possible right after another switch in the same sub-step,
the re-integrated state differing slightly from the interpolated one) switches at φ = 0.
"""
function first_switch(pl::Plant, r::Relay, y0, y1, w::TwinInput)
    T0 = t_top(pl, y0)
    T1 = t_top(pl, y1)
    g(θ) = φ -> t_top(pl, y0 + φ * (y1 - y0)) - θ

    kind  = NO_SWITCH
    φ     = 2.0
    θ_hit = NaN
    if !r.prio
        θ = w.SP_stock - w.off1
        if T1 < θ
            φ_s = T0 < θ ? 0.0 : crossing_fraction(g(θ), T0 - θ, T1 - θ)
            if φ_s < φ
                kind, φ, θ_hit = START_PRIO, φ_s, θ
            end
        end
    end
    if !r.second
        θ = w.SP_stock - w.off2
        if T1 < θ
            φ_s = T0 < θ ? 0.0 : crossing_fraction(g(θ), T0 - θ, T1 - θ)
            if φ_s < φ
                kind, φ, θ_hit = START_SECOND, φ_s, θ
            end
        end
    end
    if r.prio || r.second
        θ = w.SP_stock
        if T1 >= θ
            φ_s = T0 >= θ ? 0.0 : crossing_fraction(g(θ), T0 - θ, T1 - θ)
            if φ_s < φ
                kind, φ, θ_hit = STOP, φ_s, θ
            end
        end
    end
    return kind, φ, θ_hit
end

"""
    apply_switch(r, kind, θ, w) -> Relay

The relay after a located switch: one PLC evaluation (`relay_update`) with T_top just past the threshold θ it met
(the largest number below θ for a start, θ itself for the stop). The re-integrated T_top may differ from θ by the
interpolation error, so the switch is not left to it; and thresholds that coincide (off1 = off2, as logged on some
days) switch together, as in one PLC scan.
"""
function apply_switch(r::Relay, kind::Switch, θ, w::TwinInput)
    T_past = kind == STOP ? θ : prevfloat(θ)
    return relay_update(r, T_past, w.SP_stock, w.off1, w.off2)
end

"""
    switch_heat_pumps(pl, y, acc, (z_A0, z_G0), (z_A, z_G), w, t, events) -> (y, acc)

Book-keeping when the running heat pumps change from (z_A0, z_G0) to (z_A, z_G) at time t: an ASHP start puts the
Hoval heat at Q_0 (within its range), starts are counted, and the switches are recorded in `events` (if not `nothing`).

Q_0 is the fitted heat of the first 5-min sample of a run, which lies 0–5 min after the true start; here it is the
heat at the switch itself.
"""
function switch_heat_pumps(pl::Plant, y, acc::StepTotals, was, now, w::TwinInput, t, events)
    z_A0, z_G0 = was
    z_A, z_G   = now
    starts_A   = acc.starts_A
    starts_G   = acc.starts_G
    if z_A && !z_A0
        Q        = clamp(pl.ph.Q_0, pl.ph.Q_min, q_max(pl, w.T_air))
        y        = setindex(y, Q, length(y))
        starts_A += 1
    end
    if z_G && !z_G0
        starts_G += 1
    end
    if events !== nothing
        if z_A != z_A0
            push!(events, TwinEvent(t, :ASHP, z_A ? :start : :stop))
        end
        if z_G != z_G0
            push!(events, TwinEvent(t, :GSHP, z_G ? :start : :stop))
        end
    end
    acc = StepTotals(acc.E_A, acc.E_G, acc.H_A, acc.H_G, acc.on_A, acc.on_G, acc.deficit, starts_A, starts_G)
    return y, acc
end

"""
    advance(pl, st, w; h = 5/60, method = :ros2, atol = 0.01, margin = 1.0, t0 = 0.0, events = nothing)
        -> (PlantState, StepTotals)

The closed loop over one interval `w` (length w.dt) from the state `st`.

Working principle:
1. At the interval start the relay is evaluated with the new setpoints (a raised SP_stock starts a heat pump at
   once, a lowered one stops it), and the priority and availability of this interval say which machines run.
2. Steps up to the interval end, with the heat pumps and the Hoval clip fixed over each step:
   - `method = :ros2`: adaptive ROS2 (`ros2_adaptive`), steps of at most `h` [h], error estimate within `atol` in
     every state; the Jacobian (ForwardDiff) at each step start (`jacobian = :step`), or only at the interval start
     and after each switch (`:switch`; ROS2 stays second order with any matrix).
   - `method = :rk4`: RK4 with the interval cut in equal steps of at most `h` (the reference, stable for h ≲ 15 s).
3. After each step: if T_top crossed a relay threshold, the crossing is located (`first_switch`), the step is
   integrated again up to that time (ROS2: with the same Jacobian, a shorter step than the accepted one), the relay
   switches, and the rest of the interval follows with the new machines. Several switches per interval are allowed.
4. The Hoval heat is clipped to its range after each step, and held at a limit the law pushes against.
5. Energies, running time, starts and the supply shortfall are summed step by step (`StepTotals`).

`t0` is the time [h] of the interval start, only for the times in `events` (a `Vector{TwinEvent}`, or `nothing`).
Not modelled (v1): a start delay of the Hoval after the enable (0–5 min in the logs), at most 3 starts per hour,
defrost, GSHP pump-only circulation; T_top is compared without the 0.1 K sensor resolution.
"""
function advance(pl::Plant, st::PlantState{N}, w::TwinInput; h = 5 / 60, method::Symbol = :ros2, atol = 0.01,
                 jacobian::Symbol = :step, margin = 1.0, t0 = 0.0, events = nothing) where {N}
    if method !== :ros2 && method !== :rk4
        error("method must be :ros2 or :rk4")
    end
    if jacobian !== :step && jacobian !== :switch
        error("jacobian must be :step or :switch")
    end

    # -- 1. Interval start: relay with the new setpoints, machines with the new priority --
    y        = st.y
    acc      = StepTotals()
    r        = relay_update(st.relay, t_top(pl, y), w.SP_stock, w.off1, w.off2)
    z_A, z_G = running(r, w.geo, w.avail_A, w.avail_G)
    y, acc   = switch_heat_pumps(pl, y, acc, (st.z_A, st.z_G), (z_A, z_G), w, t0, events)

    # -- 2. Steps up to the interval end, cut at every relay switch --
    t_end = t0 + w.dt
    t     = t0
    J     = zero(SMatrix{N,N,Float64})
    fresh = false                                                   # J belongs to the current machines
    if method === :rk4
        τ = w.dt / max(1, ceil(Int, w.dt / h - 1e-9))         # fixed step
    else
        τ = min(h, w.dt)                                     # first trial step
    end
    while t_end - t > 1e-12
        # The right-hand side with the machines and the Hoval clip fixed; `let` binds the current values, so the
        # closure does not capture the reassigned z_A, z_G (that would box them)
        hold = z_A && hoval_hold(pl, y, w)
        f    = let a = z_A, g = z_G, held = hold
            z -> plant_rhs(pl, z, a, g, held, w)
        end

        # One step
        len = min(τ, t_end - t)
        if method === :ros2
            if jacobian === :step || !fresh
                J     = ForwardDiff.jacobian(f, y)
                fresh = true
            end
            y1, len, τ_next = ros2_adaptive(f, y, J, len, atol)
        else
            y1     = rk4_step(f, y, len)
            τ_next = τ
        end
        y1 = clip_heat(pl, y1, z_A, w)

        # A relay threshold crossed inside? Then stop the step there
        kind, φ, θ = first_switch(pl, r, y, y1, w)
        if kind == NO_SWITCH
            acc = add_piece(acc, pl, y, y1, len, z_A, z_G, w, margin)
            y   = y1
            t  += len
        else
            part = φ * len
            if method === :ros2
                y_e = first(ros2_step(f, y, J, part))
            else
                y_e = rk4_step(f, y, part)
            end
            y_e = clip_heat(pl, y_e, z_A, w)
            acc = add_piece(acc, pl, y, y_e, part, z_A, z_G, w, margin)
            y   = y_e
            t  += part

            # Switch the relay and the machines
            was      = (z_A, z_G)
            r        = apply_switch(r, kind, θ, w)
            z_A, z_G = running(r, w.geo, w.avail_A, w.avail_G)
            y, acc   = switch_heat_pumps(pl, y, acc, was, (z_A, z_G), w, t, events)
            fresh    = false
        end
        τ = min(τ_next, h)
    end
    return PlantState(y, r, z_A, z_G), acc
end


## 5. Simulation over a horizon
"""
    simulate_twin(pl, st0, inputs; t0 = 0.0, h = 5/60, method = :ros2, atol = 0.01, jacobian = :step, margin = 1.0)
        -> (table, events, states)

The closed loop over consecutive intervals `inputs` (a vector of `TwinInput`) from the state `st0` at time `t0` [h]
(`advance` for each interval; `h`, `method`, `atol`, `jacobian`, `margin` as there).

- `table`: one row per interval, at its end: `t` [h], `T_top`, `T_bot`, `T_ret` (model outputs), `x` (front position),
  `T_in` (HP intake), `Q` (Hoval heat), `z_A`, `z_G` (running at the end), and the `StepTotals` of the interval
- `events`: every start and stop (`TwinEvent`), with its time inside the interval
- `states`: the `PlantState` at each interval end
"""
function simulate_twin(pl::Plant, st0::PlantState, inputs::AbstractVector{TwinInput}; t0 = 0.0, h = 5 / 60,
                       method::Symbol = :ros2, atol = 0.01, jacobian::Symbol = :step, margin = 1.0)
    events = TwinEvent[]
    states = typeof(st0)[]
    totals = StepTotals[]
    st     = st0
    t      = t0
    for w in inputs
        st, acc = advance(pl, st, w; h, method, atol, jacobian, margin, t0 = t, events)
        t      += w.dt
        push!(states, st)
        push!(totals, acc)
    end

    # -- The table --
    out   = [pl.tank.h(pop(st.y), pl.pt) for st in states]
    t_end = t0 .+ cumsum([w.dt for w in inputs])
    table = DataFrame(t = t_end, T_top = [o[1] for o in out], T_bot = [o[2] for o in out], T_ret = [o[3] for o in out],
                      x = [st.y[1] for st in states], T_in = [st.y[pl.intake] for st in states], Q = [st.y[end] for st in states],
                      z_A = [st.z_A for st in states], z_G = [st.z_G for st in states],
                      E_A = [a.E_A for a in totals], E_G = [a.E_G for a in totals], H_A = [a.H_A for a in totals],
                      H_G = [a.H_G for a in totals], on_A = [a.on_A for a in totals], on_G = [a.on_G for a in totals],
                      starts_A = [a.starts_A for a in totals], starts_G = [a.starts_G for a in totals],
                      deficit = [a.deficit for a in totals])
    return (table = table, events = events, states = states)
end
