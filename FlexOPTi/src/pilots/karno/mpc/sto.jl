# The switching-time NLP: for one schedule shape (the number of charges and the on/off order fixed), the switch times and
# the SP_PAC of each charge that minimise the electricity cost, with the PLC's relay rules as constraints, by multiple
# shooting and Ipopt.
#
# Why switching times: the relay makes the plant switch on and off, so a plan written as "on or off in each block" is not
# differentiable. With the order of the arcs fixed, only the times move; moving a start by a minute changes the rest of
# the trajectory smoothly, so the gradients exist and Ipopt can be used. The number of charges is chosen outside
# (`sweep_count`).
#
#   setpoints   while charge c runs:  SP_stock = SP_PAC = P_c       between charges: SP_stock = SP_lo (= SP_sup + 3, notes M8)
#   PLC rules   start of charge c:    P_c − off2 + ε ≤ T_top ≤ P_c − off1 − ε   (the priority HP starts, the second does not)
#   (block D)   while it runs:        P_c − off2 + ε ≤ T_top ≤ P_c − ε           (no stop by the relay, no second HP)
#                                     T_in + Q/ṁc_p ≤ P_c − ε (Q = Q_0 at the start): the outlet stays below SP_stock, else
#                                     T_top follows it above SP_stock within a minute and the relay stops the charge
#               stop:                 T_top ≥ SP_lo + ε                           (lowering SP_stock to SP_lo stops it)
#               between charges:      T_top ≥ SP_sup + δ  (> SP_lo − off1, so the PLC's own start stays away)
#   shooting    each arc [τ_{a−1}, τ_a] is cut into K_a equal intervals whose length moves with the τ (`interval_map`)
#   NLP         min  ∫ price·P dt + ρ_σ·Δ·Σ_n σ_n − c_term·E_tank(s_end)
#               s.t. defects = 0, the PLC rules at every node, T_top + σ ≥ SP_sup + δ, D_min ≤ arc length ≤ K_a·L_MAX
#   solver      Ipopt, limited-memory Hessian, exact first derivatives (ForwardDiff per interval, threaded over intervals)
#
# Sections: 1. constraint rows and the problem   2. interval maps and their Jacobians   3. objective and constraints
#           4. bounds and the initial point   5. solve   6. SP_PAC windows and whole degrees   7. one schedule shape

export STOProblem, STOCache, solve_sto, converged, schedule_of, plan_totals, p_interval, whole_degrees, solve_schedule

const MARGIN  = 1.0                     # δ: T_top ≥ SP_sup + δ between charges [K] (notes M7)
const RHO_SIG = 5.0                     # ρ_σ: penalty on the supply shortfall [€/(K·h)]
const EPS_PLC = 0.3                     # ε: margin kept from the relay thresholds [K]


## 1. Constraint rows and the problem
"""
    TopRow(node, charge, lo, hi, kind)

A PLC rule on the tank top at node `node`: lo ≤ T_top(s_node) − P_charge ≤ hi (no P when charge = 0). `kind`: :start
(the start window), :running (no relay stop, no second heat pump) or :stop (T_top above SP_lo).
"""
struct TopRow
    node::Int
    charge::Int
    lo::Float64
    hi::Float64
    kind::Symbol
end

"""
    OutRow(node, charge, arc, loc, start)

The outlet into the tank at node `node` (position `loc` = 0 … K_a in arc `arc`, charge `charge`) below SP_stock:

    T_in + (1 − g)·Q/ṁc_p + g·Q_G/(ρc_p·flow_G) − P_charge ≤ −ε

g = the blended priority at the node's time, Q = Q_0 at a start (`start`), else the node's Q. The node's time
τ_{a−1} + loc·(τ_a − τ_{a−1})/K_a moves with the switch times, so the row depends on (T_in, Q, τ_{a−1}, τ_a, P).
"""
struct OutRow
    node::Int
    charge::Int
    arc::Int
    loc::Int
    start::Bool
end

"""
    STOProblem

The switching-time NLP of one schedule shape (on0, number of arcs, mesh). Variables, for the nodes n = 0 … N (N shooting
intervals), the A arcs and the C charges:

    z[12n + 1 … 12n + 10]       s_n   tank state at node n (s_0 fixed at the filtered state)
    z[12n + 11]                 Q_n   Hoval heat at node n (Q_0 fixed at the plant's)
    z[12n + 12]                 σ_n   supply shortfall at node n (σ_0 = 0)
    z[12(N + 1) + a + 1]        τ_a   switch times, a = 0 … A (τ_0 = 0 and τ_A = the horizon fixed)
    z[12(N + 1) + A + 1 + c]    P_c   SP_PAC of charge c

Constraints, in this order: 11 defects per interval (s, Q), one supply row per node 1 … N, one length row per arc, the
PLC rows on the tank top (`TopRow`), the outlet rows (`OutRow`).
"""
struct STOProblem{C<:ArcModel}
    model::C                    # the plant along an arc (with the forecasts)
    mesh::Mesh
    on0::Bool                   # the first arc runs
    A::Int                      # arcs
    C::Int                      # charges
    s0::SVector{10,Float64}     # filtered start state
    Q0::Float64                 # Hoval heat at the origin
    T_end::Float64              # horizon [h]
    SP_sup::Float64             # district supply setpoint [°C]
    SP_lo::Float64              # SP_stock between charges [°C]
    c_term::Float64             # value of the heat left at the end [€/kWh]
    T_ref::Float64              # reference temperature of that heat [°C]
    P_lo::Vector{Float64}       # bounds of the P_c
    P_hi::Vector{Float64}
    rows::Vector{TopRow}        # PLC rows on T_top
    outs::Vector{OutRow}        # PLC rows on the outlet
    D_min::Float64              # shortest inner arc [h]
end

# -- Positions in z --
i_s(n)                     = 12n .+ SVector{10}(1:10)
i_Q(n)                     = 12n + 11
i_σ(n)                     = 12n + 12
i_τ(P::STOProblem, a)      = 12 * (n_intervals(P.mesh) + 1) + a + 1
i_P(P::STOProblem, c)      = 12 * (n_intervals(P.mesh) + 1) + P.A + 1 + c
n_vars(P::STOProblem)      = 12 * (n_intervals(P.mesh) + 1) + P.A + 1 + P.C
state(z, n)                = SVector{10}(ntuple(i -> z[12n+i], Val(10)))
const TOP_DEP              = SVector(1, 2, 3, 10)                   # T_top depends on x, Th1, C1, lw only
t_top_s(P::STOProblem, s)  = P.model.tank.h(s, P.model.pt)[1]

"""
    STOProblem(model, sc, s0, Q0, T_end, SP_sup, SP_lo, off1, off2, c_term, T_ref; P_lo, P_hi, D_min = D_MIN)

The NLP of the schedule shape of `sc` (its times and SP_PAC are only the initial point, see `initial_point`). The PLC
rows, for each running arc:
- at its first node, the start window [−off2 + ε, −off1 − ε] (a start inside the horizon), or the running window
  [−off2 + ε, −ε] (the charge running at the origin);
- at its other nodes, the running window;
- at its last node, T_top ≥ SP_lo + ε, unless it runs to the horizon end;
- at all its nodes, the outlet row.
`P_lo`, `P_hi`: bounds of each charge's SP_PAC (by default 30 or SP_lo … 45 °C); `D_min`: the shortest inner arc.
"""
function STOProblem(model::ArcModel, sc::Schedule, s0, Q0, T_end, SP_sup, SP_lo, off1, off2, c_term, T_ref;
                    P_lo = fill(max(30.0, SP_lo), n_charges(sc)), P_hi = fill(45.0, n_charges(sc)), D_min = D_MIN)
    mesh = Mesh(sc)
    A    = n_arcs(sc)
    rows = TopRow[]
    outs = OutRow[]
    for a in 1:A
        c = mesh.charge[a]
        if c == 0                                                   # an off-arc: only the supply rows
            continue
        end
        n1 = mesh.first[a]                                          # first node of the arc
        n2 = n1 + mesh.K[a]                                         # last node of the arc
        if mesh.reset[a]
            push!(rows, TopRow(n1, c, -off2 + EPS_PLC, -off1 - EPS_PLC, :start))     # the relay starts the priority HP only
        else
            push!(rows, TopRow(n1, c, -off2 + EPS_PLC, -EPS_PLC, :running))          # the charge running at the origin
        end
        for n in n1+1:n2
            push!(rows, TopRow(n, c, -off2 + EPS_PLC, -EPS_PLC, :running))           # no relay stop, no second HP
        end
        for n in n1:n2
            push!(outs, OutRow(n, c, a, n - n1, n == n1 && mesh.reset[a]))          # the outlet below SP_stock
        end
        if a < A
            push!(rows, TopRow(n2, 0, SP_lo + EPS_PLC, Inf, :stop))                  # lowering SP_stock to SP_lo stops it
        end
    end
    return STOProblem(model, mesh, sc.on0, A, n_charges(sc), SVector{10}(s0), Q0, T_end, SP_sup, SP_lo, c_term, T_ref,
                      P_lo, P_hi, rows, outs, D_min)
end


## 2. Interval maps and their Jacobians
"Interval j (0-based): its arc, position in the arc, intervals of the arc, running, charge, and whether the ASHP starts there."
function interval_info(P::STOProblem, j)
    a     = P.mesh.arc[j+1]
    ℓ     = P.mesh.loc[j+1]
    c     = P.mesh.charge[a]
    reset = P.mesh.reset[a] && ℓ == 0
    return a, ℓ, P.mesh.K[a], c > 0, c, reset
end

"The interval map of interval j at z: (s_{j+1}, Q_{j+1}, cost_j, E_j)."
function interval_at(P::STOProblem, z, j)
    a, ℓ, K, on, c, reset = interval_info(P, j)
    P_PAC = on ? z[i_P(P, c)] : 0.0
    return interval_map(P.model, state(z, j), z[i_Q(j)], z[i_τ(P, a - 1)], z[i_τ(P, a)], ℓ, K, on, P_PAC, reset)
end

"""
    STOCache

The interval maps Φ and their Jacobians J at the last points asked for (Ipopt asks for the objective, the constraints and
their derivatives at the same point, so each is computed once):

    Φ[j] = (s⁺, Q⁺, cost, E) of interval j,    J[j] = ∂Φ[j]/∂(s_j, Q_j, τ_{a−1}, τ_a, P_c)   (13 × 14)
"""
mutable struct STOCache
    z_val::Vector{Float64}                      # point of Φ
    z_jac::Vector{Float64}                      # point of J
    Φ::Vector{SVector{13,Float64}}
    J::Vector{SMatrix{13,14,Float64,182}}
end
STOCache(n, N) = STOCache(fill(NaN, n), fill(NaN, n), fill(zero(SVector{13,Float64}), N), fill(zero(SMatrix{13,14,Float64,182}), N))

"The interval maps at z (threaded over the intervals), unless they are there already."
function values!(C::STOCache, P::STOProblem, z)
    if z == C.z_val
        return C
    end
    Threads.@threads for j in 0:n_intervals(P.mesh)-1
        C.Φ[j+1] = interval_at(P, z, j)
    end
    C.z_val .= z
    return C
end

"""
    jacobians!(C, P, z)

The interval maps and their Jacobians at z, unless they are there already: one ForwardDiff pass per interval with 14
partials (s, Q, τ_{a−1}, τ_a, P_c; the P_c entry is a dummy 0 on an off-arc), threaded over the intervals.
"""
function jacobians!(C::STOCache, P::STOProblem, z)
    if z == C.z_jac
        return C
    end
    Threads.@threads for j in 0:n_intervals(P.mesh)-1
        a, ℓ, K, on, c, reset = interval_info(P, j)
        v0 = SVector{14}(ntuple(i -> i <= 11 ? z[12j+i] : i == 12 ? z[i_τ(P, a - 1)] : i == 13 ? z[i_τ(P, a)] :
                                     (on ? z[i_P(P, c)] : 0.0), Val(14)))
        f  = v -> interval_map(P.model, SVector{10}(ntuple(i -> v[i], Val(10))), v[11], v[12], v[13], ℓ, K, on, v[14], reset)
        r  = ForwardDiff.jacobian!(DiffResults.JacobianResult(zero(SVector{13,Float64}), v0), f, v0)
        C.Φ[j+1] = DiffResults.value(r)
        C.J[j+1] = DiffResults.jacobian(r)
    end
    C.z_val .= z
    C.z_jac .= z
    return C
end

"The columns in z of the 14 inputs of interval j (0 for the P column of an off-arc: no such variable)."
function interval_cols(P::STOProblem, j)
    a, _, _, on, c, _ = interval_info(P, j)
    return SVector{14}(ntuple(i -> i <= 11 ? 12j + i : i == 12 ? i_τ(P, a - 1) : i == 13 ? i_τ(P, a) : (on ? i_P(P, c) : 0), Val(14)))
end


## 3. Objective and constraints
"""
    objective(C, P, z) -> €

    f = Σ_j cost_j + ρ_σ·Δ·Σ_{n=1…N} σ_n − c_term·E_tank(s_N)

the electricity cost of the plan, a penalty on the supply shortfall (Δ = 15 min) and minus the value of the heat left in
the tank at the end (`tank_heat` above T_ref, at c_term €/kWh).
"""
function objective(C::STOCache, P::STOProblem, z)
    values!(C, P, z)
    N = n_intervals(P.mesh)
    f = 0.0
    for j in 0:N-1
        f += C.Φ[j+1][12] + RHO_SIG * BLOCK * z[i_σ(j + 1)]
    end
    return f - P.c_term * tank_heat(P.model.pt, state(z, N), P.T_ref)
end

"∇ of the objective (from the interval Jacobians and the gradient of the end heat)."
function objective_gradient!(grad, C::STOCache, P::STOProblem, z)
    jacobians!(C, P, z)
    N = n_intervals(P.mesh)
    fill!(grad, 0.0)
    for j in 0:N-1
        cols = interval_cols(P, j)
        J    = C.J[j+1]
        for i in 1:14
            if cols[i] > 0
                grad[cols[i]] += J[12, i]                           # ∂cost_j/∂(s_j, Q_j, τ_{a−1}, τ_a, P_c)
            end
        end
        grad[i_σ(j + 1)] += RHO_SIG * BLOCK
    end
    gN = ForwardDiff.gradient(s -> tank_heat(P.model.pt, s, P.T_ref), state(z, N))
    for i in 1:10
        grad[12N+i] -= P.c_term * gN[i]
    end
    return grad
end

"Offsets of the row blocks (defects from 0, then `sup`, `len`, `plc`, `out`) and the number of rows `m`."
function row_layout(P::STOProblem)
    N   = n_intervals(P.mesh)
    out = 12N + P.A + length(P.rows)
    return (sup = 11N, len = 12N, plc = 12N + P.A, out = out, m = out + length(P.outs))
end

"The outlet row from v = (T_in, Q, τ_{a−1}, τ_a, P_c), see `OutRow`."
function outlet_value(P::STOProblem, o::OutRow, v)
    T_in, Q, τa, τb, P_c = v[1], v[2], v[3], v[4], v[5]
    t   = τa + o.loc * (τb - τa) / P.mesh.K[o.arc]                  # the node's time
    g   = blend(P.model.fc.G, t)                                    # 1: the GSHP runs
    Q_A = o.start ? P.model.ph.Q_0 : Q                              # the Hoval restarts at Q_0
    return T_in + (1 - g) * Q_A / mcp_A(P.model.ph) + g * P.model.ph.Q_G / (RHO_CP * P.model.ph.flow_G) - P_c
end
outlet_cols(P::STOProblem, o::OutRow)     = SVector(12o.node + P.model.intake, i_Q(o.node), i_τ(P, o.arc - 1), i_τ(P, o.arc), i_P(P, o.charge))
outlet_input(P::STOProblem, z, o::OutRow) = SVector{5}(ntuple(i -> z[outlet_cols(P, o)[i]], Val(5)))

"The constraints g(z), in the order of `STOProblem`."
function constraints!(g, C::STOCache, P::STOProblem, z)
    values!(C, P, z)
    N = n_intervals(P.mesh)
    R = row_layout(P)
    for j in 0:N-1
        Φ = C.Φ[j+1]
        for i in 1:11
            g[11j+i] = z[12(j+1)+i] - Φ[i]                          # defect: node j + 1 − map of interval j
        end
    end
    for n in 1:N
        g[R.sup+n] = t_top_s(P, state(z, n)) + z[i_σ(n)]           # supply
    end
    for a in 1:P.A
        g[R.len+a] = z[i_τ(P, a)] - z[i_τ(P, a - 1)]               # arc length
    end
    for (r, row) in enumerate(P.rows)
        g[R.plc+r] = t_top_s(P, state(z, row.node)) - (row.charge > 0 ? z[i_P(P, row.charge)] : 0.0)
    end
    for (r, o) in enumerate(P.outs)
        g[R.out+r] = outlet_value(P, o, outlet_input(P, z, o))
    end
    return g
end

"Number of nonzeros of the constraint Jacobian (the same order as `jacobian!`)."
function jac_nnz(P::STOProblem)
    N = n_intervals(P.mesh)
    n = 0
    for j in 0:N-1
        n += 11 + 11 * 13 + (interval_info(P, j)[4] ? 11 : 0)      # +I, −∂Φ/∂(s, Q, τa, τb), −∂Φ/∂P on a running arc
    end
    return n + 5N + 2P.A + sum((row.charge > 0 ? 5 : 4 for row in P.rows); init = 0) + 5 * length(P.outs)
end

"""
    jacobian!(rows, cols, vals, C, P, z)

The constraint Jacobian: its pattern (`vals === nothing`: fills `rows`, `cols`) or its values (fills `vals`), entry by
entry in the same order.
"""
function jacobian!(rows, cols, vals, C::STOCache, P::STOProblem, z)
    N = n_intervals(P.mesh)
    R = row_layout(P)
    if vals !== nothing
        jacobians!(C, P, z)
    end
    k = Ref(0)
    put(r, c, v) = (k[] += 1; vals === nothing ? (rows[k[]] = r; cols[k[]] = c) : (vals[k[]] = v); nothing)

    # -- Defects --
    for j in 0:N-1
        cj = interval_cols(P, j)
        J  = vals === nothing ? C.J[1] : C.J[j+1]
        for i in 1:11
            put(11j + i, 12(j + 1) + i, 1.0)                        # +I on (s_{j+1}, Q_{j+1})
        end
        for q in 1:14, i in 1:11
            if cj[q] > 0
                put(11j + i, cj[q], -J[i, q])                       # −∂Φ/∂(s_j, Q_j, τ_{a−1}, τ_a, P_c)
            end
        end
    end

    # -- Supply --
    for n in 1:N
        gt = vals === nothing ? zero(SVector{10,Float64}) : ForwardDiff.gradient(s -> t_top_s(P, s), state(z, n))
        for i in TOP_DEP
            put(R.sup + n, 12n + i, gt[i])
        end
        put(R.sup + n, i_σ(n), 1.0)
    end

    # -- Arc lengths --
    for a in 1:P.A
        put(R.len + a, i_τ(P, a - 1), -1.0)
        put(R.len + a, i_τ(P, a), 1.0)
    end

    # -- PLC rows on the tank top --
    for (r, row) in enumerate(P.rows)
        gt = vals === nothing ? zero(SVector{10,Float64}) : ForwardDiff.gradient(s -> t_top_s(P, s), state(z, row.node))
        for i in TOP_DEP
            put(R.plc + r, 12row.node + i, gt[i])
        end
        if row.charge > 0
            put(R.plc + r, i_P(P, row.charge), -1.0)
        end
    end

    # -- PLC rows on the outlet --
    for (r, o) in enumerate(P.outs)
        go = vals === nothing ? zero(SVector{5,Float64}) : ForwardDiff.gradient(v -> outlet_value(P, o, v), outlet_input(P, z, o))
        cs = outlet_cols(P, o)
        for i in 1:5
            put(R.out + r, cs[i], go[i])                            # T_in, Q, τ_{a−1}, τ_a, P_c
        end
    end
    @assert k[] == jac_nnz(P)
    return nothing
end


## 4. Bounds and the initial point
"""
    bounds(P) -> (z_L, z_U, g_L, g_U)

Variables: s_0 and Q_0 fixed; the later states in a wide box (keeps the line searches sane), Q in [0, 60] kW, σ ≥ 0
(σ_0 = 0); τ_0 = 0 and τ_A = T_end fixed, the other τ in [0, T_end]; P_c in [P_lo, P_hi].
Rows: defects = 0; supply ≥ SP_sup + δ; arc lengths in [D_min, D_max] (the first and the last arc from 10 s: the origin
and the horizon end cut them); the PLC rows in their windows; the outlet ≤ P_c − ε.
"""
function bounds(P::STOProblem)
    N   = n_intervals(P.mesh)
    n   = n_vars(P)
    z_L = fill(-Inf, n)
    z_U = fill(Inf, n)
    lo  = SVector(-1.0, 5, 5, 5, 5, 5, 5, 5, 5, -6)                 # x, temperatures, lw
    hi  = SVector(P.model.pt.V_band + 0.5, 70, 70, 70, 70, 70, 70, 70, 70, 0)
    for k in 0:N
        z_L[i_s(k)] = k == 0 ? P.s0 : lo
        z_U[i_s(k)] = k == 0 ? P.s0 : hi
        z_L[i_Q(k)] = k == 0 ? P.Q0 : 0.0
        z_U[i_Q(k)] = k == 0 ? P.Q0 : 60.0
        z_L[i_σ(k)] = 0.0
        z_U[i_σ(k)] = k == 0 ? 0.0 : Inf
    end
    for a in 0:P.A
        z_L[i_τ(P, a)] = a == P.A ? P.T_end : 0.0
        z_U[i_τ(P, a)] = a == 0 ? 0.0 : P.T_end
    end
    for c in 1:P.C
        z_L[i_P(P, c)] = P.P_lo[c]
        z_U[i_P(P, c)] = P.P_hi[c]
    end
    R   = row_layout(P)
    g_L = fill(0.0, R.m)
    g_U = fill(0.0, R.m)
    g_L[R.sup+1:R.sup+N]   .= P.SP_sup + MARGIN
    g_U[R.sup+1:R.sup+N]   .= Inf
    g_L[R.len+1:R.len+P.A] .= [a == 1 || a == P.A ? 10 / 3600 : P.D_min for a in 1:P.A]
    g_U[R.len+1:R.len+P.A] .= P.mesh.D_max
    g_L[R.plc+1:R.out]     .= [row.lo for row in P.rows]
    g_U[R.plc+1:R.out]     .= [row.hi for row in P.rows]
    g_L[R.out+1:R.m]       .= -Inf
    g_U[R.out+1:R.m]       .= -EPS_PLC
    return z_L, z_U, g_L, g_U
end

"""
    initial_point(P, sc) -> z

A consistent initial point (all defects zero): the arc model run from the origin with the switch times and SP_PAC of
`sc` (SP_PAC clamped into its bounds); σ_n = the shortfall at node n plus 0.05 K (strictly inside σ ≥ 0).
"""
function initial_point(P::STOProblem, sc::Schedule)
    N = n_intervals(P.mesh)
    z = zeros(n_vars(P))
    for a in 0:P.A
        z[i_τ(P, a)] = sc.τ[a+1]
    end
    for c in 1:P.C
        z[i_P(P, c)] = clamp(sc.P[c], P.P_lo[c], P.P_hi[c])
    end
    z[i_s(0)] = P.s0
    z[i_Q(0)] = P.Q0
    for j in 0:N-1
        y = interval_at(P, z, j)
        z[i_s(j + 1)] = SVector{10}(ntuple(i -> y[i], Val(10)))
        z[i_Q(j + 1)] = y[11]
        z[i_σ(j + 1)] = max(0.0, P.SP_sup + MARGIN - t_top_s(P, state(z, j + 1))) + 0.05
    end
    return z
end

"The schedule of a solution z (its switch times and SP_PAC)."
schedule_of(P::STOProblem, z) = Schedule(P.on0, [z[i_τ(P, a)] for a in 0:P.A], [z[i_P(P, c)] for c in 1:P.C])

"""
    plan_totals(P, z) -> (cost, E)

The electricity cost [€] and the electricity [kWh] of the plan z over the horizon, from the arc model (the plan's own
prediction, without the shortfall penalty and the end heat).
"""
function plan_totals(P::STOProblem, z)
    Φ = [interval_at(P, z, j) for j in 0:n_intervals(P.mesh)-1]
    return (cost = sum(y[12] for y in Φ), E = sum(y[13] for y in Φ))
end


## 5. Solve
"""
    solve_sto(P, z0; max_iter = 3000, tol = 1e-6, max_wall = 1e20) -> NamedTuple

Ipopt on the NLP from z0: limited-memory Hessian (20 pairs), adaptive barrier, stopped after `max_iter` iterations or
`max_wall` seconds. Gives the solution `z`, the Ipopt `status`, the objective `f`, the `iterations`, the wall time `time`,
the time in the interval maps (`t_val`) and in their Jacobians (`t_jac`), and the cache.
"""
function solve_sto(P::STOProblem, z0; max_iter = 3000, tol = 1e-6, max_wall = 1e20)
    n = n_vars(P)
    R = row_layout(P)
    C = STOCache(n, n_intervals(P.mesh))
    z_L, z_U, g_L, g_U = bounds(P)
    t_val = Ref(0.0)
    t_jac = Ref(0.0)
    iters = Ref(0)

    # -- The callbacks of Ipopt's C interface --
    eval_f(z)                       = (t_val[] += @elapsed values!(C, P, z); objective(C, P, z))
    eval_grad_f(z, grad)            = (t_jac[] += @elapsed jacobians!(C, P, z); objective_gradient!(grad, C, P, z); nothing)
    eval_g(z, g)                    = (t_val[] += @elapsed values!(C, P, z); constraints!(g, C, P, z); nothing)
    eval_jac_g(z, rows, cols, vals) = (vals !== nothing && (t_jac[] += @elapsed jacobians!(C, P, z)); jacobian!(rows, cols, vals, C, P, z))
    intermediate(alg, iter, args...) = (iters[] = iter; true)

    # -- Problem, options, solve --
    prob = Ipopt.CreateIpoptProblem(n, z_L, z_U, R.m, g_L, g_U, jac_nnz(P), 0, eval_f, eval_g, eval_grad_f, eval_jac_g, nothing)
    Ipopt.AddIpoptStrOption(prob, "hessian_approximation", "limited-memory")
    Ipopt.AddIpoptIntOption(prob, "limited_memory_max_history", 20)
    Ipopt.AddIpoptStrOption(prob, "mu_strategy", "adaptive")
    Ipopt.AddIpoptNumOption(prob, "tol", tol)
    Ipopt.AddIpoptIntOption(prob, "max_iter", max_iter)
    Ipopt.AddIpoptNumOption(prob, "max_wall_time", max_wall)
    Ipopt.AddIpoptIntOption(prob, "print_level", 0)
    Ipopt.SetIntermediateCallback(prob, intermediate)
    prob.x .= z0
    wall   = @elapsed status = Ipopt.IpoptSolve(prob)
    return (z = copy(prob.x), status = Ipopt.ApplicationReturnStatus(status), f = prob.obj_val, iterations = iters[],
            time = wall, t_val = t_val[], t_jac = t_jac[], cache = C)
end

"An Ipopt result is usable: solved, or solved to the acceptable level."
converged(status::Ipopt.ApplicationReturnStatus) = status in (Ipopt.Solve_Succeeded, Ipopt.Solved_To_Acceptable_Level)


## 6. SP_PAC windows and whole degrees
"""
    p_interval(P, z) -> (lb, ub)

For each charge, the SP_PAC (= SP_stock while it runs) that its PLC rows allow along the trajectory of z, within
[P_lo, P_hi]:

    lb_c = max over its rows of (T_top − hi, outlet + ε),    ub_c = min over its rows of (T_top − lo)

(T_top − hi: the start, no relay stop; outlet + ε: the outlet below SP_stock; T_top − lo: no second heat pump).
lb_c > ub_c when no SP_PAC fits this trajectory.
"""
function p_interval(P::STOProblem, z)
    lb = copy(P.P_lo)
    ub = copy(P.P_hi)
    for row in P.rows
        if row.charge > 0
            T = t_top_s(P, state(z, row.node))
            lb[row.charge] = max(lb[row.charge], T - row.hi)
            ub[row.charge] = min(ub[row.charge], T - row.lo)
        end
    end
    for o in P.outs
        outlet = outlet_value(P, o, outlet_input(P, z, o)) + z[i_P(P, o.charge)]
        lb[o.charge] = max(lb[o.charge], outlet + EPS_PLC)
    end
    return lb, ub
end

"""
    whole_degrees(P, z) -> Vector{Float64}

Whole-°C SP_PAC for each charge of the solution z (the PLC takes whole degrees): the whole degree nearest the continuous
P_c inside its `p_interval` along the solution's trajectory; only when that interval holds no whole degree, the next one
above P_c (the polish then moves the switch times). The windows can be narrow: with off1 = 4 and off2 = 7 K a start must
find T_top inside 2.4 K.
"""
function whole_degrees(P::STOProblem, z)
    lb, ub = p_interval(P, z)
    P_c    = schedule_of(P, z).P
    out    = similar(P_c)
    for c in eachindex(P_c)
        whole  = ceil(lb[c] - 1e-9):floor(ub[c] + 1e-9)
        out[c] = isempty(whole) ? ceil(P_c[c] - 0.05) : whole[argmin(abs.(whole .- P_c[c]))]
    end
    return out
end


## 7. One schedule shape
"""
    solve_schedule(make, sc; max_remesh = 3, polish = true, max_iter = 3000, max_wall = 1e20, deadline = Inf) -> NamedTuple

The best plan of the shape of `sc` (its number of charges and on/off order), in up to three stages:
1. solve with continuous SP_PAC, from the times and SP_PAC of `sc`;
2. if an arc ends at its longest allowed length (K_a·L_MAX), the mesh, not the PLC, was limiting it: re-mesh from the
   solution and solve again (at most `max_remesh` times);
3. `polish = true`: make SP_PAC whole °C (`whole_degrees`), fix it, and solve again for the switch times only.
   The receding horizon skips this (`realise` makes the written setpoints whole °C).

`make(sc; P_lo, P_hi)` builds the STOProblem of a schedule. Each solve stops after `max_iter` Ipopt iterations (the
cap that makes the result independent of the computer's load), or after `max_wall` seconds, or at the wall-clock time
`deadline` (`time()` seconds; the controller step's time budget), whichever comes first. Gives the problem `P`, the
solution `z`, the solves `steps` (name => (problem, result)), the schedule `sc` of the solution and the last Ipopt
`result`.
"""
function solve_schedule(make, sc::Schedule; max_remesh = 3, polish = true, max_iter = 3000, max_wall = 1e20, deadline = Inf)
    # The wall-time cap of the next solve: max_wall, or less when the deadline is nearer (Ipopt needs a cap > 0)
    wall_cap() = clamp(min(max_wall, deadline - time()), 1e-3, 1e20)

    steps = Pair{String,Any}[]
    P     = make(sc)
    r     = solve_sto(P, initial_point(P, sc); max_iter, max_wall = wall_cap())
    push!(steps, "continuous SP_PAC" => (P, r))
    for k in 1:max_remesh
        L = [r.z[i_τ(P, a)] - r.z[i_τ(P, a - 1)] for a in 1:P.A]
        if all(L .< 0.98 .* P.mesh.D_max)
            break
        end
        sc = schedule_of(P, r.z)
        P  = make(sc)
        r  = solve_sto(P, initial_point(P, sc); max_iter, max_wall = wall_cap())
        push!(steps, "re-mesh $k" => (P, r))
    end
    if polish
        sc_round = Schedule(P.on0, schedule_of(P, r.z).τ, whole_degrees(P, r.z))
        P = make(sc_round; P_lo = sc_round.P, P_hi = sc_round.P)
        r = solve_sto(P, initial_point(P, sc_round); max_iter, max_wall = wall_cap())
        push!(steps, "whole-°C SP_PAC" => (P, r))
    end
    return (P = P, z = r.z, steps = steps, sc = schedule_of(P, r.z), result = r)
end
