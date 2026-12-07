# What the controller knows about one horizon, on its 15-min grid: the disturbance forecasts, the electricity price, and
# what the PLC does on its own (priority, availability, its own setpoints); the PLC parameters that hold over the horizon;
# and the smooth blend of 15-min values that keeps the cost of a plan differentiable in its switch times.
#
# Sections: 1. forecasts   2. PLC parameters   3. the smooth blend at the block edges

export Forecast, PLCParameters, n_blocks, forecast_window, blend

const OMEGA = 1 / 60                    # width of the blend at the block edges [h]


## 1. Forecasts
"""
    Forecast(; q, T_r, V_dist, T_air, T_src, price, geo, avail_A, avail_G, SP_stock, SP_PAC)

The horizon seen from one step, one value per 15-min block (block k covers [(k − 1)·Δ, k·Δ) h after the step, Δ = 15 min):

- disturbances: district heat `q` [kW], district return `T_r` [°C], district flow `V_dist` [m³/h], outdoor air `T_air`
  [°C], GSHP brine into the evaporator `T_src` [°C]
- `price`: electricity [€/kWh]
- the PLC on its own: priority `geo` (block C, `true` = GSHP first), the machines' availability `avail_A`, `avail_G`,
  and the setpoints it writes without the MPC, `SP_stock` and `SP_PAC` (block B)

Derived: `G` = 1.0 where the GSHP is the priority heat pump (the GEO priority, or the ASHP unavailable), else 0.0; the
priority heat pump is the one the relay starts first (`running`). When neither machine is available G = 0 and no charge
can run: the caller must not plan there.
"""
struct Forecast
    q::Vector{Float64}          # district heat [kW]
    T_r::Vector{Float64}        # district return [°C]
    V_dist::Vector{Float64}     # district flow [m³/h]
    T_air::Vector{Float64}      # outdoor air [°C]
    T_src::Vector{Float64}      # GSHP brine into the evaporator [°C]
    price::Vector{Float64}      # electricity [€/kWh]
    geo::Vector{Bool}           # PLC block C: the GSHP has priority
    avail_A::Vector{Bool}       # the ASHP can run
    avail_G::Vector{Bool}       # the GSHP can run
    SP_stock::Vector{Float64}   # the PLC's own SP_stock [°C]
    SP_PAC::Vector{Float64}     # the PLC's own SP_PAC [°C]
    G::Vector{Float64}          # 1: the GSHP is the priority heat pump, 0: the ASHP
end

function Forecast(; q, T_r, V_dist, T_air, T_src, price, geo, avail_A, avail_G, SP_stock, SP_PAC)
    n = length(q)
    for (name, v) in (("T_r", T_r), ("V_dist", V_dist), ("T_air", T_air), ("T_src", T_src), ("price", price), ("geo", geo),
                      ("avail_A", avail_A), ("avail_G", avail_G), ("SP_stock", SP_stock), ("SP_PAC", SP_PAC))
        if length(v) != n
            error("Forecast: $name has $(length(v)) blocks, q has $n")
        end
    end
    for (name, v) in (("q", q), ("T_r", T_r), ("V_dist", V_dist), ("T_air", T_air), ("T_src", T_src), ("price", price),
                      ("SP_stock", SP_stock), ("SP_PAC", SP_PAC))
        if any(isnan, v)
            error("Forecast: missing values in $name")
        end
    end
    G = [Float64(ag && (g || !aa)) for (g, aa, ag) in zip(geo, avail_A, avail_G)]
    return Forecast(collect(Float64, q), collect(Float64, T_r), collect(Float64, V_dist), collect(Float64, T_air),
                    collect(Float64, T_src), collect(Float64, price), collect(Bool, geo), collect(Bool, avail_A),
                    collect(Bool, avail_G), collect(Float64, SP_stock), collect(Float64, SP_PAC), G)
end

"Number of 15-min blocks of a forecast."
n_blocks(fc::Forecast) = length(fc.q)

"""
    forecast_window(fc, b0, n) -> Forecast

The blocks b0 + 1 … b0 + n of `fc` as a forecast of their own (block b0 + 1 becomes block 1): the horizon of the step
that starts b0 blocks after the start of `fc`.
"""
function forecast_window(fc::Forecast, b0::Int, n::Int)
    if b0 < 0 || b0 + n > n_blocks(fc)
        error("forecast_window: blocks $(b0 + 1)–$(b0 + n) asked, the forecast has $(n_blocks(fc))")
    end
    r = b0+1:b0+n
    return Forecast(fc.q[r], fc.T_r[r], fc.V_dist[r], fc.T_air[r], fc.T_src[r], fc.price[r], fc.geo[r], fc.avail_A[r],
                    fc.avail_G[r], fc.SP_stock[r], fc.SP_PAC[r], fc.G[r])
end


## 2. PLC parameters
"""
    PLCParameters(SP_sup, off1, off2)

The PLC parameters that hold over a horizon: the district supply setpoint `SP_sup` [°C] (block F; the tank top must stay
above it), and the storage relay offsets `off1`, `off2` [K] (block D: the priority heat pump starts when
T_top < SP_stock − off1, the second one when T_top < SP_stock − off2).
"""
struct PLCParameters
    SP_sup::Float64
    off1::Float64
    off2::Float64
end


## 3. The smooth blend at the block edges
"""
    blend(v, t) -> value at time t [h after the step]

The block values v blended at the block edges. With k = the block of t (0-based) and Δ = 15 min:

    v_{k−1} + (v_k − v_{k−1})·S(t − k·Δ) + (v_{k+1} − v_k)·S(t − (k + 1)·Δ),    S(u) = 1/(1 + e^(−u/ω)), ω = 1 min

This equals v_k away from the edges and is halfway at an edge. It is smooth in t, so the cost of a plan is smooth in its
switch times; the jump left at an edge is e^(−Δ/ω) ≈ 3e-7 of the step. Block 0 uses itself as the block before it, the
last block itself as the block after it. The block index is taken from the value of t (also when t is a dual number).
"""
function blend(v::Vector{Float64}, t)
    n      = length(v)
    k      = clamp(floor(Int, ForwardDiff.value(t) / BLOCK), 0, n - 1)    # block of t, 0-based
    v_prev = v[max(k, 1)]                                           # block k − 1 (block 0 at the start)
    v_k    = v[k+1]
    v_next = v[min(k + 2, n)]                                       # block k + 1 (the last block at the end)
    S(u)   = 1 / (1 + exp(-u / OMEGA))
    return v_prev + (v_k - v_prev) * S(t - k * BLOCK) + (v_next - v_k) * S(t - (k + 1) * BLOCK)
end
