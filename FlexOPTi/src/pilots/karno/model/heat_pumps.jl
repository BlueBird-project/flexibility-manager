# Karno heat pumps: the laws the twin runs with, and the heat-pump signals of the sensor table. Copy of dt/Karno
# karno/heat_pumps.jl, sections 1 and 3 (the COP laws); the fits and their checks are not here.
#   ASHP (modulated)  COP    η·(T_sup + 273.15)/(T_sup − T_air + b·Q)               (Carnot with a load term)
#   GSHP (on/off)     heat   Q_G
#                     COP    cop0 + cop_src·T_src + cop_sup·T_sup                   (affine)
#   both              T_sup = T_in + Q/ṁc_p,  P = Q/COP
# The Hoval inner loop of the ASHP (its heat Q) is in twin.jl.
#
# Difference with the dt: ṁc_p of the ASHP is `mcp_A(ph)` = ph.flow_A·ρc_p, with the ASHP flow from the heat-pump
# parameters (dt: the constant MCP_A = NOM_FLOW·RHO_CP, NOM_FLOW = 2.85 m³/h).
#
# Sections: 1. constants and data   2. the laws

export RHO_CP, HEAT_PUMP_PARAMETERS, mcp_A, load_heat_pumps, cop_ashp, cop_gshp


## 1. Constants and data
const T_K    = 273.15               # 0 °C [K]
const RHO_CP = 1.161                # volumetric heat capacity of water [kWh/(m³K)] (rho_cp of the tank parameters)

"""
Every heat-pump parameter the twin uses:
- ASHP, Hoval loop: `Q_min`, `Q_0` [kW] (minimum-speed heat, heat at a start), `gamma` [-] (share of the gap closed per
  step of the discrete law), `hoval_step` [h] (that step), `qmax0` [kW], `qmax1` [kW/K] (full-speed heat in T_air),
  `flow_A` [m³/h] (flow while it runs)
- ASHP, COP: `eta` [-], `b` [K/kW]
- GSHP: `cop0` [-], `cop_src`, `cop_sup` [1/K] (COP), `Q_G` [kW] (heat while it runs), `flow_G` [m³/h] (flow while it runs)
"""
const HEAT_PUMP_PARAMETERS = (:Q_min, :Q_0, :gamma, :hoval_step, :qmax0, :qmax1, :flow_A, :eta, :b,
                              :cop0, :cop_src, :cop_sup, :Q_G, :flow_G)

"ASHP flow × heat capacity ṁc_p [kW/K]: the flow while it runs `ph.flow_A` [m³/h] times `RHO_CP`."
mcp_A(ph) = ph.flow_A * RHO_CP

"""
    load_heat_pumps(raw; t0, t1) -> DataFrame

From the raw sensor table `raw` (as `load_karno`): the heat-pump signals on the 5-min grid `t0, t0 + 5 min, …, t1 − 5 min`
(UTC), as logged: each value is the snapshot at its time stamp (no counter differences, no interpolation; missing = NaN).

Columns (kW, °C, L/h, %):
- `time`, `T_air` outdoor air, `SP_PAC` ASHP outlet setpoint: SP_ASHP_Max when f_SP_cold is set (cold mode),
  else SP_ASHP_Min (a missing flag counts as mild mode)
- ASHP: `dV_A` flow, `Q_A` heat (dQ_ASHP), `P_A` electricity (P_el_ASHP / 1000), `T_inA` intake from the
  tank (return meter T_ASHP_ret_TM), `T_outA` outlet (T_ASHP_sup_TM), `nu_A` compressor speed
- GSHP: `dV_G`, `Q_G`, `P_G`, `T_inG`, `T_outG` (same meters), `T_src` brine into the evaporator (T_GSHP_evap_in)
"""
function load_heat_pumps(raw::AbstractDataFrame; t0::DateTime, t1::DateTime)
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


## 2. The laws (p: a NamedTuple of the heat-pump parameters)
"""
    cop_ashp(T_sup, T_air, Q, p)

ASHP COP: the Carnot COP between the outlet water and the outdoor air, with an extra lift b·Q inside the heat
exchangers that grows with the heat rate:

    COP = η·(T_sup + 273.15)/(T_sup − T_air + b·Q)          η = p.eta, b = p.b [K/kW]
"""
cop_ashp(T_sup, T_air, Q, p) = p.eta * (T_sup + T_K) / (T_sup - T_air + p.b * Q)

"""
    cop_gshp(T_src, T_sup, p)

GSHP COP, affine in the brine temperature into the evaporator and the outlet temperature:

    COP = cop0 + cop_src·T_src + cop_sup·T_sup
"""
cop_gshp(T_src, T_sup, p) = p.cop0 + p.cop_src * T_src + p.cop_sup * T_sup
