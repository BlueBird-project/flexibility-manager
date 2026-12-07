# Karno PLC, as programmed (Karno/documentation/generated/PLC/plc_control_logic.tex, sections A–D). FlexOPTi's own (the
# dt has no closed loop). `load_plc` takes the raw sensor table, and the grid's ends are required.
#
#   A. mode       night/cold when T_air < T_ext_threshold, day/mild when T_air > T_ext_threshold + dT_ext_db, else keep
#   B. setpoints  the active SP_stock, SP_PAC (ASHP outlet) and SP_sup (district supply) of the mode
#   C. priority   GEO (GSHP first) when T_air ≤ 5 °C, AERO (ASHP first) when T_air ≥ 6 °C, else keep   (since 25 Apr 2026)
#   D. relay      on T_top: priority HP on below SP_stock − off1, second HP on below SP_stock − off2,
#                 both off at T_top ≥ SP_stock, else keep (hysteresis)
#
# Every block has memory, so each is a function (old state, inputs) → new state, evaluated once per interval
# of the caller (the PLC scans every few seconds; the twin also locates relay switches inside an interval).
#
# Sections: 1. mode and priority   2. storage relay   3. which heat pump runs   4. logged PLC signals

export Relay, mode_step, priority_step, relay_update, running, load_plc


## 1. Mode and priority
"""
    mode_step(cold, T_air, threshold, deadband) -> Bool

PLC block A, the mode automaton (`true` = night/cold level, flag f_SP_cold):

    cold and T_air > threshold + deadband   → day (false)
    day  and T_air < threshold              → night (true)
    otherwise                               → keep

October 2026: threshold (T_ext_threshold) 0 °C, deadband (dT_ext_db) 1 K.
"""
function mode_step(cold::Bool, T_air, threshold, deadband)
    if cold && T_air > threshold + deadband
        return false
    elseif !cold && T_air < threshold
        return true
    else
        return cold
    end
end

"""
    priority_step(geo, T_air; on = 5.0, off = 6.0) -> Bool

PLC block C since 25 April 2026 (`true` = GEO priority, the GSHP starts first; flag f_soil_sup_air):
GEO at T_air ≤ `on`, AERO at T_air ≥ `off`, in between keep. The 5 °C setpoint is not logged; the
1 K deadband is measured (7 switches each way).
"""
function priority_step(geo::Bool, T_air; on = 5.0, off = 6.0)
    if T_air <= on
        return true
    elseif T_air >= off
        return false
    else
        return geo
    end
end


## 2. Storage relay
"""
    Relay(prio, second)

State of the storage relay (PLC block D): `prio` = the priority heat pump is enabled, `second` = the
second heat pump is enabled. Which machine each one is depends on the priority (`running`).
"""
struct Relay
    prio::Bool
    second::Bool
end

"""
    relay_update(r, T_top, SP_stock, off1, off2) -> Relay

PLC block D, one evaluation, in the order of the PLC code:

    not prio   and T_top < SP_stock − off1   → prio = on        (start the priority heat pump)
    not second and T_top < SP_stock − off2   → second = on      (start the second heat pump)
    T_top ≥ SP_stock                         → prio = second = off   (stop both)
    otherwise keep (hysteresis)

T_top is the tank-top sensor TT6.01 (the PLC's T_s_PLC equals T_top within 0.15 K in 96.8 % of samples).
Offsets since 26 Sep 2026: off1 = 5 K, off2 = 10 K (4 / 5–7 K on some days).
"""
function relay_update(r::Relay, T_top, SP_stock, off1, off2)
    prio   = r.prio
    second = r.second
    if !prio && T_top < SP_stock - off1
        prio = true
    end
    if !second && T_top < SP_stock - off2
        second = true
    end
    if T_top >= SP_stock
        prio   = false
        second = false
    end
    return Relay(prio, second)
end


## 3. Which heat pump runs
"""
    running(r, geo, avail_A = true, avail_G = true) -> (z_A, z_G)

ASHP and GSHP enabled, from the relay and the priority: with AERO priority the ASHP is the priority heat pump,
with GEO priority the GSHP is.

A machine that is not available (out of service, or held off by the operator or a PLC scenario) never runs, and the
priority falls to the other one. Seen in the logs of 31 Oct – 2 Nov 2026 (scenarios 31/33): the ASHP was never
enabled, and the GSHP started at the priority threshold SP_stock − off1 although the priority flag said AERO.
"""
function running(r::Relay, geo::Bool, avail_A::Bool = true, avail_G::Bool = true)
    gshp_first = avail_G && (geo || !avail_A)
    if gshp_first
        return (avail_A && r.second, r.prio)
    else
        return (avail_A && r.prio, avail_G && r.second)
    end
end


## 4. Logged PLC signals
"""
    load_plc(raw; t0, t1) -> DataFrame

From the raw sensor table `raw` (as `load_karno`): the PLC signals on the 5-min grid `t0, t0 + 5 min, …, t1 − 5 min` (UTC),
as logged (snapshots, missing = NaN, a missing flag = false), with the setpoints of the active mode resolved as the PLC
does (block B):

- `time`, `T_air`, `T_s` (T_s_PLC, the tank temperature the relay compares)
- mode and priority: `cold` (f_SP_cold), `geo` (f_soil_sup_air), `threshold` (T_ext_threshold), `deadband` (dT_ext_db)
- active setpoints: `SP_stock`, `SP_PAC` (SP_ASHP_Max if cold, else SP_ASHP_Min), `SP_sup` (T_set_dist_cold if cold,
  else T_set_dist_mild), `off1`, `off2` (dT_off1, dT_off2)
- relay outputs: `en_A`, `en_G` (en_ASHP, en_GSHP: enables sent to the heat pumps), `z_A`, `z_G` (z_ASHP, z_GSHP)
"""
function load_plc(raw::AbstractDataFrame; t0::DateTime, t1::DateTime)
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

    # -- 3. The data frame, with the setpoints of the active mode --
    cold = flag(:f_SP_cold)
    return DataFrame(time = grid, T_air = col(:T_air), T_s = col(:T_s_PLC),
                     # mode and priority
                     cold = cold, geo = flag(:f_soil_sup_air), threshold = col(:T_ext_threshold), deadband = col(:dT_ext_db),
                     # active setpoints
                     SP_stock = col(:SP_stock), SP_PAC = ifelse.(cold, col(:SP_ASHP_Max), col(:SP_ASHP_Min)),
                     SP_sup = ifelse.(cold, col(:T_set_dist_cold), col(:T_set_dist_mild)), off1 = col(:dT_off1), off2 = col(:dT_off2),
                     # relay outputs
                     en_A = flag(:en_ASHP), en_G = flag(:en_GSHP), z_A = flag(:z_ASHP), z_G = flag(:z_GSHP))
end
