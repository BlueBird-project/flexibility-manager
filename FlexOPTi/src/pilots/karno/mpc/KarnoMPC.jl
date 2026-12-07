"""
    KarnoMPC

The model-predictive controller of the Karno heat pumps, on top of `KarnoPlantModel` (tank model, PLC relay, heat
pumps, twin: ../model/). The enclosing module defines `KarnoPlantModel` first (the pilot's Karno.jl).

The PLC stays as programmed. Every write period (15 min by default) the controller writes two setpoints, SP_stock and
SP_PAC; the PLC's storage relay (block D) and the Hoval loop (block E) do the rest. So the controller plans what the
relay will do: a sequence of charges of the priority heat pump, each with a start time, a stop time and an SP_PAC.

Working principle of one step (`mpc_step!`):
1. The PLC's own operation: the twin, run over the horizon with the PLC's own setpoints, gives its charges.
2. Plan: for every number of charges from the PLC's count to that count + `n_extra`, the switching-time NLP (the start
   and stop times and the SP_PAC of each charge, the PLC's rules as constraints) is solved with Ipopt. The plan with
   the lowest electricity cost − value of the heat left at the end + `start_cost` per start is kept.
3. Realise: the whole-°C SP_stock and SP_PAC whose relay, simulated over the write period, reproduces the plan's
   switches in that period. These are written.

| file              | what it gives                                                                          |
|-------------------|----------------------------------------------------------------------------------------|
| `forecast.jl`     | `Forecast`, `PLCParameters`, `blend`: the 15-min forecasts of a horizon, smooth in time |
| `arc_model.jl`    | `ArcModel`, `interval_map`, `tank_heat`: the plant along a running or off arc (RK4)    |
| `schedule.jl`     | `Schedule`, `Mesh`, `shift_schedule`, `add_charge`, `drop_charge`: plans of charges    |
| `sto.jl`          | `STOProblem`, `solve_sto`, `solve_schedule`: the switching-time NLP and its solve      |
| `charges.jl`      | `tidy`, `sweep_count`: well-formed starts, the sweep over the number of charges        |
| `controller.jl`   | `MPCSettings`, `MPC`, `mpc_step!`, `realise`, `relay_switches`: the receding horizon   |

The NLP is written for the heat-conserving tank model e_jet: `TankModel(n_cold = 3, conserving = true)` with the
parameters of the digital twin file (10 states: x, Th1, C1, C2, C3, Tb, T1, T4, Tm, lw).
"""
module KarnoMPC

## Packages
using LinearAlgebra, Statistics, Printf, StaticArrays
import ForwardDiff, DiffResults, Ipopt
using ..KarnoPlantModel
import ..KarnoPlantModel: RHO_CP, mcp_A

const BLOCK = 0.25                      # the MPC grid: 15-min blocks [h]

## Files (the order matters: each file uses the ones above it)
include("forecast.jl")                  # Forecast, PLCParameters, blend
include("arc_model.jl")                 # ArcModel, arc_rhs, interval_map, tank_heat
include("schedule.jl")                  # Schedule, Mesh, shift_schedule, add_charge, drop_charge
include("sto.jl")                       # STOProblem, solve_sto, solve_schedule, whole_degrees
include("charges.jl")                   # tidy, sweep_count
include("controller.jl")                # MPCSettings, MPC, mpc_step!, realise, relay_switches

end
