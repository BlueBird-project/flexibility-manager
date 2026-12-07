"""
    KarnoPlantModel

The plant model of Karno as the controller runs it. FlexOPTi runs from the digital twin file alone: the file names the
equations (`EQUATIONS`, `EQUATIONS_VERSION`) and gives every number they need; the equations are this code.

Two kinds of code:
- copies of the dt's trained model (dt/Karno): the grey-box tank model e_jet, the heat-pump laws, the unscented Kalman
  filter that gives the tank state, and the sensor loaders. The copies keep the names and the code of the dt, so that
  the two can be compared file by file. The differences: only what running needs (no fits, no parameter tables, no
  plots, no parquet reader), only the heat-conserving tank model e_jet (`TankModel(n_cold = 3, conserving = true)`),
  and the ASHP flow while it runs is `ph.flow_A` [m³/h] from the file (dt: `NOM_FLOW`);
- FlexOPTi's own: the PLC relay and the closed loop of tank, relay and heat pumps (the Hoval loop) that the MPC predicts
  with (`plc.jl`, `twin.jl`). The dt has no closed loop: it trains the parameters these use.

The digital twin file carries a check of the copies (`model_check.jl`): a 24-h open-loop run of the tank and the COP
laws, computed by the dt. FlexOPTi computes the same through this code and refuses the file when a value differs.

| file                  | what it gives                                                                              |
|-----------------------|--------------------------------------------------------------------------------------------|
| `sde_model.jl`        | `SDEModel`, `Segment`, `n_substeps`: the model and data types of the filter (dt: greybox/cdekf.jl) |
| `sensor_signals.jl`   | `DT`, `load_karno`: the raw 5-min sensor table → the tank's inputs and observations (dt: karno/data.jl) |
| `tank_model.jl`       | `TankModel`, `tank_sde`, `initial_state`, `tank_segments`: the tank e_jet (dt: karno/tank_model.jl) |
| `heat_pumps.jl`       | `RHO_CP`, `mcp_A`, `cop_ashp`, `cop_gshp`, `load_heat_pumps` (dt: karno/heat_pumps.jl)      |
| `plc.jl`              | `Relay`, `relay_update`, `running`, `load_plc`: the PLC as programmed (FlexOPTi's own)       |
| `twin.jl`             | `Plant`, `TwinInput`, `PlantState`, `advance`, `simulate_twin`: the closed loop (FlexOPTi's own) |
| `state_filter.jl`     | `mean_step`, `llpf`: the mean step and the unscented Kalman filter (dt: greybox/llpf.jl)    |
| `model_check.jl`      | `check_digital_twin`: the twin file's check of the copies, run through this code           |

Units: m³, h, kW, kWh, °C. Times are UTC.
"""
module KarnoPlantModel

## Packages
using LinearAlgebra, Statistics, Dates, StaticArrays, DataFrames
import ForwardDiff
import LowLevelParticleFilters as LLPF

## The equations this code implements (the digital twin file must name the same)
"Name of the equation set: the heat-conserving tank model e_jet and the heat-pump laws (trained by dt/Karno)."
const EQUATIONS = "karno_e_jet"

"Version of the equation set. A change of the equations in dt/Karno and here goes with a new version."
const EQUATIONS_VERSION = "1.0.0"

## Files (the order matters: each file uses the ones above it)
include("sde_model.jl")                 # SDEModel, Segment, n_substeps
include("sensor_signals.jl")            # DT, segments, fill_na, load_karno
include("tank_model.jl")                # TankModel, tank_sde, initial_state, tank_segments, INPUTS, OUTPUTS
include("heat_pumps.jl")                # RHO_CP, mcp_A, cop_ashp, cop_gshp, load_heat_pumps
include("plc.jl")                       # Relay, relay_update, running, load_plc
include("twin.jl")                      # Plant, TwinInput, PlantState, advance, simulate_twin
include("state_filter.jl")              # llpf
include("model_check.jl")               # check_digital_twin

end
