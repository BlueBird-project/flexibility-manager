"""
    Karno

The Karno plant on top of `GreyBox`, what the dt trains: data loading (`karno/data.jl`), the tank model
(`karno/tank_model.jl`), forecast scores on test sets (`karno/scores.jl`), the heat-pump laws from setpoints to heat
and electrical power and their fits (`karno/heat_pumps.jl`), and the digital twin file that hands the trained model to
the controller (`karno/digital_twin_file.jl`). The PLC relay and the closed loop that the MPC predicts with are the
controller's (FlexOPTi/src/pilots/karno/model). Include `GreyBox.jl` first.
"""
module Karno

## Packages
using LinearAlgebra, Statistics, Dates, StaticArrays, DataFrames, Parquet2, Printf
import ForwardDiff, JSON
using ..GreyBox

## Files
include("karno/data.jl")                # load_karno, pump_only
include("karno/tank_model.jl")          # TankModel, tank_sde, tank_segments
include("karno/scores.jl")              # score_sets
include("karno/heat_pumps.jl")          # load_heat_pumps, hoval_heat, cop_ashp, cop_gshp, fits
include("karno/digital_twin_file.jl")   # write_digital_twin_file: the trained model for the controller

export check_parameters

"""
    check_parameters(m, ps) -> ParSet

The table `ps` reduced to the parameters the model `m` uses. Errors if one is missing (e.g. a typo);
parameters the configuration does not use (e.g. kd, ginv, wb with one hot and one cold layer, or Hb
without the bypass) are left out with a note, so the same table serves every configuration.
"""
function check_parameters(m::TankModel, ps::ParSet)
    needed        = required_parameters(m)
    present       = names(ps)
    missing_names = setdiff(needed, present)
    extra_names   = setdiff(present, needed)
    if !isempty(missing_names)
        error("parameters missing for this model: ", join(missing_names, ", "))
    end
    if !isempty(extra_names)
        println("not used by this model configuration, left out: ", join(extra_names, ", "))
    end
    return ParSet([p for p in ps.pars if p.name in needed])
end

end
