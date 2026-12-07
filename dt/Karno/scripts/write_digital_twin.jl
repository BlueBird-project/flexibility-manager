# Write the digital twin file of the trained Karno model: what the controller (FlexOPTi, pilot Karno) runs from.
# The tank model e_jet with the parameters of results/HYW3u_ej_pars.csv (scripts/fit_tank.jl, CONSERVING=true, N_COLD=3),
# the heat-pump parameters of results/HP_pars.csv (scripts/fit_heat_pumps.jl), and the check: a 24-h run of the twin on
# the logged inputs of a day where both heat pumps run, which FlexOPTi must reproduce with its copy of the equations.
# Run as a whole:
#     nice -n 10 julia -t 1 scripts/write_digital_twin.jl          (TWIN_FILE, CHECK_START can be set as environment variables)
# Times are UTC.
#
# 0. setup   1. the data the parameters were fitted on   2. the file

## 0. Setup
import Pkg; Pkg.activate(joinpath(@__DIR__, ".."))
using Dates, DataFrames, Printf
include(joinpath(@__DIR__, "../src/GreyBox.jl")); include(joinpath(@__DIR__, "../src/Karno.jl"))
using .GreyBox, .Karno
include(joinpath(@__DIR__, "tank_parameters.jl"))                   # TANK_PARAMETERS

RESULTS     = joinpath(@__DIR__, "../results")
PATH        = joinpath(@__DIR__, "../data/karno-410708_raw_k0001_20261001.parquet")
TWIN_FILE   = get(ENV, "TWIN_FILE", joinpath(RESULTS, "digital_twin_karno.json"))
CHECK_START = DateTime(get(ENV, "CHECK_START", "2026-11-06T00:00"))    # 6 Nov: priority both ways, ASHP and GSHP run


## 1. The data the parameters were fitted on (for the record in the file)
# Tank: the FIT windows of scripts/fit_tank.jl; heat pumps: the data range of scripts/fit_heat_pumps.jl
TRAINING_WINDOWS = (tank       = [(DateTime(2026, 10, 13), DateTime(2026, 10, 17)),
                                  (DateTime(2026, 10, 19), DateTime(2026, 10, 24)),
                                  (DateTime(2026, 11, 1, 9, 10), DateTime(2026, 11, 2, 12, 25)),
                                  (DateTime(2026, 11, 4, 8), DateTime(2026, 11, 8, 12))],
                    heat_pumps = [(DateTime(2026, 10, 2), DateTime(2026, 11, 10, 11, 25))])


## 2. The file
raw  = read_raw_table(PATH)
file = write_digital_twin_file(TWIN_FILE, raw; tank_csv = joinpath(RESULTS, "HYW3u_ej_pars.csv"),
                               hp_csv = joinpath(RESULTS, "HP_pars.csv"), tank_parameters = TANK_PARAMETERS,
                               training_windows = TRAINING_WINDOWS, check_start = CHECK_START)
@printf("written: %s (%.0f kB), check from %s\n", file, filesize(file) / 1e3, CHECK_START)
