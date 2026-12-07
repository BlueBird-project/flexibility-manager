"""
    GreyBox

Generic building blocks for grey-box models written as stochastic differential equations (SDEs)
and fitted by maximum likelihood with a continuous-discrete extended Kalman filter (EKF).
Nothing in this module knows about the Karno tank; the tank lives in `Karno.jl`.

| file                          | what it gives                                                     |
|-------------------------------|-------------------------------------------------------------------|
| `greybox/parameters.jl`       | `Par`, `ParSet`: parameter table, fixed / fitted, log scale, CSV   |
| `greybox/segments.jl`         | time windows, masks, data segments                                 |
| `greybox/cdekf.jl`            | `SDEModel`, `Segment`, the filter `ekf`, the NLL of a segment      |
| `greybox/llpf.jl`             | the same with the UKF / iterated EKF of LowLevelParticleFilters.jl |
| `greybox/forecast.jl`         | open-loop forecasts from filtered states, errors by lead time      |
| `greybox/fit.jl`              | `Problem`, joint NLL over segments, `fit` (L-BFGS-B)               |
| `greybox/identifiability.jl`  | Hessian, standard errors, correlations, weak directions            |
| `greybox/residuals.jl`        | one-step prediction residuals, autocorrelation, Q-Q, periodogram   |
| `greybox/trajectories.jl`     | filtered states and open-loop forecasts along the data, to plot    |
| `greybox/plots.jl`            | plots of residuals, forecast errors, trajectories (Plots.jl)       |
"""
module GreyBox

## Packages
using LinearAlgebra, Statistics, Printf, Dates
using StaticArrays, ForwardDiff, DiffResults, LBFGSB, DelimitedFiles
import LowLevelParticleFilters as LLPF
import Plots

## Files (the order matters: each file uses the ones above it)
include("greybox/parameters.jl")        # Par, ParSet
include("greybox/segments.jl")          # in_windows, segments
include("greybox/cdekf.jl")             # SDEModel, Segment, ekf
include("greybox/llpf.jl")              # llpf (UKF, iterated EKF)
include("greybox/forecast.jl")          # simulate_mean, forecast_errors
include("greybox/fit.jl")               # Problem, nll, fit
include("greybox/identifiability.jl")   # identifiability
include("greybox/residuals.jl")         # Residuals, prediction_residuals, autocorrelation, …
include("greybox/trajectories.jl")      # Trajectory, filtered_trajectory, forecast_trajectory
include("greybox/plots.jl")             # plot_residuals, plot_forecast_errors, plot_trajectory, …

end
