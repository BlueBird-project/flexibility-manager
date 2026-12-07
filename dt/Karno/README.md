# Karno grey-box models (Julia)

Grey-box model of the Karno buffer tank TK6.01: stochastic differential equations fitted by maximum likelihood
with a Kalman filter (CD-EKF as ctsmTMB, or UKF / iterated EKF from LowLevelParticleFilters.jl).

- `src/GreyBox.jl`: generic parts (parameters, segments, filters, fit, identifiability, forecasts, residuals, trajectories, plots)
- `src/Karno.jl`: what the dt trains (data loading, tank model, test-set scores, heat-pump laws and their fits) and the
  digital twin file for the controller (`write_digital_twin_file`)
- `../../FlexOPTi/src/pilots/karno/`: the controller, FlexOPTi's pilot Karno (not in this folder); it runs from the digital
  twin file alone: its own plant model (`model/`, module `KarnoPlantModel`: a copy of the tank model and heat-pump laws
  of `Karno`, and the PLC relay and closed loop, which only the controller has) and the
  MPC (`mpc/`, module `KarnoMPC`: switching-time multiple shooting with Ipopt, receding horizon), see section 6
- `src/flexopti_stand_in.jl`: FlexOPTi's types, generic functions and the Karno pilot read from FlexOPTi's source, to run
  the pilot in this environment (the tests of the controller below)
- `scripts/write_digital_twin.jl`: writes `results/digital_twin_karno.json`, the trained model for the controller
- `scripts/mpc_closed_loop.jl`: closed-loop test of the MPC on the logged data against the PLC's own operation
- `scripts/pilot_karno_one_step.jl`: one step of the pilot from its input files, against the closed loop
- `scripts/fit_tank.jl`: fit, identifiability and scores, in `##` blocks
- `scripts/tank_parameters.jl`: the parameter table (value, bounds, fixed or fitted)
- `scripts/test_greybox.jl`: tests of the filters and the fit against exact results
- `notebooks/tank_explorer.jl`: interactive explorer (Pluto): period, states, parameters, forecasts (section 5)
- `data/`: the parquet from BigQuery and the model document; `results/`: the fitted parameters of e_jet
  (`HYW3u_ej_pars.csv`) and of the heat pumps (`HP_pars.csv`), and the digital twin file

Units: m³, h, kW, °C. Times are UTC. Samples every 5 min.

## Setup

From the `dt/` folder, once:

```
julia --project=. -e 'import Pkg; Pkg.instantiate()'
julia --project=. scripts/test_greybox.jl        # should print differences of ~1e-10
```

## 1. Fit a model

```
RUN=HYW3u_ej N_COLD=3 FILTER=ukf CONSERVING=true START=HYW3u_ej_pars.csv nice julia -t 3 --project=. scripts/fit_tank.jl > results/HYW3u_ej.log
```

| variable | meaning | default |
|---|---|---|
| `RUN` | name of the run; results go to `results/RUN_pars.csv`, `RUN_scores.csv` | `HYW1` |
| `N_HOT`, `N_COLD` | layers above / below the front | 1, 1 |
| `FILTER` | `cdekf`, `ukf` or `iekf` | `cdekf` |
| `START` | parameter CSV in `results/` to start from (`""` = the table) | `""` |
| `CONSERVING` | `true`: the heat-conserving model e_jet (see below) | `false` |

The script runs: data (block 2), selection of fit and test windows (3), parameters (4), likelihood (5), fit (6),
identifiability (7), forecast scores on the test sets (8). Which parameters are fitted is set in
`scripts/tank_parameters.jl`, or in block 4 with `set_fit(ps, :name; fit = true)`.

To use an earlier fit without refitting, run blocks 0–5 with `START=HYW3u_ej_pars.csv` and use `ps` as the estimate.

### The two tank models

- `TankModel(n_cold = 3)`: HYW, the original front model. Fits TT6.01 best, but loses heat inside the tank at
  the top port and at the band bottom: not used for control (its fits are kept in the study folder only).
- `TankModel(n_cold = 3, conserving = true)`: e_jet, the heat-conserving model. Band flows follow the volume
  balance of every layer, one jet ratio `eps_j` replaces `beta` and `g1H`, and the tank loss rate `k` is
  fitted (`fit_tank.jl` does `set_fit(ps, :k)`). Estimate: `results/HYW3u_ej_pars.csv` (UKF NLL 978.7).
  The equations are in the docstring of `TankModel` (`?TankModel`).

In VS Code, run the blocks one by one (Alt+Enter on a `##` cell).

## 2. Residual plots

After blocks 0–6 (or 0–5 with `START`), in the same session:

```julia
import Plots
est = ps_hat                                     # or ps, loaded with START
segs = tank_segments(model, d, fit_segs)                 # data segments of the fit windows
r = prediction_residuals(tank_sde(model), parvalues(est), segs; filter = FILTER, hmax = Karno.DT / 20,
                         burn = 72, names = OUTPUTS, time = d.time)
r                                                # table: n, mean and sd of z, share |z| > 1.96, acf(1)
plot_residuals(r)                                # per output: residuals, histogram, Q-Q, autocorrelation, cumulative periodogram
plot_residuals(select_windows(r, [("2026-10-20", "2026-10-21")]); panels = (:prediction, :series))   # one day
Plots.savefig(plot_residuals(r), joinpath(RESULTS, "$(RUN)_residuals.png"))
```

Single panels: `plot_residual_series`, `plot_prediction`, `plot_histogram`, `plot_qq`, `plot_acf`, `plot_cpgram`.
The numbers behind them: `autocorrelation`, `normal_quantiles`, `cumulative_periodogram` (the same as R's
`acf`, `qqnorm`, `cpgram`). Without a display (e.g. over ssh), set `ENV["GKSwstype"] = "100"` before plotting.

For a correct model the standardized residuals are N(0, 1) and white: points on the Q-Q line, autocorrelations
inside the dashed band, the cumulative periodogram inside its band.

## 3. States over time (plot_trajectory)

The filtered states, the measurements and the inputs on one time axis. You choose which variables share a panel,
the time window, and optional forecasts with other parameters. Same session as above (`model`, `est`, `d`, `fit_segs`):

```julia
import Plots
p  = parvalues(est)
tr = tank_trajectory(model, p, d, fit_segs; filter = :cdekf)    # filtered states; :cdekf also gives ±2 sd bands (:ukf as fitted, no bands)

# One panel per entry; an entry is one name or a vector of names drawn together
plot_trajectory(tr, [[:T_top, :Th1, :C1], [:T_bot, :Tb, :C3], :x, [:flow_A, :flow_G, :V_dist]];
                window = ("2026-10-20", "2026-10-22"), data = d)

# Open-loop forecasts from the filtered state at t0, with the fitted and with changed parameters
t0  = DateTime(2026, 10, 20, 18)
fc1 = forecast_trajectory(tank_sde(model), p, tr, t0; horizon = 24, hmax = Karno.DT / 20)
fc2 = forecast_trajectory(tank_sde(model), merge(p, (eps_j = 4.0,)), tr, t0; horizon = 24, hmax = Karno.DT / 20)
pl  = plot_trajectory(tr, [[:T_top, :Th1], [:T_bot, :Tb], :x]; window = ("2026-10-20 12:00", "2026-10-21 18:00"),
                      forecasts = [fc1 => "fitted", fc2 => "eps_j = 4"])
Plots.savefig(pl, joinpath(RESULTS, "$(RUN)_states.png"))
```

**Names:**
- States: `state_names(model)`, i.e. x, Th1, C1 … C3, Tb, T1, T4, Tm, lw.
- Outputs: the measurements T_top, T_bot, T_ret.
- Inputs: H, T_sup, q, T_r, V_dist, sig, flow_A.
- With `data = d`, any column of the data frame, e.g. flow_G or T_air.

**Line styles:**
- Measurements and filtered states are solid. With `model_outputs = true`, the model's T_top, T_bot and T_ret of the filtered states are added, dotted.
- Forecasts are drawn in the colour of their variable, dashed, then dash-dot for the next one. A dotted vertical line marks each forecast origin.

**Other uses:**
- Any period: `tank_trajectory(model, p, d, segments(usable .& in_windows(d.time, [("2026-10-25", "2026-10-28")])))`.
- The numbers are in the `Trajectory`: `tr.x`, `tr.sd`, `tr.y`, `tr.h` and `tr.u`, with rows matching `tr.time`.

## 4. Forecasts

One open-loop forecast, 24 h from a filtered state, driven by the measured inputs:

```julia
p    = parvalues(est)
sde  = tank_sde(model)
segs = tank_segments(model, d, fit_segs)
s    = segs[1]
r    = llpf(sde, p, s; filter = :ukf, hmax = Karno.DT / 20, store = true)      # or ekf(...) for cdekf
k0   = 100                                                                   # start: sample 100 of the segment
k1   = min(k0 + 288, length(s))                                              # 288 samples = 24 h
xs   = simulate_mean(sde, p, s.t[k0:k1], s.u[k0:k1], r.x_post[k0]; hmax = Karno.DT / 20)
T_top = [sde.h(x, p)[1] for x in xs]                                         # outputs: T_top, T_bot, T_ret
```

Many forecasts and their errors (forecast − observation) by lead time:

```julia
starts = [i for s in segs for i in s.idx[73:end] if minute(d.time[i]) == 0]  # every full hour after the 6 h burn-in
E = forecast_errors(sde, p, segs, starts; K = 288, hmax = Karno.DT / 20, filter = :ukf, min_steps = 12)
plot_forecast_errors(E; dt = Karno.DT, names = OUTPUTS)                       # RMS and mean error by lead
rms_by_lead(E, axes(E, 1); leads = [12, 72, 288])                             # RMS over the hour ending at 1, 6, 24 h
```

`score_sets` (block 8 of `fit_tank.jl`) gives the same per test set.

## 5. Interactive explorer (Pluto notebook)

`notebooks/tank_explorer.jl`: measured data, filtered states and open-loop forecasts in the browser, with parameters
you can change. From the `dt/` folder:

```
julia --project=notebooks -e 'import Pluto; Pluto.run(notebook = "notebooks/tank_explorer.jl")'
```

The first run compiles for a minute or two. After that, a change refilters and reforecasts in about a second.
- **Model and filter:** e_jet (`HYW3u_ej_pars.csv`). The filter is the UKF as fitted, or the CD-EKF, which also draws ±2 sd bands of the states.
- **Period:** the fit, test or excluded windows of `fit_tank.jl` (read from the script), or a custom start and length. The day before the period is filtered too, as warm-up.
- **Parameters:** a slider multiplies one parameter by 0.1–10. The text box sets values (`eps_j = 6; V_b = 0.3`). The table under the plot lists every change with its fitted value and bounds, and flags values outside the bounds.
- **Forecast:**
  - A slider picks the origin, and you choose the horizon, 1–24 h. The forecast is drawn for the fitted parameters (dotted) and the changed ones (dashed), both from the same filtered state. Tick the box to refilter with the changed parameters.
  - Optionally, forecasts from every full hour are drawn at a fixed lead, as on the forecast pages.
  - RMS errors against the measurements are listed under the plot.
- **Panels:** outputs, any of the states (temperatures; front position x with the two port levels; front thickness w = exp(lw)) and the inputs. Grey shading marks samples that are not filtered.

The notebook shows only controls, figure and results; its code is in `notebooks/TankExplorer.jl`, which only calls the functions in `src/`, so the numbers are those of `fit_tank.jl` (same filters, RK4 steps, inputs
held over each interval). To add a model, add a line to `MODEL_LIST` in `TankExplorer.jl`. `notebooks/Project.toml` holds Pluto,
PlutoUI and PlutoPlotly. The notebook activates the dt project and stacks this environment on top, so the dt `Project.toml` is
unchanged. The charts load plotly.js from the internet.

## 6. The MPC (KarnoMPC)

The PLC stays as programmed: every write period (15 min) the controller writes SP_stock and SP_PAC, and the PLC's relay
and the Hoval loop do the rest. One step (`mpc_step!`):

1. **The PLC's own operation.** The twin, run over the 24-h horizon with the PLC's own setpoints, gives its charges.
2. **The plan.** For every number of charges from the PLC's count to that count + 8, the switching-time NLP is solved with
   Ipopt. Its decisions are the start time, stop time and SP_PAC of each charge, and the PLC's relay rules are its
   constraints. The plan with the lowest score is kept:

   score = electricity cost − value of the heat left at the end + `start_cost` × starts

3. **The setpoints.** The whole-°C SP_stock and SP_PAC whose relay, simulated over the write period, reproduces the plan's
   switches in it.

The model is e_jet, read from the digital twin file (`results/digital_twin_karno.json`, written by
`scripts/write_digital_twin.jl` from `HYW3u_ej_pars.csv` and `HP_pars.csv`). The file names the equations, gives their
parameters and carries a check: a 24-h open-loop run of the tank and the COP laws on a grid of conditions; the pilot
computes them again with its copy of the equations and refuses the file if they differ. The tuning is in `MPCSettings`
(`?MPCSettings`): horizon, write period, counts swept, start cost (0 by default), the Ipopt iteration cap per solve and
the time budget of a step.

```julia
mpc = MPC(KP.Plant(model, pt, ph); settings = MPCSettings(start_cost = 0.0))   # KP: the pilot's KarnoPlantModel
fc  = Forecast(q = …, T_r = …, V_dist = …, T_air = …, T_src = …, price = …, geo = …, avail_A = …, avail_G = …,
               SP_stock = …, SP_PAC = …)                     # 15-min blocks, at least the horizon
out = mpc_step!(mpc, st, fc, PLCParameters(SP_sup, off1, off2))   # st: the filtered PlantState
out.SP_stock, out.SP_PAC                                     # to write now; out.plan: the plan from now
```

Closed-loop test on the logged data, with perfect forecasts and synthetic prices. The plant is the pilot's closed loop
(built from the digital twin file), compared with the logged setpoints on the same plant. One step takes about 1 min on 3 threads, so 24 h take about 1.5–2 h.

```
MPC_ORIGIN=2026-10-28T00:00 MPC_START_COST=0 nice julia -t 3 --project=. scripts/mpc_closed_loop.jl > results/mpc_closed_loop_1028_0000.log
```

It writes `results/mpc_closed_loop_<origin>_steps.csv` (one row per step) and `…_runs.csv` (every solve of the sweep).

## Notes

- The ODE solver is RK4 with 20 sub-steps per 5-min sample (`hmax = Karno.DT / 20`), input held over each interval.
- UKF likelihoods of models with different numbers of states are not directly comparable (the sigma-point spread
  grows with the number of states); compare such models on forecast scores or with the CD-EKF.
- Other study variants of the tank (e, the lagged jet, the sensor lags) live outside this folder, in
  `~/karno_layered_search/julia_check/startfix/`; e_jet there is the variant `c2j`, equal to `conserving = true` here.
