# Plots for checking a model by eye: the one-step prediction residuals (time series, histogram, normal Q-Q
# plot, autocorrelation, cumulative periodogram), the one-step predictions against the data, and the
# multi-step forecast errors by lead time, and trajectories (filtered states, outputs, inputs, forecasts) against
# time. Every function returns a Plots.jl plot; save it with
# `Plots.savefig(p, "file.png")` (the script needs `import Plots`).
#
# What a correct model looks like: residuals without trend or bursts, a histogram on the N(0, 1) density,
# Q-Q points on the line y = x, autocorrelations inside the dashed band, a cumulative periodogram inside
# its dashed band (a curve above the diagonal at low frequencies = slow, correlated errors).
#
# Sections: 1. helpers   2. one panel per function   3. all panels of all outputs   4. forecast errors by lead
#           5. trajectories

export plot_residual_series, plot_prediction, plot_histogram, plot_qq, plot_acf, plot_cpgram, plot_residuals,
       plot_forecast_errors, plot_trajectory


## 1. Helpers
"Style of the reference lines (95 % limits, lines that a correct model follows)."
const REFERENCE = (color = :gray45, linestyle = :dash, linewidth = 1, label = "")

"Style of the zero line."
const ZERO_LINE = (color = :gray45, linewidth = 1, label = "")

"Fonts and margins of a figure with several panels (room for the axis labels between panels)."
const FIGURE = (titlefontsize = 9, guidefontsize = 8, tickfontsize = 7, legendfontsize = 7,
                left_margin = 5 * Plots.mm, bottom_margin = 5 * Plots.mm)

"""
    time_axis(time) -> (x, attributes)
    time_axis(r::Residuals) = time_axis(r.time)

x values of the sample times and the attributes of a time axis. `DateTime`s are placed at their millisecond
count `Dates.value(t)`, with ticks at round times: a spacing of 1, 3, 6, 12, 24, 48 h or 1, 2, 4 weeks,
the first that gives at most 7 ticks, labelled `dd/mm HH:MM` (`dd/mm` from 24 h on). Other times are used as they are.
"""
function time_axis(time::AbstractVector)
    if !(eltype(time) <: DateTime) || isempty(time)
        return time, NamedTuple()
    end
    x       = Float64.(Dates.value.(time))          # milliseconds
    t_first = minimum(time)
    t_last  = maximum(time)
    span_h  = Dates.value(t_last - t_first) / 3.6e6

    # Tick spacing and ticks
    spacings_h = (1, 3, 6, 12, 24, 48, 168, 336, 672)
    i          = findfirst(h -> span_h / h <= 7, spacings_h)
    spacing    = Hour(spacings_h[i === nothing ? end : i])
    ticks      = collect(ceil(t_first, spacing):spacing:t_last)
    format     = spacing >= Hour(24) ? "dd/mm" : "dd/mm HH:MM"
    labels     = [Dates.format(t, format) for t in ticks]
    return x, (xticks = (Float64.(Dates.value.(ticks)), labels),)
end
time_axis(r::Residuals) = time_axis(r.time)

"""
    segment_breaks(r, x, v) -> (x, y)

x values `x` and values `v` (one column of `r`) with a `NaN` value inserted at each change of segment, so
that a line does not join the end of one segment to the start of the next.
"""
function segment_breaks(r::Residuals, x, v)
    x_out = eltype(x)[]
    y_out = Float64[]
    for k in eachindex(v)
        if k > 1 && r.segment[k] != r.segment[k-1]
            push!(x_out, x[k])
            push!(y_out, NaN)                       # the break
        end
        push!(x_out, x[k])
        push!(y_out, v[k])
    end
    return x_out, y_out
end


## 2. One panel per function
"""
    plot_residual_series(r, o) -> Plot

Standardized residuals of output `o` (number or name) against time, with the line 0 and the 95 % limits
±1.96 of N(0, 1).
"""
function plot_residual_series(r::Residuals, o)
    col     = output_index(r, o)
    limit   = normal_quantile(0.975)
    x, axis = time_axis(r)
    p = Plots.scatter(x, r.z[:, col]; markersize = 1.5, markerstrokewidth = 0, label = "",
                      title = "$(r.names[col]): standardized residuals", ylabel = "z", axis...)
    Plots.hline!(p, [0.0]; ZERO_LINE...)
    Plots.hline!(p, [-limit, limit]; REFERENCE...)
    return p
end

"""
    plot_prediction(r, o) -> Plot

Observations of output `o` (points) and the one-step predictions ŷ_{k|k−1} (line) against time.
"""
function plot_prediction(r::Residuals, o)
    col     = output_index(r, o)
    x, axis = time_axis(r)
    x_line, ŷ = segment_breaks(r, x, r.prediction[:, col])
    p = Plots.scatter(x, r.y[:, col]; markersize = 1.5, markerstrokewidth = 0, label = "observed",
                      title = "$(r.names[col]): one-step prediction", axis...)
    Plots.plot!(p, x_line, ŷ; linewidth = 1, label = "prediction")
    return p
end

"""
    plot_histogram(r, o; bins = 60) -> Plot

Histogram of the standardized residuals of output `o` (as a density) with the N(0, 1) density.
"""
function plot_histogram(r::Residuals, o; bins = 60)
    col  = output_index(r, o)
    z    = filter(!isnan, r.z[:, col])
    p = Plots.histogram(z; normalize = :pdf, bins = bins, linewidth = 0, label = "",
                        title = "$(r.names[col]): histogram", xlabel = "z", ylabel = "density")
    grid = range(-4, 4; length = 201)
    Plots.plot!(p, grid, normal_density.(grid); color = :black, linewidth = 1.5, label = "N(0, 1)")
    return p
end

"""
    plot_qq(r, o) -> Plot

Normal Q-Q plot of the standardized residuals of output `o` (`normal_quantiles`), with the line y = x
on which a correct model's points lie.
"""
function plot_qq(r::Residuals, o)
    col = output_index(r, o)
    q   = normal_quantiles(r, col)
    p = Plots.scatter(q.theoretical, q.sample; markersize = 2, markerstrokewidth = 0, label = "",
                      title = "$(r.names[col]): normal Q-Q", xlabel = "N(0, 1) quantile", ylabel = "residual quantile")
    reach = maximum(abs, q.theoretical)             # the line over the range of the theoretical quantiles
    Plots.plot!(p, [-reach, reach], [-reach, reach]; REFERENCE...)
    return p
end

"""
    plot_acf(r, o; max_lag = 48) -> Plot

Autocorrelation of the standardized residuals of output `o` at lags 1 … `max_lag` samples (axis in
hours; lag 0, always 1, is not drawn), with the 95 % limits ±Φ⁻¹(0.975)/√n of white noise (`autocorrelation`).
"""
function plot_acf(r::Residuals, o; max_lag = 48)
    col   = output_index(r, o)
    a     = autocorrelation(r, col; max_lag)
    lag_h = a.lag[2:end] .* r.dt                    # lags 1 … max_lag, in hours
    p = Plots.plot(lag_h, a.acf[2:end]; seriestype = :sticks, linewidth = 2, label = "",
                   title = "$(r.names[col]): autocorrelation", xlabel = "lag [h]", ylabel = "acf")
    Plots.hline!(p, [0.0]; ZERO_LINE...)
    Plots.hline!(p, [-a.band, a.band]; REFERENCE...)
    return p
end

"""
    plot_cpgram(r, o; taper = 0.1) -> Plot

Cumulative periodogram of the standardized residuals of output `o` on its longest stretch without a gap
(`cumulative_periodogram`, as R's `cpgram`), with the diagonal of white noise and its 95 %
Kolmogorov–Smirnov band. The title gives the length n of the stretch.
"""
function plot_cpgram(r::Residuals, o; taper = 0.1)
    col     = output_index(r, o)
    c       = cumulative_periodogram(r, col; taper)
    nyquist = 1 / (2 * r.dt)                        # highest frequency [1/h]
    p = Plots.plot(c.frequency, c.cumulative; seriestype = :steppost, linewidth = 1.5, label = "",
                   xlims = (0, nyquist), ylims = (0, 1),
                   title = "$(r.names[col]): cumulative periodogram (n $(c.n))", xlabel = "frequency [1/h]", ylabel = "share")
    Plots.plot!(p, [0, nyquist], [0, 1]; ZERO_LINE...)                                 # white noise
    Plots.plot!(p, [0, nyquist * (1 - c.critical)], [c.critical, 1]; REFERENCE...)       # upper limit
    Plots.plot!(p, [nyquist * c.critical, nyquist], [0, 1 - c.critical]; REFERENCE...)   # lower limit
    return p
end


## 3. All panels of all outputs
"The panel `kind` of output `o`."
function residual_panel(kind, r::Residuals, o; max_lag)
    if kind === :series
        return plot_residual_series(r, o)
    elseif kind === :prediction
        return plot_prediction(r, o)
    elseif kind === :histogram
        return plot_histogram(r, o)
    elseif kind === :qq
        return plot_qq(r, o)
    elseif kind === :acf
        return plot_acf(r, o; max_lag)
    elseif kind === :cpgram
        return plot_cpgram(r, o)
    else
        error("unknown panel $kind; the panels are :series, :prediction, :histogram, :qq, :acf, :cpgram")
    end
end

"""
    plot_residuals(r; outputs = r.names, panels = (:series, :histogram, :qq, :acf, :cpgram), max_lag = 48,
                   size = nothing) -> Plot

One row per output, one column per panel (`:series`, `:prediction`, `:histogram`, `:qq`, `:acf`,
`:cpgram`; see `plot_residual_series` … `plot_cpgram`).

# Example
```julia
segs = tank_segments(model, d, fit_segs)                 # data segments of the fit windows
r = prediction_residuals(tank_sde(model), parvalues(ps), segs; filter = :ukf, hmax = Karno.DT / 20, burn = 72,
                         names = OUTPUTS, time = d.time)
Plots.savefig(plot_residuals(r), "residuals.png")
Plots.savefig(plot_residuals(select_windows(r, [("2026-10-20", "2026-10-21")]); panels = (:prediction, :series)), "day.png")
```
"""
function plot_residuals(r::Residuals; outputs = r.names, panels = (:series, :histogram, :qq, :acf, :cpgram),
                        max_lag = 48, size = nothing)
    plots = []
    for o in outputs                                # row by row: output, then its panels
        for kind in panels
            push!(plots, residual_panel(kind, r, o; max_lag))
        end
    end
    n_rows = length(outputs)
    n_cols = length(panels)
    figure_size = size === nothing ? (360 * n_cols, 290 * n_rows) : size
    return Plots.plot(plots...; layout = (n_rows, n_cols), size = figure_size, FIGURE...)
end


## 4. Forecast errors by lead
"""
    plot_forecast_errors(E, sel = axes(E, 1); dt, names = nothing, min_n = 24) -> Plot

RMS (left) and mean (right) of the multi-step forecast errors `E` (forecast − observation, from
`forecast_errors`) of the starts `sel`, at each lead, one line per output. `dt`: sample interval [h]
(lead axis in hours). Each lead on its own (unlike `rms_by_lead`, which pools an hour); a lead with
fewer than `min_n` values is left out.
"""
function plot_forecast_errors(E, sel = axes(E, 1); dt, names = nothing, min_n = 24)
    n_leads = size(E, 2)
    n_out   = size(E, 3)
    output_names = names === nothing ? ["y$o" for o in 1:n_out] : [String(n) for n in names]

    # RMS and mean error at each lead
    rms  = fill(NaN, n_leads, n_out)
    bias = fill(NaN, n_leads, n_out)
    for o in 1:n_out
        for L in 1:n_leads
            v = filter(!isnan, E[sel, L, o])
            if length(v) >= min_n
                rms[L, o]  = sqrt(mean(abs2, v))
                bias[L, o] = mean(v)
            end
        end
    end

    lead_h = collect(1:n_leads) .* dt
    labels = permutedims(output_names)              # one label per line (a row, as Plots wants)
    p_rms  = Plots.plot(lead_h, rms; label = labels, linewidth = 1.5, title = "RMS of the forecast error",
                        xlabel = "lead [h]", ylabel = "RMS")
    p_bias = Plots.plot(lead_h, bias; label = labels, linewidth = 1.5, title = "mean forecast error (forecast − observed)",
                        xlabel = "lead [h]", ylabel = "mean")
    Plots.hline!(p_bias, [0.0]; ZERO_LINE...)
    return Plots.plot(p_rms, p_bias; layout = (1, 2), size = (1000, 380), FIGURE...)
end


## 5. Trajectories
"Line styles of the forecasts, in the order they are given."
const FORECAST_STYLES = (:dash, :dashdot, :dot, :dashdotdot)

"x values of sample times: milliseconds for `DateTime`s (as `time_axis`), else the times themselves."
time_values(time) = eltype(time) <: DateTime ? Float64.(Dates.value.(time)) : time

"""
    window_rows(time, window) -> BitVector

The samples with from ≤ time < to, for `window = (from, to)` (strings "yyyy-mm-dd" or "yyyy-mm-dd HH:MM",
`DateTime`s, or numbers); every sample for `window = nothing`.
"""
function window_rows(time, window)
    if window === nothing
        return trues(length(time))
    end
    bound(b) = b isa Union{AbstractString,DateTime} ? parse_datetime(b) : b
    from     = bound(window[1])
    to       = bound(window[2])
    return BitVector([from <= t < to for t in time])
end

"The runs of consecutive rows of one segment: `segment = [1, 1, 2, 2, 2]` gives `[1:2, 3:5]`."
function segment_runs(segment)
    runs  = UnitRange{Int}[]
    start = 1
    for k in 2:length(segment)+1
        if k > length(segment) || segment[k] != segment[k-1]
            push!(runs, start:k-1)
            start = k
        end
    end
    return runs
end

"""
    trajectory_series(tr, name, data) -> (kind, column, values)

The values of `name` at the rows of `tr`, looked up in this order: a state (`kind = :state`, `column` of `x`), an
output (`:output`, its observations; `column` of `y` and `h`), an input (`:input`, `column` of `u`), a column of
`data` read at `tr.row` (`:data`, `column = 0`).
"""
function trajectory_series(tr::Trajectory, name, data)
    s = String(name)
    for (kind, names, values) in ((:state, tr.state_names, tr.x), (:output, tr.output_names, tr.y), (:input, tr.input_names, tr.u))
        i = findfirst(==(s), names)
        if i !== nothing
            return kind, i, values[:, i]
        end
    end
    if data !== nothing && hasproperty(data, Symbol(s))
        return :data, 0, Float64.(getproperty(data, Symbol(s))[tr.row])
    end
    error("plot_trajectory: nothing named $s. States: $(join(tr.state_names, ", ")). Outputs: $(join(tr.output_names, ", ")). ",
          "Inputs: $(join(tr.input_names, ", "))", data === nothing ? " (pass `data` for other columns)." : ".")
end

"""
    plot_trajectory(tr, panels; window = nothing, forecasts = [], data = nothing, bands = true,
                    model_outputs = false, titles = nothing, size = nothing) -> Plot

One panel per entry of `panels`, stacked on one time axis. An entry is a name, or a vector of names drawn
together in one panel. A name is a state, an output (its observations), an input of `tr`, or a column of `data`
(e.g. the data frame `d`, read at `tr.row`). Each name keeps its colour in every panel; segments are not joined.

- `window`: `(from, to)`, the samples with from ≤ time < to (strings as in `in_windows`, or `DateTime`s); default all
- `forecasts`: results of `forecast_trajectory`, each alone or as `fc => "label"`. Their states and outputs (the
  forecast outputs h) are drawn in the colour of the name: dashed, then dash-dot, dotted, … for the next ones,
  with a dotted vertical line at each origin
- `bands`: ±2 sd around the states, where `tr.sd` has them (filtered with the CD-EKF)
- `model_outputs`: also draw, dotted, the model outputs h of the filtered states next to the observations
- `titles`: one title per panel (default: the names); `size`: figure size in pixels

# Example
```julia
tr = tank_trajectory(model, parvalues(ps), d, fit_segs; filter = :cdekf)        # filtered states
plot_trajectory(tr, [[:T_top, :Th1, :C1], [:T_bot, :Tb, :C3], :x, [:flow_A, :V_dist]];
                window = ("2026-10-20", "2026-10-22"), data = d)
```
"""
function plot_trajectory(tr::Trajectory, panels; window = nothing, forecasts = [], data = nothing, bands = true,
                         model_outputs = false, titles = nothing, size = nothing)
    # -- Samples in the window, time axis, runs of one segment --
    rows = findall(window_rows(tr.time, window))
    if isempty(rows)
        error("plot_trajectory: no sample in the window $window")
    end
    x, axis = time_axis(tr.time[rows])
    runs    = segment_runs(tr.segment[rows])                # positions in `rows`

    # -- Panels as lists of names; one colour per name, in the order of first appearance --
    panel_names = [n isa AbstractVector ? [String(v) for v in n] : [String(n)] for n in panels]
    colours     = Dict{String,Any}()
    for name in vcat(panel_names...)
        if !haskey(colours, name)
            colours[name] = Plots.palette(:tab10)[mod1(length(colours) + 1, 10)]
        end
    end

    # -- Forecasts as (trajectory, label) --
    labelled = [fc isa Pair ? fc : fc => "forecast $f" for (f, fc) in enumerate(forecasts)]

    plots = []
    for (j, names) in enumerate(panel_names)
        title = titles === nothing ? join(names, ", ") : titles[j]
        p     = Plots.plot(; title = title, legend = :outertop, axis...)   # legend above the panel: all panels keep one width
        n_labels = 0                                                        # legend entries of the panel
        for name in names
            kind, col, values = trajectory_series(tr, name, data)
            colour = colours[name]
            v      = values[rows]

            # Band ± 2 sd (states filtered by the CD-EKF)
            if kind === :state && bands && !all(isnan, tr.sd[rows, col])
                sd = tr.sd[rows, col]
                for run in runs
                    Plots.plot!(p, x[run], v[run]; ribbon = 2 .* sd[run], fillalpha = 0.15, linewidth = 0, color = colour, label = "")
                end
            end

            # The series, one line per segment
            for (q, run) in enumerate(runs)
                Plots.plot!(p, x[run], v[run]; color = colour, linewidth = 1.2, label = q == 1 ? name : "")
            end
            n_labels += 1

            # The model outputs of the filtered states
            if kind === :output && model_outputs
                hv = tr.h[rows, col]
                for (q, run) in enumerate(runs)
                    Plots.plot!(p, x[run], hv[run]; color = colour, linewidth = 1, linestyle = :dot, label = q == 1 ? "$name model" : "")
                end
                n_labels += 1
            end

            # The forecasts of a state or an output (the forecast outputs h)
            if kind === :state || kind === :output
                for (f, (fc, label)) in enumerate(labelled)
                    fc_col  = findfirst(==(name), kind === :state ? fc.state_names : fc.output_names)
                    fc_rows = findall(window_rows(fc.time, window))
                    if fc_col === nothing || isempty(fc_rows)
                        continue
                    end
                    fv = kind === :state ? fc.x[fc_rows, fc_col] : fc.h[fc_rows, fc_col]
                    Plots.plot!(p, time_values(fc.time[fc_rows]), fv; color = colour, linewidth = 1.8,
                                linestyle = FORECAST_STYLES[mod1(f, length(FORECAST_STYLES))], label = "$name, $label")
                    n_labels += 1
                end
            end
        end

        Plots.plot!(p; legend_column = min(n_labels, 4))                    # at most 4 entries per legend row

        # The forecast origins
        for (fc, _) in labelled
            if window_rows(fc.time[1:1], window)[1]
                Plots.vline!(p, time_values(fc.time[1:1]); color = :gray45, linestyle = :dot, linewidth = 1, label = "")
            end
        end
        push!(plots, p)
    end
    figure_size = size === nothing ? (1100, 240 * length(plots) + 40) : size
    return Plots.plot(plots...; layout = (length(plots), 1), link = :x, size = figure_size, FIGURE...)
end
