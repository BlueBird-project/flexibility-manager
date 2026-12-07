# One-step prediction residuals of a model on data segments, and the statistics to check them: the
# autocorrelation, the normal quantiles and the cumulative periodogram of the standardized residuals.
#
# At every sample the filter gives the innovation e_k = y_k − ŷ_{k|k−1} (observation minus one-step
# prediction) and its covariance S_k. For a correct model the standardized residuals
#     z_k = e_k / √S_k,ii        (each output on its own)
# are N(0, 1) and independent in time: no trend, a straight Q-Q line, autocorrelations inside ±1.96/√n,
# and a cumulative periodogram inside its Kolmogorov–Smirnov band. The statistics are computed as in R
# (acf with na.action = na.pass, qqnorm, cpgram, qnorm), so they can be checked there.
#
# Sections: 1. the residuals   2. the standard normal distribution   3. autocorrelation
#           4. normal quantiles   5. cumulative periodogram   6. summary

export Residuals, prediction_residuals, select_windows, autocorrelation, normal_quantiles, cumulative_periodogram,
       normal_quantile, normal_density


## 1. The residuals
"""
    Residuals

One-step prediction residuals of a model over data segments (made by `prediction_residuals`). Rows are
samples, segment after segment; columns are outputs.

- `names`: output names
- `time`: time of each sample (from the `time` given to `prediction_residuals`, else its position in the data set)
- `segment`: number of the segment of each sample (1, 2, …); the samples of one segment are consecutive rows
- `dt`: sample interval [h]
- `filter`: the filter that gave the residuals
- `y`: observations;  `prediction`: one-step predictions ŷ_{k|k−1} = y − e
- `e`: innovations;  `sd`: their standard deviations √S_ii;  `z = e / sd`: standardized residuals

`NaN` marks a missing observation, in `y`, `prediction`, `e`, `sd` and `z` alike.
"""
struct Residuals{TT}
    names::Vector{String}
    time::Vector{TT}
    segment::Vector{Int}
    dt::Float64
    filter::Symbol
    y::Matrix{Float64}
    prediction::Matrix{Float64}
    e::Matrix{Float64}
    sd::Matrix{Float64}
    z::Matrix{Float64}
end

"Column of output `o` (its number, or its name) in a `Residuals`."
output_index(r::Residuals, o::Integer) = o
function output_index(r::Residuals, o::Union{AbstractString,Symbol})
    i = findfirst(==(String(o)), r.names)
    if i === nothing
        error("no output $o; the outputs are $(join(r.names, ", "))")
    end
    return i
end

"""
    prediction_residuals(m, p, segs; filter = :cdekf, hmax, inputs = :hold, burn = 0, names = nothing,
                         time = nothing) -> Residuals

Filter every segment and collect the one-step prediction residuals of its samples after the first `burn`
(the samples the likelihood of a `Problem` with the same `burn` uses).

- `filter`: `:cdekf` (`ekf`), `:ukf` or `:iekf` (`llpf`); `inputs` is used by `:cdekf` only (the others hold the input)
- `names`: output names (default "y1", "y2", …)
- `time`: a vector over the full data set (e.g. `d.time`), read at the segments' `idx`; default: the positions `idx`

A segment on which the filter breaks down is left out, with a message.

# Example
```julia
segs = tank_segments(model, d, fit_segs)                 # data segments of the fit windows
r = prediction_residuals(tank_sde(model), parvalues(ps), segs; filter = :ukf, hmax = Karno.DT / 20, burn = 72,
                         names = OUTPUTS, time = d.time)
```
"""
function prediction_residuals(m::SDEModel, p, segs::Vector{<:Segment{NX,NU,NY}}; filter = :cdekf, hmax,
                              inputs = :hold, burn = 0, names = nothing, time = nothing) where {NX,NU,NY}
    output_names = names === nothing ? ["y$i" for i in 1:NY] : [String(n) for n in names]
    if length(output_names) != NY
        error("prediction_residuals: $(length(output_names)) names for $NY outputs")
    end

    # -- Rows, segment by segment --
    times   = []                                    # time of each row
    segment = Int[]                                 # segment of each row
    y       = SVector{NY,Float64}[]                 # observation
    e       = SVector{NY,Float64}[]                 # innovation
    sd      = SVector{NY,Float64}[]                 # its standard deviation
    for (i, s) in enumerate(segs)
        if filter === :cdekf
            r = ekf(m, p, s; hmax, inputs, store = true)
        else
            r = llpf(m, p, s; filter, hmax, store = true)
        end
        if !r.ok
            println("prediction_residuals: the filter broke down on segment $i; left out")
            continue
        end
        for k in burn+1:length(s)
            push!(times, time === nothing ? s.idx[k] : time[s.idx[k]])
            push!(segment, i)
            push!(y, s.y[k])
            push!(e, r.innovation[k])
            push!(sd, r.innovation_sd[k])
        end
    end

    # -- Matrices (rows: samples, columns: outputs) --
    Y  = [y[k][o] for k in eachindex(y), o in 1:NY]
    E  = [e[k][o] for k in eachindex(e), o in 1:NY]
    SD = [sd[k][o] for k in eachindex(sd), o in 1:NY]

    # -- Sample interval: the median spacing of the sample times --
    spacings = Float64[]
    for s in segs
        append!(spacings, diff(s.t))
    end
    dt = isempty(spacings) ? NaN : median(spacings)

    return Residuals(output_names, map(identity, times), segment, dt, filter, Y, Y .- E, E, SD, E ./ SD)
end

"""
    select_windows(r, windows) -> Residuals

The samples of `r` whose time lies in `windows` (as `in_windows`, e.g. `[("2026-10-20", "2026-10-21")]`),
to look at a period in detail. `r.time` must hold the sample times (`time = d.time` in
`prediction_residuals`). The segments are numbered anew (1, 2, …): a stretch of consecutive samples of one
segment keeps one number, and a cut by the windows starts a new one, so no pair of samples is taken as
neighbours across a cut (autocorrelation, periodogram).
"""
function select_windows(r::Residuals, windows)
    rows    = findall(in_windows(r.time, windows))
    segment = zeros(Int, length(rows))
    for (j, k) in enumerate(rows)
        if j == 1
            segment[j] = 1
        elseif k == rows[j-1] + 1 && r.segment[k] == r.segment[rows[j-1]]
            segment[j] = segment[j-1]               # the next sample of the same stretch
        else
            segment[j] = segment[j-1] + 1           # a cut: a new segment
        end
    end
    return Residuals(r.names, r.time[rows], segment, r.dt, r.filter, r.y[rows, :], r.prediction[rows, :],
                     r.e[rows, :], r.sd[rows, :], r.z[rows, :])
end


## 2. The standard normal distribution
"Density of the standard normal distribution."
normal_density(z) = exp(-z^2 / 2) / sqrt(2π)

"""
    normal_quantile(p) -> Float64

Quantile Φ⁻¹(p) of the standard normal distribution, 0 < p < 1: algorithm AS 241 (PPND16) of Wichura
(1988), relative error about 1e-16, the algorithm of R's `qnorm`.
"""
function normal_quantile(p::Real)
    if !(0 < p < 1)
        error("normal_quantile: p = $p is not in (0, 1)")
    end
    q = p - 0.5

    # -- Central region, 0.075 ≤ p ≤ 0.925 --
    if abs(q) <= 0.425
        r   = 0.180625 - q * q                      # 0.425² − q²
        num = evalpoly(r, (3.387132872796366608, 133.14166789178437745, 1971.5909503065514427, 13731.693765509461125,
                           45921.953931549871457, 67265.770927008700853, 33430.575583588128105, 2509.0809287301226727))
        den = evalpoly(r, (1.0, 42.313330701600911252, 687.1870074920579083, 5394.1960214247511077,
                           21213.794301586595867, 39307.89580009271061, 28729.085735721942674, 5226.495278852545925))
        return q * num / den
    end

    # -- Tails: r = √(−log p̃), p̃ = min(p, 1 − p) --
    r = sqrt(-log(min(p, 1 - p)))
    if r <= 5                                       # p̃ ≥ exp(−25)
        r   = r - 1.6
        num = evalpoly(r, (1.42343711074968357734, 4.6303378461565452959, 5.7694972214606914055, 3.64784832476320460504,
                           1.27045825245236838258, 0.24178072517745061177, 0.0227238449892691845833, 7.7454501427834140764e-4))
        den = evalpoly(r, (1.0, 2.05319162663775882187, 1.6763848301838038494, 0.68976733498510000455,
                           0.14810397642748007459, 0.0151986665636164571966, 5.475938084995344946e-4, 1.05075007164441684324e-9))
    else
        r   = r - 5
        num = evalpoly(r, (6.6579046435011037772, 5.4637849111641143699, 1.7848265399172913358, 0.29656057182850489123,
                           0.026532189526576123093, 0.0012426609473880784386, 2.71155556874348757815e-5, 2.01033439929228813265e-7))
        den = evalpoly(r, (1.0, 0.59983220655588793769, 0.13692988092273580531, 0.0148753612908506148525,
                           7.868691311456132591e-4, 1.8463183175100546818e-5, 1.4215117583164458887e-7, 2.04426310338993978564e-15))
    end
    value = num / den                               # the quantile of 1 − p̃ (positive)
    return q < 0 ? -value : value
end


## 3. Autocorrelation
"""
    autocorrelation(r, o; max_lag = 48) -> (lag, acf, n, band)

Autocorrelation of the standardized residuals `z` of output `o` (number or name) at lags 0 … `max_lag`
samples, as R's `acf(z, na.action = na.pass)` with no pair across two segments:

    c(h) = Σ (z_k − z̄)(z_{k+h} − z̄) / (n_h + h),   acf(h) = c(h) / c(0)

over the n_h pairs inside one segment with both values observed; z̄ is the mean of the n observed values.
`band` = Φ⁻¹(0.975)/√n: the 95 % limits of the autocorrelation of white noise.
"""
function autocorrelation(r::Residuals, o; max_lag = 48)
    col   = output_index(r, o)
    z     = r.z[:, col]
    valid = .!isnan.(z)
    n     = count(valid)
    z̄     = mean(z[valid])

    # Autocovariance at each lag
    c = zeros(max_lag + 1)
    for h in 0:max_lag
        total   = 0.0
        n_pairs = 0
        for k in 1:length(z)-h
            same_segment = r.segment[k] == r.segment[k+h]
            if same_segment && valid[k] && valid[k+h]
                total   += (z[k] - z̄) * (z[k+h] - z̄)
                n_pairs += 1
            end
        end
        c[h+1] = n_pairs > 0 ? total / (n_pairs + h) : NaN
    end

    band = normal_quantile(0.975) / sqrt(n)
    return (lag = collect(0:max_lag), acf = c ./ c[1], n = n, band = band)
end


## 4. Normal quantiles
"""
    normal_quantiles(r, o) -> (theoretical, sample)

Points of the normal Q-Q plot of the standardized residuals of output `o`, as R's `qqnorm`: the sorted
observed values against Φ⁻¹(p_i), p_i = (i − a)/(n + 1 − 2a), a = 3/8 for n ≤ 10, else 1/2 (`ppoints`).
For standardized residuals of a correct model the points lie on the line y = x.
"""
function normal_quantiles(r::Residuals, o)
    col    = output_index(r, o)
    sample = sort(filter(!isnan, r.z[:, col]))
    n      = length(sample)
    a      = n <= 10 ? 3 / 8 : 1 / 2
    theoretical = [normal_quantile((i - a) / (n + 1 - 2a)) for i in 1:n]
    return (theoretical = theoretical, sample = sample)
end


## 5. Cumulative periodogram
"""
    longest_run(r, o) -> UnitRange

Rows of the longest stretch of consecutive samples of one segment where output `o` is observed (the first of equal length).
"""
function longest_run(r::Residuals, o)
    col   = output_index(r, o)
    valid = .!isnan.(r.z[:, col])
    best  = 1:0
    first_row = 0                                   # first row of the current stretch (0: none)
    for k in eachindex(valid)
        if !valid[k]
            first_row = 0                           # a missing value ends the stretch
        elseif first_row == 0 || r.segment[k] != r.segment[k-1]
            first_row = k                           # a new stretch starts here
        end
        if first_row > 0 && k - first_row + 1 > length(best)
            best = first_row:k
        end
    end
    return best
end

"""
    cumulative_periodogram(r, o; taper = 0.1) -> (frequency, cumulative, critical, n, rows)

Cumulative periodogram of the standardized residuals of output `o`, as R's `cpgram`, on the longest
stretch without a gap (`rows`, `n` samples; the periodogram needs equally spaced values):

1. remove the mean, and taper `taper` of the values at each end with a split cosine bell (R `spec.taper`);
2. periodogram I_j = |Σ_t x_t e^{−2πi j t/n}|² / n at the Fourier frequencies j/n, j = 0 … ⌊n/2⌋, with I_0 = 0;
   when the number of frequencies is even the last one is dropped (as R does);
3. cumulative = Σ_{i≤j} I_i / Σ I.

`frequency` in cycles per hour (j/(n·dt)). For white noise the curve follows the diagonal from 0 to 1 at
the Nyquist frequency 1/(2 dt); `critical` = 1.358/(√m + 0.12 + 0.11/√m), m = number of nonzero frequencies,
is the half-width of the 95 % Kolmogorov–Smirnov band around it.
"""
function cumulative_periodogram(r::Residuals, o; taper = 0.1)
    col  = output_index(r, o)
    rows = longest_run(r, o)
    x    = r.z[rows, col]
    n    = length(x)

    # 1. Mean removed, split cosine bell taper over m values at each end
    x = x .- mean(x)
    m = floor(Int, n * taper)
    if m > 0
        w = [0.5 * (1 - cos(π * (2j - 1) / (2m))) for j in 1:m]
        x[1:m]       .*= w
        x[n-m+1:n]   .*= reverse(w)
    end

    # 2. Periodogram at j = 0 … ⌊n/2⌋ (a direct Fourier sum: n is at most a few thousand)
    I = zeros(n ÷ 2 + 1)
    for j in 1:n÷2                                  # I[1], the zero frequency, stays 0
        X = zero(ComplexF64)
        for t in 1:n
            X += x[t] * cis(-2π * j * (t - 1) / n)
        end
        I[j+1] = abs2(X) / n
    end
    if iseven(length(I))
        I = I[1:end-1]                              # an even number of frequencies: drop the last
    end

    # 3. Cumulative share and the band
    frequency  = collect(0:length(I)-1) ./ (n * r.dt)
    cumulative = cumsum(I) ./ sum(I)
    n_freq     = length(I) - 1                      # nonzero frequencies
    critical   = 1.358 / (sqrt(n_freq) + 0.12 + 0.11 / sqrt(n_freq))
    return (frequency = frequency, cumulative = cumulative, critical = critical, n = n, rows = rows)
end


## 6. Summary
function Base.show(io::IO, ::MIME"text/plain", r::Residuals)
    n_segments = length(unique(r.segment))
    @printf(io, "Residuals (%s): %d samples in %d segments, sample interval %.3g min\n", r.filter, length(r.segment),
            n_segments, 60 * r.dt)
    @printf(io, "%-10s %7s %8s %6s %10s %7s %12s\n", "output", "n", "mean z", "sd z", "|z| > 1.96", "acf(1)", "longest run")
    for (o, name) in enumerate(r.names)
        z = filter(!isnan, r.z[:, o])
        if isempty(z)
            @printf(io, "%-10s %7d\n", name, 0)
            continue
        end
        a1 = autocorrelation(r, o; max_lag = 1).acf[2]
        @printf(io, "%-10s %7d %+8.3f %6.3f %8.1f %% %7.3f %12d\n", name, length(z), mean(z), std(z),
                100 * mean(v -> abs(v) > 1.96, z), a1, length(longest_run(r, o)))
    end
end
