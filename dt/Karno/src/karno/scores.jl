# Multi-step forecast scores of the tank model on named test sets (as horizon2.R of the study code).

export score_sets

"""
    score_sets(m, ps, d, usable, filter_windows, sets; K = 288, burn = 72, leads_h = [1, 3, 6, 12, 24],
               hmax = DT/20, inputs = :hold, filter = :cdekf) -> DataFrame

Forecast errors of `m` with parameters `ps` on the test sets.

Working principle: the data `d` are cut into segments of `usable` samples inside `filter_windows`
(the filter runs through these, also outside the sets, to reach each start with a converged state).
A forecast starts at every full hour inside a set, at least `burn` samples after its segment start,
from the filtered (posterior) state (`filter`, see `forecast_errors`), and runs open loop for up to
`K` samples (cut at the segment end; at least 12). A start belongs to the first set in `sets` that contains it.

- `sets`: vector of `name => windows` (windows as in `in_windows`)
- result, one row per set: `n` starts (`n6`, `n24`: reaching 6 h, 24 h), the RMS error [K] of T_top,
  T_bot, T_ret over the hour that ends at each lead in `leads_h` (`NaN` with fewer than 24 values),
  and the mean error (bias) over the 6th hour.
"""
function score_sets(m::TankModel, ps::ParSet, d, usable, filter_windows, sets; K = 288, burn = 72,
                    leads_h = [1, 3, 6, 12, 24], hmax = DT / 20, inputs = :hold, filter = :cdekf)
    # -- 1. Segments the filter runs through, and the first sample of the segment of each sample --
    segs      = segments(in_windows(d.time, filter_windows) .& usable; min_length = 12)
    seg_start = zeros(Int, nrow(d))
    for r in segs
        seg_start[r] .= first(r)
    end

    # -- 2. Forecast starts: full hours inside a set, at least `burn` samples into their segment --
    inset  = [in_windows(d.time, w) for (_, w) in sets]
    starts = Int[]
    for i in 1:nrow(d)
        in_a_set  = any(s[i] for s in inset)
        full_hour = minute(d.time[i]) == 0
        warmed_up = seg_start[i] > 0 && i - seg_start[i] >= burn
        if in_a_set && full_hour && warmed_up
            push!(starts, i)
        end
    end
    set_of = [findfirst(s -> s[i], inset) for i in starts]          # the first set that holds each start

    # -- 3. Forecast errors --
    E     = forecast_errors(tank_sde(m), parvalues(ps), tank_segments(m, d, segs), starts; K, hmax, inputs, min_steps = 12, filter)
    leads = round.(Int, leads_h ./ DT)

    # -- 4. One row per set --
    out = DataFrame(set = String[], n = Int[], n6 = Int[], n24 = Int[])
    for o in OUTPUTS
        for L in leads_h
            out[!, "$(o)_$(L)h"] = Float64[]
        end
    end
    for o in OUTPUTS
        out[!, "bias6_$o"] = Float64[]
    end
    for (k, (name, _)) in enumerate(sets)
        sel  = findall(j -> set_of[j] == k && !isnan(E[j, 1, 1]), eachindex(starts))   # this set's starts with a forecast
        rms  = rms_by_lead(E, sel; leads = leads)
        bias = [mean(Base.filter(!isnan, vec(E[sel, 67:72, o]))) for o in 1:length(OUTPUTS)]   # mean error over the 6th hour
        n6   = count(j -> !isnan(E[j, 72, 1]), sel)                  # forecasts that reach 6 h
        n24  = count(j -> !isnan(E[j, K, 1]), sel)                   # forecasts that reach K samples
        push!(out, [name; length(sel); n6; n24; vec(rms); bias])
    end
    return out
end
