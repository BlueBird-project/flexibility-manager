# Open-loop forecasts from filtered states, and their errors by lead time.
#
# Sections: 1. open-loop simulation   2. forecast errors   3. RMS by lead

export simulate_mean, forecast_errors, rms_by_lead


## 1. Open-loop simulation
"""
    simulate_mean(m, p, t, u, x0; hmax, inputs = :hold) -> Vector{SVector}

Open-loop mean trajectory from `x0` at `t[1]`: dx/dt = f(x, u(t), p), with the same RK4 sub-steps and
input treatment (`inputs`, see `ekf`) as the filter: the mean equation of the filter without data updates.
Returns the state at every `t[k]` (first entry = `x0`).
"""
function simulate_mean(m::SDEModel, p, t, u, x0; hmax, inputs = :hold)
    xs = [x0]
    x  = x0
    for k in 2:length(t)
        Δt = t[k] - t[k-1]
        n  = n_substeps(Δt, hmax)
        h  = Δt / n                                             # sub-step length
        du = input_increment(u[k-1], u[k], n, inputs)
        v  = u[k-1]                                             # input at the start of the sub-step
        for _ in 1:n
            k1 = m.f(x, v, p)
            k2 = m.f(x + h / 2 * k1, v + du / 2, p)
            k3 = m.f(x + h / 2 * k2, v + du / 2, p)
            k4 = m.f(x + h * k3, v + du, p)
            x  = x + h / 6 * (k1 + 2k2 + 2k3 + k4)
            v  = v + du
        end
        push!(xs, x)
    end
    return xs
end


## 2. Forecast errors
"""
    forecast_errors(m, p, segs, starts; K, hmax, inputs = :hold, min_steps = 1, filter = :cdekf) -> E

Multi-step forecast errors. For each start (a position in the full data set), the segment holding it
is filtered up to the start (`filter`: `:cdekf` = `ekf`, or `:ukf`, `:iekf` = `llpf`), the posterior
mean is simulated open loop for up to `K` samples (cut at the segment end) and compared with the
observations. Starts with fewer than `min_steps` samples left in their segment are skipped.

`E[j, s, o]` = forecast − observation of output `o`, `s` samples after start `j` (`NaN` where the
observation is missing or the forecast does not reach). Starts outside every segment stay `NaN`.
"""
function forecast_errors(m::SDEModel, p, segs::Vector{<:Segment{NX,NU,NY}}, starts; K, hmax, inputs = :hold,
                         min_steps = 1, filter = :cdekf) where {NX,NU,NY}
    E = fill(NaN, length(starts), K, NY)
    for s in segs
        # The starts inside this segment
        js = findall(i -> i in s.idx, starts)
        if isempty(js)
            continue
        end

        # Filtered states over the whole segment
        if filter === :cdekf
            r = ekf(m, p, s; hmax, inputs, store = true)
        else
            r = llpf(m, p, s; filter, hmax, store = true)
        end
        if !r.ok
            continue
        end

        # One open-loop forecast per start
        for j in js
            k0 = starts[j] - first(s.idx) + 1                   # the start, as a position in the segment
            k1 = min(k0 + K, length(s))                         # the last sample the forecast reaches
            if k1 - k0 < min_steps
                continue
            end
            xs = simulate_mean(m, p, s.t[k0:k1], s.u[k0:k1], r.x_post[k0]; hmax, inputs)
            for (i, k) in enumerate(k0+1:k1)
                for o in 1:NY
                    E[j, i, o] = m.h(xs[i+1], p)[o] - s.y[k][o]
                end
            end
        end
    end
    return E
end


## 3. RMS by lead
"""
    rms_by_lead(E, sel; leads, window = 12, min_n = 24) -> Matrix (length(leads) × outputs)

RMS forecast error of the starts `sel` at each lead `L` (in samples), over the `window` samples that
end at `L` (e.g. lead 72 = 6 h, window 12 = the hour from 5 h to 6 h). `NaN` with fewer than `min_n` values.
"""
function rms_by_lead(E, sel; leads, window = 12, min_n = 24)
    out = fill(NaN, length(leads), size(E, 3))
    for (a, L) in enumerate(leads)
        for o in 1:size(E, 3)
            if L > size(E, 2)
                continue                                        # beyond the forecast horizon
            end
            v = filter(!isnan, vec(E[sel, L-window+1:L, o]))
            if length(v) >= min_n
                out[a, o] = sqrt(mean(abs2, v))
            end
        end
    end
    return out
end
