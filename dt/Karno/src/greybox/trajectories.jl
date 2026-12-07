# Trajectories of a model along data segments, to look at by eye: the filtered states (with their standard
# deviations from the CD-EKF), the model outputs and the inputs, and open-loop forecasts from a filtered
# state, with the same or with changed parameters. `plot_trajectory` (plots.jl) draws them.
#
# Sections: 1. the trajectory   2. filtered states   3. open-loop forecast

export Trajectory, filtered_trajectory, forecast_trajectory


## 1. The trajectory
"""
    Trajectory

States, outputs and inputs of a model along data segments: filtered (`filtered_trajectory`) or forecast open
loop (`forecast_trajectory`). Rows are samples, segment after segment.

- `state_names`, `output_names`, `input_names`: the names of the columns of `x`, `y` and `h`, `u`
- `source`: the filter (`:cdekf`, `:ukf`, `:iekf`), or `:forecast`
- `time`: time of each sample;  `row`: its position in the full data set (`Segment.idx`)
- `segment`: number of the segment of each sample;  `t`: the segment's model time of each sample (`Segment.t`)
- `x`: states (filtered: after the update with the sample's observations);  `sd`: their standard deviations
  (CD-EKF only; `NaN` for the UKF, the iterated EKF and forecasts)
- `y`: observations (`NaN` where missing);  `h`: the model outputs h(x, p) of the states
- `u`: inputs
"""
struct Trajectory{TT}
    state_names::Vector{String}
    output_names::Vector{String}
    input_names::Vector{String}
    source::Symbol
    time::Vector{TT}
    row::Vector{Int}
    segment::Vector{Int}
    t::Vector{Float64}
    x::Matrix{Float64}
    sd::Matrix{Float64}
    y::Matrix{Float64}
    h::Matrix{Float64}
    u::Matrix{Float64}
end

"Rows: samples, columns: the entries of the vectors (a 0 × N matrix for no samples)."
as_matrix(v::Vector{SVector{N,T}}) where {N,T} = [v[k][j] for k in eachindex(v), j in 1:N]

"""
    name_list(names, n, prefix, what, caller) -> Vector{String}

`names` as strings (`n` of them, else an error), or `prefix1`, `prefix2`, … when `names` is `nothing`.
"""
function name_list(names, n, prefix, what, caller)
    if names === nothing
        return ["$prefix$i" for i in 1:n]
    end
    list = [String(v) for v in names]
    if length(list) != n
        error("$caller: $(length(list)) names for $n $what")
    end
    return list
end


## 2. Filtered states
"""
    filtered_trajectory(m, p, segs; filter = :cdekf, hmax, inputs = :hold, state_names = nothing,
                        output_names = nothing, input_names = nothing, time = nothing) -> Trajectory

Filter every segment and keep, at each of its samples, the filtered state, its standard deviations (CD-EKF), the
observations, the model outputs of the filtered state and the inputs.

- `filter`: `:cdekf` (`ekf`), `:ukf` or `:iekf` (`llpf`); `inputs` is used by `:cdekf` only (the others hold the input)
- names: default "x1", …, "y1", …, "u1", …
- `time`: a vector over the full data set (e.g. `d.time`), read at the segments' `idx`; default: the positions `idx`

A segment on which the filter breaks down is left out, with a message. For the tank, `tank_trajectory` fills in
the names, the times and `hmax`.
"""
function filtered_trajectory(m::SDEModel, p, segs::Vector{<:Segment{NX,NU,NY}}; filter = :cdekf, hmax, inputs = :hold,
                             state_names = nothing, output_names = nothing, input_names = nothing,
                             time = nothing) where {NX,NU,NY}
    x_names = name_list(state_names, NX, "x", "states", "filtered_trajectory")
    y_names = name_list(output_names, NY, "y", "outputs", "filtered_trajectory")
    u_names = name_list(input_names, NU, "u", "inputs", "filtered_trajectory")
    no_sd   = fill(NaN, SVector{NX,Float64})

    # -- Rows, segment by segment --
    times   = []                                    # time of each row
    rows    = Int[]                                 # position in the full data set
    segment = Int[]                                 # segment of each row
    t       = Float64[]                             # model time
    x       = SVector{NX,Float64}[]                 # filtered state
    sd      = SVector{NX,Float64}[]                 # its standard deviations
    y       = SVector{NY,Float64}[]                 # observation
    h       = SVector{NY,Float64}[]                 # model output of the filtered state
    u       = SVector{NU,Float64}[]                 # input
    for (i, s) in enumerate(segs)
        if filter === :cdekf
            r = ekf(m, p, s; hmax, inputs, store = true)
        else
            r = llpf(m, p, s; filter, hmax, store = true)
        end
        if !r.ok
            println("filtered_trajectory: the filter broke down on segment $i; left out")
            continue
        end
        for k in 1:length(s)
            push!(times, time === nothing ? s.idx[k] : time[s.idx[k]])
            push!(rows, s.idx[k])
            push!(segment, i)
            push!(t, s.t[k])
            push!(x, r.x_post[k])
            push!(sd, filter === :cdekf ? sqrt.(max.(diag(r.P_post[k]), 0.0)) : no_sd)
            push!(y, s.y[k])
            push!(h, m.h(r.x_post[k], p))
            push!(u, s.u[k])
        end
    end
    return Trajectory(x_names, y_names, u_names, filter, map(identity, times), rows, segment, t,
                      as_matrix(x), as_matrix(sd), as_matrix(y), as_matrix(h), as_matrix(u))
end


## 3. Open-loop forecast
"""
    forecast_trajectory(m, p, tr, origin; horizon, hmax, inputs = :hold) -> Trajectory

Open-loop forecast from the state of `tr` at time `origin` (an entry of `tr.time`) over `horizon` (in the model's
time unit, h for the tank), cut at the end of the origin's segment: `simulate_mean` driven by the inputs of `tr`.
The parameters `p` may differ from those `tr` was filtered with; the forecast then shows the effect of the change
from the same state. In the result, row 1 is the origin, `y` holds the observations at the forecast times, `h` the
forecast outputs, and `sd` is `NaN`.

# Example
```julia
tr  = tank_trajectory(model, p, d, fit_segs)
t0  = DateTime(2026, 10, 20, 18)
fc1 = forecast_trajectory(tank_sde(model), p, tr, t0; horizon = 24, hmax = Karno.DT / 20)
fc2 = forecast_trajectory(tank_sde(model), merge(p, (eps_j = 4.0,)), tr, t0; horizon = 24, hmax = Karno.DT / 20)
```
"""
function forecast_trajectory(m::SDEModel, p, tr::Trajectory, origin; horizon, hmax, inputs = :hold)
    first_row = findfirst(==(origin), tr.time)
    if first_row === nothing
        error("forecast_trajectory: no sample at $origin in the trajectory")
    end

    # -- Rows of the forecast: the origin's segment, up to `horizon` after the origin --
    last_row = first_row
    while last_row < length(tr.time) && tr.segment[last_row+1] == tr.segment[first_row] &&
          tr.t[last_row+1] - tr.t[first_row] <= horizon + 1e-9
        last_row += 1
    end
    rows = first_row:last_row

    # -- Simulation from the state at the origin --
    nx = size(tr.x, 2)
    nu = size(tr.u, 2)
    x0 = SVector{nx}(tr.x[first_row, :])
    us = [SVector{nu}(tr.u[k, :]) for k in rows]
    xs = simulate_mean(m, p, tr.t[rows], us, x0; hmax, inputs)
    hs = [m.h(x, p) for x in xs]
    return Trajectory(tr.state_names, tr.output_names, tr.input_names, :forecast, tr.time[rows], tr.row[rows],
                      tr.segment[rows], tr.t[rows], as_matrix(xs), fill(NaN, length(rows), nx), tr.y[rows, :],
                      as_matrix(hs), tr.u[rows, :])
end
