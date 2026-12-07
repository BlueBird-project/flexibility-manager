# Selecting data: time windows → masks → segments (runs of consecutive usable samples).
#
# Sections: 1. time windows   2. segments and runs   3. printing

export in_windows, segments, runs_containing, segment_table


## 1. Time windows
"A window bound as `DateTime`: a string \"yyyy-mm-dd\" or \"yyyy-mm-dd HH:MM\", or a `DateTime` as it is."
function parse_datetime(s::AbstractString)
    format = length(s) <= 10 ? dateformat"yyyy-mm-dd" : dateformat"yyyy-mm-dd HH:MM"
    return DateTime(s, format)
end
parse_datetime(d::DateTime) = d

"""
    in_windows(t, windows) -> BitVector

`true` where `t[i]` lies in one of the half-open windows `[start, stop)`.

`windows` is a vector of tuples `(start, stop)` or `(start, stop, comment)`; `start`/`stop` are
`DateTime` or strings `"yyyy-mm-dd"` / `"yyyy-mm-dd HH:MM"` (same time zone as `t`).

# Example
```julia
in_windows(t, [("2026-10-13", "2026-10-17"), ("2026-10-21 12:25", "2026-10-22 06:00", "GSHP deep charge")])
```
"""
function in_windows(t::AbstractVector{DateTime}, windows)
    inside = falses(length(t))
    for w in windows
        start = parse_datetime(w[1])
        stop  = parse_datetime(w[2])
        inside .|= (t .>= start) .& (t .< stop)
    end
    return inside
end


## 2. Segments and runs
"""
    segments(ok; min_length = 12) -> Vector{UnitRange{Int}}

Runs of consecutive `true` in `ok` that are at least `min_length` samples long. Each run is filtered
on its own (the filter restarts from the initial state at its first sample).
"""
function segments(ok::AbstractVector{Bool}; min_length = 12)
    runs = UnitRange{Int}[]
    n    = length(ok)
    i    = 1
    while i <= n
        if !ok[i]
            i += 1
            continue
        end
        # A run starts at i: find its last sample j
        j = i
        while j < n && ok[j+1]
            j += 1
        end
        if j - i + 1 >= min_length
            push!(runs, i:j)
        end
        i = j + 1
    end
    return runs
end

"""
    runs_containing(active, cond; min_run) -> BitVector

Marks every whole run of `active` (from its first to its last `true`) that contains at least
`min_run` consecutive samples where `active .& cond` holds.

Example: `active` = pump flowing, `cond` = compressor off, `min_run = 5` marks every pump episode with
≥ 25 min (5 × 5 min) of circulation without heating, from pump start to pump stop.
"""
function runs_containing(active::AbstractVector{Bool}, cond::AbstractVector{Bool}; min_run::Int)
    # Samples inside a long enough stretch where both hold
    long = falses(length(active))
    for r in segments(active .& cond; min_length = min_run)
        long[r] .= true
    end

    # Whole runs of `active` that contain such a stretch
    marked = falses(length(active))
    for r in segments(active; min_length = 1)
        if any(long[r])
            marked[r] .= true
        end
    end
    return marked
end


## 3. Printing
"""
    segment_table(t, segs)

Print start, end and length (hours) of each segment; return the total number of samples.
"""
function segment_table(t::AbstractVector{DateTime}, segs)
    for (i, r) in enumerate(segs)
        start = Dates.format(t[first(r)], "yyyy-mm-dd HH:MM")
        stop  = Dates.format(t[last(r)], "yyyy-mm-dd HH:MM")
        hours = length(r) * Dates.value(t[2] - t[1]) / 3.6e6       # samples × sample interval [ms → h]
        @printf("%3d  %s → %s  %6.1f h\n", i, start, stop, hours)
    end
    n = sum(length, segs; init = 0)
    @printf("%d segments, %d samples\n", length(segs), n)
    return n
end
