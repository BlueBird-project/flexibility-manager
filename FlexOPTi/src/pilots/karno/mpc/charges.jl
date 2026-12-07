# The number of charges. One NLP solve keeps it fixed, so the controller solves the NLP for a range of counts and keeps
# the count with the lowest objective plus a cost per start. Every starting schedule is made well-formed first (`tidy`).
#
# Sections: 1. well-formed starting schedules   2. the sweep over the number of charges

export tidy, CountRun, sweep_count


## 1. Well-formed starting schedules
"""
    tidy(make, sc; D_min = D_MIN) -> Schedule

A starting schedule made well-formed for the NLP, in two steps:
1. Inner arcs shorter than D_min are merged into their neighbours: the arc and the switch after it are removed, so the
   arcs before and after it (of the other kind) become one. A short charge disappears; a short pause joins the charges
   around it into one (the SP_PAC of the first is kept). Arcs at D_min within 1e-4 h (a solution of the NLP, whose arcs
   end exactly on the bound) are kept. The first and the last arc are cut by the origin and the horizon end and are
   never merged.
2. Each charge's SP_PAC is moved into its `p_interval` along the schedule's own trajectory (the arc model run with the
   schedule), so the PLC rows hold at the start of the solve where they can; to the middle of the interval when it is
   empty.

`make(sc)` builds the STOProblem of a schedule.
"""
function tidy(make, sc::Schedule; D_min = D_MIN)
    τ = copy(sc.τ)
    P = copy(sc.P)

    # -- 1. Merge the short inner arcs --
    a = 2
    while a < length(τ) - 1                                         # inner arcs a = 2 … A − 1 (A = length(τ) − 1)
        if τ[a+1] - τ[a] < D_min - 1e-4
            c = count(x -> arc_on(sc.on0, x), 1:a)                  # charges up to arc a
            if arc_on(sc.on0, a)
                deleteat!(P, c)                                     # the short charge goes
            else
                deleteat!(P, c + 1)                                 # the charge after the short pause joins the one before
            end
            deleteat!(τ, [a, a + 1])
        else
            a += 1
        end
    end

    # -- 2. SP_PAC inside the PLC window along the schedule's trajectory --
    merged = Schedule(sc.on0, τ, P)
    prob   = make(merged)
    lb, ub = p_interval(prob, initial_point(prob, merged))
    P_in   = [lb[c] <= ub[c] ? clamp(P[c], lb[c], ub[c]) : (lb[c] + ub[c]) / 2 for c in eachindex(P)]
    return Schedule(sc.on0, τ, P_in)
end


## 2. The sweep over the number of charges
"""
    CountRun

One solve of the sweep: the number of charges `n`, where its starting schedule came from (`from`: :plc, the PLC's own
operation; :chain, a charge added to the count below; :warm, the last step's plan), the Ipopt `status`, the objective
`f` [€], the `score` = f + start cost (Inf when not converged), the wall `time` of its solves [s], and the Ipopt
`iterations` of each of its solves (the first solve, then the re-meshes).
"""
struct CountRun
    n::Int
    from::Symbol
    status::Ipopt.ApplicationReturnStatus
    f::Float64
    score::Float64
    time::Float64
    iterations::Vector{Int}
end

"""
    sweep_count(make, sc_plc, n_extra; warm = nothing, start_cost = 0.0, D_min = D_MIN, deadline = Inf, kw...)
        -> NamedTuple

The best plan over the numbers of charges from that of `sc_plc` (the PLC's own operation, tidied) to `n_extra` more.

Working principle:
1. The chain. The PLC's schedule is solved (`solve_schedule`, keywords `kw`, no polish). Then a charge is added to the
   solution (`add_charge`: 40 min at 40 °C in its longest off-arc), the schedule made well-formed (`tidy`) and solved;
   and so on, `n_extra` times. Each count starts from the solution of the count below. The sweep does not stop at a
   count that is worse than the one before: the objective need not be convex in the count. When a solve does not
   converge it is discarded, and the next charge is added to its starting schedule. The chain stops early when no
   off-arc can take one more charge (`can_add_charge`).
2. The warm plan (the last step's plan, shifted to this step), if given and if its count lies in the range: solved too.
   At each count the better of the two plans is kept.
3. The choice: among the converged plans, the lowest

       score = objective + start_cost × (charges starting inside the horizon)

   The objective (electricity cost − value of the end heat + shortfall penalty) does not see the starts; `start_cost`
   [€ per start] stands for the compressor wear (0: none). A charge already running at the origin has started and is
   not counted.

The counts are those of the solved schedules: `tidy` can merge a charge away, so a count can be solved twice (the better
plan kept) or be missing.

`deadline` (`time()` seconds) is the time budget of the controller step, a safety for a slow computer: no solve starts
after it, and a running solve is cut at it (`solve_schedule`). The sweep then chooses among the plans it has.

Gives `best` (a `solve_schedule` result; `nothing` when no solve converged), where its start came `from` (:plc, :chain,
:warm; :none), its `score`, `runs`, one `CountRun` per solve in the order they ran, and `out_of_time` (the deadline
stopped the sweep).
"""
function sweep_count(make, sc_plc::Schedule, n_extra::Int; warm = nothing, start_cost = 0.0, D_min = D_MIN,
                     deadline = Inf, kw...)
    score(r) = r.result.f + start_cost * n_starts(r.sc)
    runs     = CountRun[]
    best     = Dict{Int,Any}()                                      # number of charges → (best converged plan, its origin)

    # Record a solve, and keep it if it is the best converged plan of its count
    function record!(r, from)
        n  = n_charges(r.sc)
        ok = converged(r.result.status)
        push!(runs, CountRun(n, from, r.result.status, r.result.f, ok ? score(r) : Inf, sum(s.time for (_, (_, s)) in r.steps),
                             [s.iterations for (_, (_, s)) in r.steps]))
        if ok && (!haskey(best, n) || score(r) < score(best[n].r))
            best[n] = (r = r, from = from)
        end
        return ok
    end

    # -- 1. The chain from the PLC's own operation --
    n_lo  = n_charges(sc_plc)
    n_hi  = n_lo + n_extra
    start = sc_plc
    for k in 0:n_extra
        if time() >= deadline                                       # the step's time budget is spent
            break
        end
        r    = solve_schedule(make, start; polish = false, deadline, kw...)
        ok   = record!(r, k == 0 ? :plc : :chain)
        base = ok ? r.sc : start                                    # where the next charge is added
        if k == n_extra || !can_add_charge(base, D_min)
            break
        end
        start = tidy(make, add_charge(base); D_min)
    end

    # -- 2. The warm plan --
    if warm !== nothing && time() < deadline
        w = tidy(make, warm; D_min)
        if n_lo <= n_charges(w) <= n_hi
            record!(solve_schedule(make, w; polish = false, deadline, kw...), :warm)
        end
    end

    # -- 3. The choice --
    out_of_time = time() >= deadline                                # a solve was skipped or cut by the deadline
    if isempty(best)
        return (best = nothing, from = :none, score = Inf, runs = runs, out_of_time = out_of_time)
    end
    counts = collect(keys(best))
    n_best = counts[argmin([score(best[n].r) for n in counts])]
    return (best = best[n_best].r, from = best[n_best].from, score = score(best[n_best].r), runs = runs,
            out_of_time = out_of_time)
end
