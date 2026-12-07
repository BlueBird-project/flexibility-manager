# Maximum likelihood over several segments.
#
# Sections: 1. the problem   2. the joint NLL   3. the fit

export Problem, nll, fit


## 1. The problem
"""
    Problem(model, segs; hmax, inputs = :hold, burn = 0, filter = :cdekf)

What is fitted: an `SDEModel`, its data `segs` (vector of `Segment`), the longest RK4 sub-step `hmax` [h],
the input treatment between samples (`inputs`, see `ekf`), `burn`, the number of samples at the
start of each segment kept out of the likelihood, and the filter that gives the likelihood:
`:cdekf` (continuous-discrete EKF, `ekf`, as ctsmTMB), `:ukf` or `:iekf` (LowLevelParticleFilters.jl,
see `llpf`; inputs held).
"""
struct Problem{M<:SDEModel,S<:Segment}
    model::M
    segs::Vector{S}
    hmax::Float64
    inputs::Symbol
    burn::Int
    filter::Symbol
end

function Problem(model, segs; hmax, inputs = :hold, burn = 0, filter = :cdekf)
    if !(filter in (:cdekf, :ukf, :iekf))
        error("Problem: filter must be :cdekf, :ukf or :iekf")
    end
    if filter !== :cdekf && inputs !== :hold
        error("Problem: the $filter filter holds the inputs (inputs = :hold)")
    end
    return Problem(model, segs, Float64(hmax), inputs, burn, filter)
end


## 2. The joint NLL
"NLL of one segment with the filter of `prob`."
function problem_segment_nll(prob::Problem, p, s)
    if prob.filter === :cdekf
        return segment_nll(prob.model, p, s; hmax = prob.hmax, inputs = prob.inputs, burn = prob.burn)
    else
        return llpf_segment_nll(prob.model, p, s; filter = prob.filter, hmax = prob.hmax, burn = prob.burn)
    end
end

"""
    nll(prob, p) -> Real

Joint negative log-likelihood: the sum over segments of the segment NLL (`segment_nll` or
`llpf_segment_nll`). `p` is a parameter `NamedTuple` (from `parvalues` or `values_from_phi`), or a
`ParSet`. Segments run in parallel on `Threads.nthreads()` threads (start Julia with `-t 2` for two).
"""
function nll(prob::Problem, p)
    tasks = [Threads.@spawn problem_segment_nll(prob, p, s) for s in prob.segs]    # one task per segment
    return sum(fetch, tasks)
end
nll(prob::Problem, ps::ParSet) = nll(prob, parvalues(ps))


## 3. The fit
"Thrown inside the objective when the `time_limit` of `fit` is reached; `fit` catches it."
struct TimeLimitReached <: Exception end

"""
    fit(prob, ps; iterations = 500, time_limit = Inf, pgtol = 1e-2, restarts = 5, save_path = nothing) -> (ps_hat, nll_hat, message)

Maximum-likelihood estimate of the fitted parameters of `ps` (the fixed ones stay as they are).

Working principle:
- L-BFGS-B (box-constrained quasi-Newton, Fortran code of Byrd, Lu, Nocedal and Zhu via LBFGSB.jl) on the
  estimation scale φ (log θ when lower > 0), inside the bounds of the table: a parameter can end on a
  bound, as with `nlminb` in the R study.
- Exact gradients of the NLL by forward-mode automatic differentiation (ForwardDiff) through the
  filter; the value and the gradient come from the same pass.
- Where the filter fails (NLL = Inf), the optimizer is given a large finite value, so its line search
  steps back.
- L-BFGS-B is restarted from its end point (fresh curvature memory) while a run lowers the NLL by
  more than 1, as `run_fit2.R` of the R study does.
- The best point seen is kept, printed when it improves, and written to `save_path` (CSV, `save_pars`)
  at most once a minute and at the end, so a stopped run loses nothing.

Stop rules: `iterations` per run, `restarts` runs at most, `time_limit` [s] in total, and `pgtol`:
every component of the projected gradient |∂NLL/∂φ| below it (NLL units per unit of log θ).
`message` is the stop message of the last run.

# Example
```julia
prob = Problem(tank_sde(model), tank_segments(model, d, fit_segs); hmax = 5/60/20, burn = 72)
ps_hat, nll_hat, msg = fit(prob, ps; time_limit = 3600, save_path = "results/run_pars.csv")
```
"""
function fit(prob::Problem, ps::ParSet; iterations = 500, time_limit = Inf, pgtol = 1e-2, restarts = 5, save_path = nothing)
    # -- Objective on the estimation scale φ, and its box --
    objective(φ) = nll(prob, values_from_phi(ps, φ))
    lo, hi = phi_bounds(ps)
    n      = length(lo)

    # -- Best point so far, kept across the L-BFGS-B runs --
    φ_best   = clamp.(phi_of(ps), lo, hi)
    nll_best = Ref(objective(φ_best))
    if !isfinite(nll_best[])
        error("fit: the NLL is not finite at the start values")
    end
    t_start = time()
    t_saved = Ref(t_start)                          # last time the best point was written to save_path
    n_evals = Ref(0)
    @printf("start: NLL %.3f, %d fitted parameters, %d segments, %d threads\n", nll_best[], n, length(prob.segs), Threads.nthreads())
    flush(stdout)

    # -- NLL and gradient at φ, as L-BFGS-B asks for them --
    function value_and_gradient(φ)
        if time() - t_start > time_limit
            throw(TimeLimitReached())
        end
        result = DiffResults.GradientResult(φ)
        ForwardDiff.gradient!(result, objective, φ)
        F = DiffResults.value(result)
        G = copy(DiffResults.gradient(result))
        n_evals[] += 1
        if !(isfinite(F) && all(isfinite, G))
            return (1e10, zeros(n))                 # the filter failed: a large value makes the line search step back
        end
        if F < nll_best[]
            nll_best[] = F
            φ_best .= φ
            @printf("  eval %4d  NLL %.3f  %.1f min\n", n_evals[], F, (time() - t_start) / 60)
            flush(stdout)
            if save_path !== nothing && time() - t_saved[] > 60
                save_pars(save_path, from_phi(ps, φ_best))
                t_saved[] = time()
            end
        end
        return (F, G)
    end

    # -- L-BFGS-B runs, each from the best point so far --
    message = ""
    for run in 1:restarts
        nll_run_start = nll_best[]
        optimizer = L_BFGS_B(n, 10)
        try
            bounds = [fill(2.0, 1, n); lo'; hi']    # row 1: 2 = lower and upper bound for every parameter
            optimizer(value_and_gradient, copy(φ_best), bounds; m = 10, factr = 1e7, pgtol = pgtol, maxiter = iterations)
            message = strip(String(copy(optimizer.task)))
        catch e
            if !(e isa TimeLimitReached)
                rethrow()
            end
            message = "time limit"
        end
        @printf("run %d: %s, NLL %.3f (gain %.3f), %d iterations, %.1f min\n", run, message, nll_best[],
                nll_run_start - nll_best[], optimizer.isave[30], (time() - t_start) / 60)
        flush(stdout)
        if message == "time limit" || nll_run_start - nll_best[] < 1
            break                                   # out of time, or this run gained less than 1
        end
    end

    # -- Result --
    ps_hat = from_phi(ps, φ_best)
    if save_path !== nothing
        save_pars(save_path, ps_hat)
    end
    @printf("done: NLL %.3f, %d evaluations, %.1f min\n", nll_best[], n_evals[], (time() - t_start) / 60)
    if !isempty(at_bound(ps_hat))
        println("at a bound: ", join(at_bound(ps_hat), ", "))
    end
    return ps_hat, nll_best[], message
end
