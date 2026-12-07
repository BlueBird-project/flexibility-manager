# Filtering with the discrete-time filters of LowLevelParticleFilters.jl (unscented Kalman filter,
# iterated EKF), for the same `SDEModel` and `Segment`s as the continuous-discrete EKF of cdekf.jl.
#
# Sections: 1. the discrete-time model (mean step, process noise)   2. the filter

export llpf, llpf_segment_nll


## 1. The discrete-time model
"""
    mean_step(m, x, u, p, Δt, hmax) -> x(t + Δt)

RK4 integration of the mean equation dx/dt = f(x, u, p) over `Δt`, input held at `u` (as `ekf` with
inputs = :hold), with the sub-steps of `ekf` (`n_substeps`).
"""
function mean_step(m::SDEModel, x, u, p, Δt, hmax)
    n = n_substeps(Δt, hmax)
    h = Δt / n                                                  # sub-step length
    for _ in 1:n
        k1 = m.f(x, u, p)
        k2 = m.f(x + h / 2 * k1, u, p)
        k3 = m.f(x + h / 2 * k2, u, p)
        k4 = m.f(x + h * k3, u, p)
        x  = x + h / 6 * (k1 + 2k2 + 2k3 + k4)
    end
    return x
end
    
"The plain number inside a (possibly nested) ForwardDiff Dual number."
primal_value(v) = v isa ForwardDiff.Dual ? primal_value(ForwardDiff.value(v)) : v

"""
    process_noise_covariance(m, x, u, p, Δt) -> Q

Covariance of the process noise over one interval, Q = ∫₀^Δt e^{As} G e^{Aᵀs} ds with G = diag(σx²) and
A = ∂f/∂x at x (ForwardDiff), u held. Exact up to rounding and positive semi-definite by construction
(an RK4 integration of dQ/dt = AQ + QAᵀ + G is unstable for the fast modes of the tank).

Working principle:
1. a short step τ = Δt/2^s with ‖A‖₁τ ≤ 0.01;
2. e^{Aτ/2} by its Taylor series (degree 6), e^{Aτ} = (e^{Aτ/2})²;
3. Q(τ) by Simpson's rule (nodes 0, τ/2, τ);
4. s doublings: Q(2τ) = Q(τ) + e^{Aτ} Q(τ) e^{Aᵀτ},  e^{2Aτ} = (e^{Aτ})².
"""
function process_noise_covariance(m::SDEModel, x, u, p, Δt)
    A  = ForwardDiff.jacobian(z -> m.f(z, u, p), x)
    n  = length(x)
    G  = SMatrix{n,n}(Diagonal(m.σx(p) .^ 2))                  # diffusion covariance diag(σx²)
    Id = one(A)

    # 1. Number of doublings s and the short step τ
    a = opnorm(primal_value.(A), 1) * primal_value(Δt)          # ‖A‖₁ Δt
    s = isfinite(a) && a > 0.01 ? ceil(Int, log2(a / 0.01)) : 0 # A not finite: Q is NaN, the filter fails
    τ = Δt / 2.0^s

    # 2. e^{Aτ/2} by its Taylor series in Horner form, and e^{Aτ}
    M  = A * (τ / 2)
    Eh = Id + M * (Id + M / 2 * (Id + M / 3 * (Id + M / 4 * (Id + M / 5 * (Id + M / 6)))))
    E  = Eh * Eh

    # 3. Q(τ) by Simpson's rule
    Q = τ / 6 * (G + 4 * Eh * G * Eh' + E * G * E')

    # 4. Doublings up to Δt
    for _ in 1:s
        Q = Q + E * Q * E'
        E = E * E
    end
    return (Q + Q') / 2                                         # exactly symmetric
end

"Number type of the parameters (Float64, or a Dual number in a gradient)."
number_type(::Nothing)     = Float64
number_type(p::NamedTuple) = promote_type(map(typeof, values(p))...)

"""
    all_outputs(v, o, NY, T) -> SVector{NY}

The values `v` of the observed outputs `o` (positions among all outputs) placed in a vector of all `NY`
outputs, `NaN` for the others.
"""
function all_outputs(v, o, ::Val{NY}, ::Type{T}) where {NY,T}
    full = MVector{NY,T}(ntuple(_ -> T(NaN), Val(NY)))
    for (j, i) in enumerate(o)
        full[i] = v[j]
    end
    return SVector(full)
end


## 2. The filter
"""
    llpf(m, p, s; filter = :ukf, hmax, store = false) -> (nll, ok, x_post, innovation, innovation_sd)

Filter segment `s` with a filter of LowLevelParticleFilters.jl (an alternative to `ekf`; same
inputs and outputs, inputs always held over each interval).

The SDE dx = f(x, u, p) dt + diag(σx) dw, y = h(x) + ε is written as the discrete-time model these
filters use:
- dynamics `x_{k+1} = Φ(x_k) + w_k`: Φ integrates the mean equation over the interval Δt_k (RK4,
  `n_substeps` sub-steps of at most `hmax`, input held at u_k, as `ekf`; see `mean_step`);
- process noise `w_k ~ N(0, Q_k)`, `Q_k = ∫₀^Δt e^{As} diag(σx²) e^{Aᵀs} ds` with `A = ∂f/∂x` at the
  filtered state x̂_k and input u_k (`process_noise_covariance`, exact for this A): the noise model of
  `ekf`, linearized once per interval instead of along the sub-steps;
- measurement `y_k = h(x_k) + ε_k`, `ε_k ~ N(0, diag(σy²))`. Only the observed (non-NaN) outputs
  of a sample enter its update, through a measurement model for that subset of outputs.

Filters (`filter`):
- `:ukf`, `UnscentedKalmanFilter`: 2n+1 sigma points x̂ and x̂ ± columns of √(n P) (`TrivialParams`:
  mean weights 1/(2n+1), covariance weights 1/(2n), all points), propagated through Φ and h. The
  spread of the state enters the predicted mean and covariance, not only the slope at x̂ as in an EKF.
- `:iekf`, `IteratedExtendedKalmanFilter`: EKF prediction with the Jacobian of Φ (ForwardDiff), and a
  Gauss–Newton update that relinearizes h at the updated state (at most 10 iterations).

`nll[k] = ½(log det S_k + e_kᵀ S_k⁻¹ e_k + m_k log 2π)` as in `ekf` (0 where nothing is observed).
If a covariance factorization fails, or a value is not finite, `ok = false` and every `nll[k] = Inf`.
`x_post[k]`: the filtered state after the update at sample k (only with `store = true`).
`innovation[k]`, `innovation_sd[k]` (only with `store = true`): the innovation e_k and √diag(S_k) that the
filter's update returns, `NaN` for the missing outputs. UKF: e = y − ŷ with ŷ the weighted mean of the
predicted sigma points through h. IEKF: e = y − h(x̂_{k|k−1}), S at the last Gauss–Newton iterate.
"""
function llpf(m::SDEModel, p, s::Segment{NX,NU,NY}; filter = :ukf, hmax, store = false) where {NX,NU,NY}
    T = promote_type(number_type(p), eltype(s.x0))              # Dual numbers pass through
    N = length(s.t)

    # -- Discrete-time model: uk = (u = u_k, Δt = t_{k+1} − t_k) --
    Φ(x, uk, p, t) = mean_step(m, x, uk.u, p, uk.Δt, hmax)
    h(x, u, p, t)  = m.h(x, p)

    # -- Noise and prior --
    R2 = SMatrix{NY,NY,T}(Diagonal(m.σy(p) .^ 2))               # observation noise
    d0 = LLPF.SimpleMvNormal(SVector{NX,T}(s.x0), SMatrix{NX,NX,T}(s.P0))
    Q0 = SMatrix{NX,NX,T}(Diagonal(m.σx(p) .^ 2))               # the constructors need one; each step passes its own

    # -- The filter --
    if filter === :ukf
        f = LLPF.UnscentedKalmanFilter(Φ, h, Q0, R2, d0; nu = NU, ny = NY, p = p)
    elseif filter === :iekf
        f = LLPF.IteratedExtendedKalmanFilter(Φ, h, Q0, R2, d0; nu = NU, ny = NY, p = p)
    else
        error("llpf: filter must be :ukf or :iekf, got $filter")
    end

    # -- One measurement model per subset of observed outputs (built when first needed) --
    models = Dict{BitVector,Any}()
    function model_of(obs)
        get!(models, obs) do
            o   = SVector{count(obs)}(findall(obs))             # the observed outputs
            no  = length(o)
            ho(x, u, p, t) = m.h(x, p)[o]
            R2o = SMatrix{no,no,T}(Diagonal(m.σy(p)[o] .^ 2))
            if filter === :ukf
                return LLPF.UKFMeasurementModel{T,false,false}(ho, R2o; nx = NX, ny = no)
            else
                return LLPF.IEKFMeasurementModel{T,false}(ho, R2o; nx = NX, ny = no)
            end
        end
    end

    # -- Run through the samples --
    nll           = zeros(T, N)
    x_post        = Vector{SVector{NX,T}}(undef, store ? N : 0)
    innovation    = Vector{SVector{NY,T}}(undef, store ? N : 0)
    innovation_sd = Vector{SVector{NY,T}}(undef, store ? N : 0)
    fail          = (nll = fill(T(Inf), N), ok = false, x_post = x_post, innovation = innovation, innovation_sd = innovation_sd)
    try
        for k in 1:N
            # Prediction from the previous sample, with the process noise of this interval
            if k > 1
                Δt = s.t[k] - s.t[k-1]
                Q  = process_noise_covariance(m, LLPF.state(f), s.u[k-1], p, Δt)
                LLPF.predict!(f, (u = s.u[k-1], Δt = Δt), p, s.t[k-1]; R1 = Q)
            end

            # Correction with the observed outputs of sample k
            obs = .!isnan.(s.y[k])
            if any(obs)
                o      = SVector{count(obs)}(findall(obs))
                c      = LLPF.correct!(f, model_of(obs), nothing, s.y[k][o], p, s.t[k])
                nll[k] = -c.ll
                if store
                    innovation[k]    = all_outputs(c.e, o, Val(NY), T)
                    innovation_sd[k] = all_outputs(sqrt.(diag(c.S)), o, Val(NY), T)
                end
            elseif store
                innovation[k]    = all_outputs((), (), Val(NY), T)           # nothing observed: all NaN
                innovation_sd[k] = innovation[k]
            end

            # Stop at the first value that is not finite
            x = LLPF.state(f)
            P = LLPF.covariance(f)
            if !(all(isfinite, x) && all(isfinite, P) && isfinite(nll[k]))
                return fail
            end
            if store
                x_post[k] = x
            end
        end
    catch e
        # A failed Cholesky factorization ends the filter like a non-finite value; other errors are real
        cholesky_failed = e isa PosDefException || (e isa ErrorException && occursin("Cholesky", e.msg))
        if !cholesky_failed
            rethrow()
        end
        return fail
    end
    return (nll = nll, ok = true, x_post = x_post, innovation = innovation, innovation_sd = innovation_sd)
end

"""
    llpf_segment_nll(m, p, s; filter = :ukf, hmax, burn = 0) -> Real

NLL of segment `s` with `llpf`, without its first `burn` samples (as `segment_nll`).
"""
function llpf_segment_nll(m::SDEModel, p, s::Segment; filter = :ukf, hmax, burn = 0)
    r = llpf(m, p, s; filter, hmax)
    if !r.ok
        return r.nll[1]                                         # Inf: the filter broke down
    end
    return sum(@view r.nll[burn+1:end]; init = zero(eltype(r.nll)))
end
