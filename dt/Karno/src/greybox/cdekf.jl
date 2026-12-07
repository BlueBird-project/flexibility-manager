# Continuous-discrete extended Kalman filter: the same algorithm as ctsmTMB (method = "ekf", ode.solver = "rk4").
#
#   model:         dx = f(x, u, p) dt + diag(σx) dw        y_k = h(x_k, p) + ε_k,  ε_k ~ N(0, diag(σy²))
#
#   between samples (time update), RK4 on the first two moments; the input u(t) is held at its value at
#   the interval start (inputs = :hold, as the ctsmTMB C++ filter used by the R fits) or interpolated
#   linearly to the next sample (inputs = :linear, as the ctsmTMB R-level filter and estimator):
#       dx̂/dt = f(x̂, u(t), p)
#       dP/dt = A P + P Aᵀ + Q,      A = ∂f/∂x at x̂ (ForwardDiff),  Q = diag(σx²)
#   at a sample (data update), only the observed outputs (y not NaN):
#       e = y − h(x̂),  C = ∂h/∂x,  S = C P Cᵀ + diag(σy²)
#       K = P Cᵀ S⁻¹,  x̂⁺ = x̂ + K e,  P⁺ = (I − K C) P (I − K C)ᵀ + K diag(σy²) Kᵀ   (Joseph form)
#       NLL_k = ½ (log det S + eᵀ S⁻¹ e + m log 2π),  m = number of observed outputs
#
# Missing outputs: their row of C and their entry of e are set to zero and their noise variance to 1.
# S is then block diagonal [S_obs 0; 0 I]: log det, eᵀS⁻¹e, K and P⁺ are exactly those of the reduced
# update (ctsmTMB removes the rows instead), and all arrays keep a fixed size.
#
# Sections: 1. model and data   2. time update   3. data update   4. the filter

export SDEModel, Segment, ekf, segment_nll


## 1. Model and data
"""
    SDEModel(f, h, σx, σy)

A model for the filter.

- `f(x, u, p) -> SVector`: drift dx/dt (x: state `SVector`, u: input `SVector`, p: parameters)
- `h(x, p) -> SVector`: noise-free outputs
- `σx(p) -> SVector`: diffusion standard deviation of each state, dx = f dt + diag(σx) dw
- `σy(p) -> SVector`: standard deviation of the observation noise of each output

`p` is passed through untouched (in this package a `NamedTuple` from `parvalues`).
"""
struct SDEModel{F,H,SX,SY}
    f::F
    h::H
    σx::SX
    σy::SY
end

"""
    Segment(t, u, y, x0, P0, idx)

One stretch of consecutive samples, filtered on its own.

- `t`: sample times [h]
- `u`: inputs at the sample times (`SVector`s); between two samples see `inputs` in `ekf`
- `y`: observations (`SVector`s), `NaN` = missing
- `x0`, `P0`: prior mean and covariance of the state at `t[1]`
- `idx`: positions of the samples in the full data set (bookkeeping only)
"""
struct Segment{NX,NU,NY,L}
    t::Vector{Float64}
    u::Vector{SVector{NU,Float64}}
    y::Vector{SVector{NY,Float64}}
    x0::SVector{NX,Float64}
    P0::SMatrix{NX,NX,Float64,L}
    idx::UnitRange{Int}
end

Base.length(s::Segment) = length(s.t)


## 2. Time update: RK4 on the mean and the covariance
"""
    n_substeps(Δt, hmax) -> Int

Number of RK4 sub-steps over Δt with steps of at most `hmax`. ctsmTMB rule: the ratio Δt/hmax is
rounded down when it is within 0.001 of an integer, else rounded up.
"""
function n_substeps(Δt, hmax)
    if Δt <= hmax
        return 1
    end
    r = Δt / hmax
    if r - floor(r) > 0.001
        return ceil(Int, r)
    else
        return floor(Int, r)
    end
end

"""
    input_increment(u0, u1, n, inputs)

Change of the input per sub-step: 0 when the input is held at `u0` (`:hold`), or the linear step from
`u0` to `u1` in `n` sub-steps (`:linear`).
"""
function input_increment(u0, u1, n, inputs)
    if inputs === :hold
        return zero(u0)
    elseif inputs === :linear
        return (u1 - u0) / n
    else
        error("inputs must be :hold or :linear")
    end
end

"Right-hand side of the moment equations: dx̂/dt = f(x̂, u, p) and dP/dt = A P + P Aᵀ + Q."
@inline function moment_derivatives(m::SDEModel, x, P, u, p, Q)
    dx = m.f(x, u, p)
    A  = ForwardDiff.jacobian(z -> m.f(z, u, p), x)             # ∂f/∂x at x̂
    AP = A * P
    dP = AP + AP' + Q
    return dx, dP
end

"One RK4 step of length `h` for (x̂, P); the input goes from `u` to `u + du` over the step."
@inline function rk4_moments(m::SDEModel, x, P, u, du, p, Q, h)
    u_mid  = u + du / 2                                         # input at the middle of the step
    k1, c1 = moment_derivatives(m, x, P, u, p, Q)
    k2, c2 = moment_derivatives(m, x + h / 2 * k1, P + h / 2 * c1, u_mid, p, Q)
    k3, c3 = moment_derivatives(m, x + h / 2 * k2, P + h / 2 * c2, u_mid, p, Q)
    k4, c4 = moment_derivatives(m, x + h * k3, P + h * c3, u + du, p, Q)
    x_next = x + h / 6 * (k1 + 2k2 + 2k3 + k4)
    P_next = P + h / 6 * (c1 + 2c2 + 2c3 + c4)
    return x_next, P_next
end

"Time update from one sample (input `u0`) to the next (input `u1`), `Δt` apart."
function ekf_predict(m::SDEModel, x, P, u0, u1, p, Q, Δt, hmax, inputs)
    n  = n_substeps(Δt, hmax)
    h  = Δt / n                                                 # sub-step length
    du = input_increment(u0, u1, n, inputs)
    u  = u0
    for _ in 1:n
        x, P = rk4_moments(m, x, P, u, du, p, Q, h)
        u    = u + du
    end
    return x, P
end


## 3. Data update
"""
    ekf_update(m, x, P, y, p, R) -> (x⁺, P⁺, NLL_k, ok, e, S)

Data update with the observed entries of `y` (`R`: observation variances). `ok = false` when the
innovation covariance is not positive definite or the NLL is not finite. `e`, `S`: the innovation and
its covariance (entries of missing outputs: e = 0, a row and column of the identity in S).
"""
function ekf_update(m::SDEModel, x, P, y, p, R)
    T   = eltype(x)
    obs = .!isnan.(y)                                           # observed outputs of this sample

    # Innovation and its covariance: the rows of the missing outputs are 0, their noise variance 1
    ŷ = m.h(x, p)
    C = ForwardDiff.jacobian(z -> m.h(z, p), x) .* obs
    e = ifelse.(obs, y - ŷ, zero(T))
    V = diagm(ifelse.(obs, R, one(T)))
    S = C * P * C' + V

    S_chol = cholesky(Symmetric(S); check = false)
    if !issuccess(S_chol)
        return x, P, T(Inf), false, e, S
    end

    # Gain and Joseph-form update
    K     = (S_chol \ (C * P))'                                 # K = P Cᵀ S⁻¹
    I_KC  = I - K * C
    x_new = x + K * e
    P_new = I_KC * P * I_KC' + K * V * K'

    # NLL of this sample: ½ (log det S + eᵀ S⁻¹ e + m log 2π)
    logdet_S = 2 * sum(log, diag(S_chol.U))
    nll      = (logdet_S + dot(e, S_chol \ e) + count(obs) * log(2π)) / 2
    return x_new, P_new, nll, isfinite(nll), e, S
end


## 4. The filter
"Result of `ekf` when the filter breaks down: every NLL contribution is `Inf`."
function ekf_failure(T, N, x_prior, x_post, P_post, innovation, innovation_sd)
    return (nll = fill(T(Inf), N), ok = false, x_prior = x_prior, x_post = x_post, P_post = P_post,
            innovation = innovation, innovation_sd = innovation_sd)
end

"""
    ekf(m, p, s::Segment; hmax, inputs = :hold, store = false)
        -> (nll, ok, x_prior, x_post, P_post, innovation, innovation_sd)

Run the continuous-discrete EKF over one segment.

- `nll`: vector of the NLL contribution of each sample (0 where nothing is observed)
- `ok`: `false` if the filter broke down (prior covariance with a negative or non-finite diagonal, or
  an innovation covariance that is not positive definite, as in the R scripts); `nll` is then `Inf`
- `x_prior`, `x_post`, `P_post`: stored only with `store = true` (else empty)
- `innovation`, `innovation_sd`: stored only with `store = true` (else empty): per sample, the one-step
  prediction error e = y − h(x̂_{k|k−1}) and its standard deviation √S_ii (S = C P Cᵀ + diag(σy²)),
  `NaN` for the missing outputs
- `hmax`: longest RK4 sub-step [h]; each sample interval is cut into equal sub-steps no longer than this
- `inputs`: `:hold` (input constant over each interval at its value at the interval start) or `:linear`

The element type follows the parameters, so ForwardDiff gradients w.r.t. `p` work through it.

# Example
```julia
r = ekf(tank_sde(model), parvalues(ps), segs[1]; hmax = 5/60/20, store = true)
sum(r.nll), r.x_post[end]          # NLL of the segment, filtered state at its last sample
```
"""
function ekf(m::SDEModel, p, s::Segment{NX,NU,NY}; hmax, inputs = :hold, store = false) where {NX,NU,NY}
    # Noise
    σx = m.σx(p)
    σy = m.σy(p)
    T  = promote_type(eltype(σx), eltype(σy))                   # Float64, or a Dual number in a gradient
    Q  = diagm(σx .^ 2)                                         # diffusion covariance
    R  = σy .^ 2                                                # observation variances

    # Prior at the first sample
    x = SVector{NX,T}(s.x0)
    P = SMatrix{NX,NX,T}(s.P0)

    # Results
    N             = length(s)
    nll           = zeros(T, N)
    x_prior       = SVector{NX,T}[]
    x_post        = SVector{NX,T}[]
    P_post        = SMatrix{NX,NX,T}[]
    innovation    = SVector{NY,T}[]
    innovation_sd = SVector{NY,T}[]

    for k in 1:N
        # Time update from the previous sample
        if k > 1
            x, P = ekf_predict(m, x, P, s.u[k-1], s.u[k], p, Q, s.t[k] - s.t[k-1], hmax, inputs)
            valid = all(isfinite, x) && all(isfinite, P) && minimum(diag(P)) >= 0
            if !valid
                return ekf_failure(T, N, x_prior, x_post, P_post, innovation, innovation_sd)
            end
        end
        if store
            push!(x_prior, x)
        end

        # Data update
        x, P, nll[k], good, e, S = ekf_update(m, x, P, s.y[k], p, R)
        if !good
            return ekf_failure(T, N, x_prior, x_post, P_post, innovation, innovation_sd)
        end
        if store
            observed = .!isnan.(s.y[k])
            push!(x_post, x)
            push!(P_post, P)
            push!(innovation, ifelse.(observed, e, T(NaN)))                 # NaN for the missing outputs
            push!(innovation_sd, ifelse.(observed, sqrt.(diag(S)), T(NaN)))
        end
    end
    return (nll = nll, ok = true, x_prior = x_prior, x_post = x_post, P_post = P_post,
            innovation = innovation, innovation_sd = innovation_sd)
end

"""
    segment_nll(m, p, s; hmax, inputs = :hold, burn = 0)

NLL of one segment without its first `burn` samples: the filter runs through them (to forget the
guessed initial state) but they do not enter the likelihood.
"""
function segment_nll(m::SDEModel, p, s::Segment; hmax, inputs = :hold, burn = 0)
    r = ekf(m, p, s; hmax, inputs)
    if !r.ok
        return r.nll[1]                                         # Inf: the filter broke down
    end
    return sum(@view r.nll[burn+1:end]; init = zero(eltype(r.nll)))
end
