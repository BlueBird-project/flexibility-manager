# The model and data types of the state filter: a stochastic differential equation with noisy observations, and a stretch
# of consecutive samples. Copy of dt/Karno greybox/cdekf.jl, section 1 and `n_substeps` (unchanged).
#
#   model:   dx = f(x, u, p) dt + diag(σx) dw        y_k = h(x_k, p) + ε_k,  ε_k ~ N(0, diag(σy²))
#
# Sections: 1. model and data   2. sub-steps of the mean equation

export SDEModel, Segment


## 1. Model and data
"""
    SDEModel(f, h, σx, σy)

A model for the filter.

- `f(x, u, p) -> SVector`: drift dx/dt (x: state `SVector`, u: input `SVector`, p: parameters)
- `h(x, p) -> SVector`: noise-free outputs
- `σx(p) -> SVector`: diffusion standard deviation of each state, dx = f dt + diag(σx) dw
- `σy(p) -> SVector`: standard deviation of the observation noise of each output

`p` is passed through untouched (here a `NamedTuple` of the parameters of the digital twin file).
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
- `u`: inputs at the sample times (`SVector`s), held over each interval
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


## 2. Sub-steps of the mean equation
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
