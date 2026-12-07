# Local (practical) identifiability from the curvature of the NLL at the estimate.

export identifiability, nll_gradient

"""
    nll_gradient(prob, ps) -> Vector

Exact gradient (ForwardDiff) of the NLL w.r.t. the fitted parameters on their estimation scale φ
(log θ when lower > 0). A fitted parameter with gradient exactly 0 does not enter the likelihood.
"""
nll_gradient(prob::Problem, ps::ParSet) = ForwardDiff.gradient(φ -> nll(prob, values_from_phi(ps, φ)), phi_of(ps))

"""
    identifiability(prob, ps; h = 1e-3, ρmax = 0.95, io = stdout) -> NamedTuple

Practical identifiability of the fitted parameters of `ps` (normally the estimate from `fit`).
Parameters on a bound (`at_bound`) are held there and left out: the NLL is not at a stationary point
in their direction, so the curvature describes the interior parameters only.

Working principle:
1. Hessian `H` of the NLL on the estimation scale φ (log θ when lower > 0), by central differences of
   the exact gradient: `H[:, j] = (∇(φ + h eⱼ) − ∇(φ − h eⱼ)) / 2h`, then symmetrized.
2. Asymptotic covariance `Σ = H⁻¹` (inverse Fisher information at the optimum). Standard error
   `se = √Σⱼⱼ`; on the log scale `se` is about the relative standard error (0.1 = ±10 %). If `H` is
   not positive definite, Σ is the inverse over its positive-curvature directions only (see 4.).
3. Correlations `ρᵢⱼ = Σᵢⱼ / √(Σᵢᵢ Σⱼⱼ)`: |ρ| > `ρmax` means the data cannot separate the pair.
4. Eigen-decomposition of the scaled Hessian `D^{-1/2} H D^{-1/2}` (D = diag H). Eigenvalues near 0
   are parameter combinations the data do not determine; the eigenvector shows which parameters.

Only meaningful at a minimum: a negative eigenvalue is reported.

Returns `(names, φ, H, Σ, se, ρ, λ, V)` for the interior parameters; `λ`, `V` are the eigenvalues and
vectors of the scaled Hessian. Cost: 2 gradients per interior parameter.

# Example
```julia
idf = identifiability(prob, ps_hat)      # prints the table; idf.ρ is the correlation matrix
```
"""
function identifiability(prob::Problem, ps::ParSet; h = 1e-3, ρmax = 0.95, io = stdout)
    # -- Interior parameters: fitted and not on a bound --
    on_bound = at_bound(ps)
    φ_all    = phi_of(ps)
    interior = findall(q -> !(q in on_bound), fitted_names(ps))
    nm       = fitted_names(ps)[interior]
    φ        = φ_all[interior]
    n        = length(interior)
    if !isempty(on_bound)
        println(io, "on a bound, held there and left out: ", join(on_bound, ", "))
    end

    # -- Gradient w.r.t. the interior parameters, the others held at their values --
    function embed(w)                               # the interior values w placed into the full φ
        x = convert(Vector{eltype(w)}, φ_all)
        x[interior] = w
        return x
    end
    gradient_at(v) = ForwardDiff.gradient(w -> nll(prob, values_from_phi(ps, embed(w))), v)

    # -- 1. Hessian by central differences of the gradient, symmetrized --
    H = zeros(n, n)
    for j in 1:n
        e = zeros(n)
        e[j] = h
        H[:, j] = (gradient_at(φ + e) - gradient_at(φ - e)) / (2h)
    end
    H = (H + H') / 2

    # -- 4. Scaled Hessian and its eigen-decomposition --
    d  = sqrt.(abs.(diag(H)))                       # D^{1/2}
    Hs = H ./ (d * d')
    λ, V = eigen(Symmetric(Hs))
    positive_definite = all(>(0), λ)

    # -- 2.–3. Covariance, standard errors, correlations --
    # Σ = H⁻¹ = D^{-1/2} Hs⁻¹ D^{-1/2}, Hs⁻¹ = V Λ⁻¹ Vᵀ. Directions with λ ≤ 0 have no finite variance
    # and are left out, so Σ stays a valid covariance (|ρ| ≤ 1); with H positive definite this is H⁻¹.
    keep = λ .> 0
    Σ  = (V[:, keep] * Diagonal(1 ./ λ[keep]) * V[:, keep]') ./ (d * d')
    se = sqrt.(diag(Σ))
    ρ  = Σ ./ (se * se')

    # -- Printed table --
    if positive_definite
        println(io, "Hessian positive definite.")
    else
        println(io, "Hessian NOT positive definite: not a minimum, or not identifiable (se and ρ from the positive-curvature directions only).")
    end
    @printf(io, "condition number of the scaled Hessian: %.3g\n", maximum(abs, λ) / minimum(abs, λ))
    @printf(io, "%-10s %11s %10s  %s\n", "parameter", "estimate", "se(φ)", "most correlated with")
    for j in 1:n
        r    = copy(ρ[j, :])
        r[j] = 0                                    # leave out the parameter itself
        k    = argmax(abs.(r))
        flag = abs(ρ[j, k]) > ρmax ? "  ← |ρ| > $ρmax" : ""
        @printf(io, "%-10s %11.4g %10.3g  %-10s ρ = %+.3f%s\n", nm[j], ps[nm[j]].value, se[j], nm[k], ρ[j, k], flag)
    end
    println(io, "weakest directions (smallest eigenvalues of the scaled Hessian, main loadings):")
    for i in 1:min(3, n)
        largest  = sortperm(abs.(V[:, i]), rev = true)[1:min(4, n)]     # the (up to) 4 largest loadings
        loadings = join([@sprintf("%+.2f %s", V[k, i], nm[k]) for k in largest], ", ")
        @printf(io, "  λ = %.3g: %s\n", λ[i], loadings)
    end

    return (names = nm, φ = φ, H = H, Σ = Σ, se = se, ρ = ρ, λ = λ, V = V)
end
