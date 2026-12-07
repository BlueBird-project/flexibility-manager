# Tests of the building blocks against results known exactly. Run: julia --project=. scripts/test_greybox.jl

## Setup
import Pkg; Pkg.activate(joinpath(@__DIR__, ".."))
using LinearAlgebra, StaticArrays, Printf, Random
include(joinpath(@__DIR__, "../src/GreyBox.jl")); include(joinpath(@__DIR__, "../src/Karno.jl"))
using .GreyBox, .Karno
include(joinpath(@__DIR__, "tank_parameters.jl"))

## 1. Filter: linear SDE against the exact discrete-time Kalman filter
# dx = (A x + B u) dt + diag(σx) dw,  y = C x + ε. With the input held over each interval the exact
# discretization is x⁺ = Φ x + Γ u + w:  Φ = e^{AΔ}, Γ = A⁻¹(Φ − I)B, Cov(w) = Qd from Van Loan:
# exp([−A Q; 0 Aᵀ]Δ) = [· F12; 0 F22] → Φ = F22ᵀ, Qd = Φ F12. Missing outputs are dropped from the update.
A = @SMatrix [-3.0 1.0; 0.5 -8.0]; B = @SMatrix [1.0; 2.0;;]; C = @SMatrix [1.0 0.0; 1.0 1.0]
σx = SVector(0.7, 1.3); σy = SVector(0.2, 0.4); Δ = 1 / 12; N = 200
lin = SDEModel((x, u, p) -> A * x + B * u, (x, p) -> C * x, p -> σx, p -> σy)
Random.seed!(1)
u = [SVector(sin(k / 10)) for k in 1:N]
y = [SVector(randn(), randn()) for k in 1:N]
for k in 1:N; k % 3 == 0 && (y[k] = SVector(y[k][1], NaN)); k % 7 == 0 && (y[k] = SVector(NaN, NaN)); end
x0 = SVector(0.3, -0.2); P0 = SMatrix{2,2}([0.5 0.1; 0.1 0.8])
seg = Segment(collect((0:N-1) * Δ), u, y, x0, P0, 1:N)
nll_cd(n) = sum(ekf(lin, nothing, seg; hmax = Δ / n).nll)          # RK4 with n sub-steps per sample

E = exp([-Matrix(A) Diagonal(σx .^ 2); zeros(2, 2) Matrix(A')] * Δ)
Φ = E[3:4, 3:4]'; Qd = Φ * E[1:2, 3:4]; Γ = A \ (Φ - I) * B
x = Vector(x0); P = Matrix(P0); nll_ex = 0.0
for k in 1:N
    if k > 1; global x = Φ * x + Γ * u[k-1]; global P = Φ * P * Φ' + Qd; end
    o = findall(!isnan, y[k]); isempty(o) && continue
    Co = C[o, :]; S = Co * P * Co' + Diagonal(σy[o] .^ 2); e = y[k][o] - Co * x; K = P * Co' / S
    global nll_ex += (logdet(S) + e' * (S \ e) + length(o) * log(2π)) / 2
    global x = x + K * e; global P = (I - K * Co) * P
end
for n in (20, 200)    # the RK4 error falls as n⁻⁴: any difference left over would be a mistake in the filter
    @printf("linear SDE, %3d sub-steps: NLL continuous-discrete EKF %.10f, exact Kalman filter %.10f, difference %.1e\n", n, nll_cd(n), nll_ex, nll_cd(n) - nll_ex)
end

## 2. Tank: no heat source in the equations (everything at one temperature → all temperature rates 0)
p = parvalues(TANK_PARAMETERS)
for (nh, nc) in ((1, 1), (2, 1), (1, 3), (3, 4))
    m = TankModel(n_hot = nh, n_cold = nc, thickness = true, bypass = true)
    s0 = SVector{5 + nh + nc + 1}([0.4; fill(30.0, nh + nc + 4); log(0.1)])
    u0 = SVector(2.0, 30.0, 10.0, 30.0, 1.5, 0.7, 1.0); pp = merge(p, (T_amb = 30.0,))
    dT = Karno.drift(m, s0, u0, pp)[2:end-1]
    @printf("n_hot %d, n_cold %d: max |dT/dt| at uniform temperature %.1e\n", nh, nc, maximum(abs, dT))
end

## 3. Tank: layers split seamlessly. Equal layer temperatures → the volume-weighted mean rate of the hot
# (cold) layers equals the rate of the single hot (cold) layer, and every other state rate is the same.
m1 = TankModel(n_hot = 1, n_cold = 1, thickness = true)
for (nh, nc) in ((2, 1), (1, 3), (4, 5))
    mn = TankModel(n_hot = nh, n_cold = nc, thickness = true)
    for xf in (-0.2, 0.3, 0.9, 1.2), (H, Tsup) in ((0.0, 30.0), (2.8, 38.0), (4.0, 33.0))
        s1 = SVector(xf, 34.0, 27.0, 26.0, 35.0, 25.0, 26.5, log(0.12))
        sn = SVector{5 + nh + nc + 1}([xf; fill(34.0, nh); fill(27.0, nc); 26.0; 35.0; 25.0; 26.5; log(0.12)])
        u0 = SVector(H, Tsup, 12.0, 24.0, 1.5, min(H / 2.85, 1), H)
        f1 = Karno.drift(m1, s1, u0, p); fn = Karno.drift(mn, sn, u0, p)
        err = max(abs(f1[1] - fn[1]), abs(f1[2] - sum(fn[2:1+nh]) / nh), abs(f1[3] - sum(fn[2+nh:1+nh+nc]) / nc),
                  maximum(abs, f1[4:end] - fn[2+nh+nc:end]))
        err < 1e-10 || @printf("  MISMATCH n_hot %d n_cold %d x %.1f H %.1f: %.2e\n", nh, nc, xf, H, err)
    end
    @printf("n_hot %d, n_cold %d: layered rates consistent with the 1-layer model (checked 12 operating points)\n", nh, nc)
end

## 4. Fit and identifiability: data simulated exactly from the linear SDE of block 1 (a = 3, s1 = 0.7,
# sy1 = 0.2, sy2 = 0.4). The estimates must lie within about 2 standard errors of the truth. The upper
# bound of sy2 is set below its true value: the fit must stop on that bound and leave it out of the Hessian.
lin4 = SDEModel((x, u, p) -> SMatrix{2,2}(-p.a, 0.5, 1.0, -8.0) * x + B * u, (x, p) -> C * x,   # A = [−a 1; 0.5 −8]
                p -> SVector(p.s1, 1.3), p -> SVector(p.sy1, p.sy2))
function simulate(N)                     # x⁺ = Φ x + Γ u + w, w ~ N(0, Qd);  y = C x + ε
    L = cholesky(Symmetric(Qd)).L; x = Vector(x0); us = [SVector(sin(k / 10)) for k in 1:N]; ys = SVector{2,Float64}[]
    for k in 1:N
        k > 1 && (x = Φ * x + Γ * us[k-1] + L * randn(2))
        push!(ys, SVector{2}(C * x + [0.2, 0.4] .* randn(2)))
    end
    Segment(collect((0:N-1) * Δ), us, ys, x0, P0, 1:N)
end
Random.seed!(2)
truth = (a = 3.0, s1 = 0.7, sy1 = 0.2, sy2 = 0.4)
ps4 = ParSet([Par(:a, 2.0, 0.5, 10.0, true), Par(:s1, 0.3, 0.01, 5.0, true), Par(:sy1, 0.5, 0.01, 2.0, true), Par(:sy2, 0.2, 0.01, 0.3, true)])
prob4 = Problem(lin4, [simulate(5000)]; hmax = Δ / 20)
ps4_hat, _, msg4 = fit(prob4, ps4)
idf4 = identifiability(prob4, ps4_hat)
for (j, q) in enumerate(idf4.names)
    @printf("%-4s true %.3f  estimate %.4f  (%+.1f se)\n", q, truth[q], ps4_hat[q].value, (log(ps4_hat[q].value) - log(truth[q])) / idf4.se[j])
end
println("sy2 stopped on its upper bound 0.3: ", :sy2 in at_bound(ps4_hat))

## 5. Filters of LowLevelParticleFilters.jl (llpf): on the linear SDE of block 1 the process noise of
# llpf is the exact Qd of the discretization, so the UKF and the iterated EKF must give the exact Kalman
# filter NLL of block 1 (same partially missing outputs). Then the fit of block 4 with the UKF.
for flt in (:ukf, :iekf)
    v = sum(llpf(lin, nothing, seg; filter = flt, hmax = Δ / 200).nll)
    @printf("linear SDE, %-4s: NLL %.10f, exact Kalman filter %.10f, difference %.1e\n", flt, v, nll_ex, v - nll_ex)
end
ps5_hat, _, _ = fit(Problem(lin4, prob4.segs; hmax = Δ / 20, filter = :ukf), ps4)
for q in (:a, :s1, :sy1); @printf("UKF fit: %-4s true %.3f  estimate %.4f (EKF fit %.4f)\n", q, truth[q], ps5_hat[q].value, ps4_hat[q].value); end
