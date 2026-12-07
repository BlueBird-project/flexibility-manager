# Plans of charges and their shooting mesh. A plan (`Schedule`) is a sequence of arcs over the horizon, alternately
# running (a charge of the priority heat pump) and off, cut at the switch times τ; each charge has its SP_PAC. The number
# of charges and the on/off order are fixed in one NLP solve; the functions here change them between solves.
#
# Sections: 1. schedules   2. the shooting mesh   3. editing a schedule

export Schedule, n_arcs, n_charges, n_starts, arc_on, Mesh, n_intervals, shift_schedule, add_charge, drop_charge,
       charge_to_drop, can_add_charge

const L_TARGET = (on = 7.5 / 60, off = 15 / 60)                     # shooting-interval length when meshing [h]
const L_MAX    = (on = 15 / 60, off = 30 / 60)                      # longest interval: RK4 sub-steps ≤ 15 s running, ≤ 30 s off
const D_MIN    = 10 / 60                                            # default shortest inner arc [h]
const NEW_CHARGE = (length = 40 / 60, P = 40.0)                     # a charge put in by `add_charge`: 40 min at 40 °C


## 1. Schedules
"""
    Schedule(on0, τ, P)

A plan of the priority heat pump over a horizon: arcs [τ_{a−1}, τ_a], a = 1 … A (τ_0 = 0, τ_A = the horizon end; in the
vector, τ[a] is τ_{a−1}), alternately running and off, the first one running if `on0`. P[c] is the SP_PAC of the c-th
running arc (c = 1 … C); while it runs SP_stock = SP_PAC = P[c]. Which machine runs is the PLC's priority at each moment
(`Forecast.G`).
"""
struct Schedule
    on0::Bool
    τ::Vector{Float64}
    P::Vector{Float64}
end

"Number of arcs of a schedule."
n_arcs(sc::Schedule) = length(sc.τ) - 1

"Number of charges of a schedule."
n_charges(sc::Schedule) = length(sc.P)

"Number of charges that start inside the horizon (a charge running at the origin has started already)."
n_starts(sc::Schedule) = length(sc.P) - (sc.on0 ? 1 : 0)

"Arc a runs: arc 1 runs iff on0, then they alternate."
arc_on(on0::Bool, a::Int) = isodd(a) == on0

"Index of the charge of the running arc a: the number of running arcs up to a."
charge_of_arc(sc::Schedule, a::Int) = count(x -> arc_on(sc.on0, x), 1:a)


## 2. The shooting mesh
"""
    Mesh(sc)

The shooting intervals of a schedule: K_a = max(2, ⌈length_a / L_TARGET⌉) equal intervals per arc a (L_TARGET = 7.5 min
running, 15 min off). Per arc: `K`; `first`, the global index of its first interval (0-based; its first node has the same
index); `charge`, the index into P (0 when off); `reset`, a start inside the horizon (Q starts at Q_0); `D_max` = K_a·L_MAX,
the longest the arc can get on this mesh. Per interval j (1-based vectors): `arc` and `loc` (0-based position in the arc).
"""
struct Mesh
    K::Vector{Int}
    first::Vector{Int}
    charge::Vector{Int}
    reset::Vector{Bool}
    D_max::Vector{Float64}
    arc::Vector{Int}
    loc::Vector{Int}
end

function Mesh(sc::Schedule)
    K, first, charge, reset, D_max, arc, loc = Int[], Int[], Int[], Bool[], Float64[], Int[], Int[]
    n_int = 0                                                       # intervals so far
    c     = 0                                                       # charges so far
    for a in 1:n_arcs(sc)
        on  = arc_on(sc.on0, a)
        K_a = max(2, ceil(Int, (sc.τ[a+1] - sc.τ[a]) / (on ? L_TARGET.on : L_TARGET.off)))
        c  += on ? 1 : 0
        push!(K, K_a)
        push!(first, n_int)
        push!(charge, on ? c : 0)
        push!(reset, on && !(a == 1 && sc.on0))                     # the charge running at the origin keeps its Q
        push!(D_max, K_a * (on ? L_MAX.on : L_MAX.off))
        append!(arc, fill(a, K_a))
        append!(loc, 0:K_a-1)
        n_int += K_a
    end
    @assert c == n_charges(sc) "Schedule: $(n_charges(sc)) SP_PAC values for $c charges"
    return Mesh(K, first, charge, reset, D_max, arc, loc)
end

"Number of shooting intervals of a mesh."
n_intervals(m::Mesh) = length(m.arc)


## 3. Editing a schedule
"""
    shift_schedule(sc, Δ, on_now, P_now, T_end) -> Schedule

The plan `sc` seen Δ h later, as the warm start of the next step: the switch times − Δ, the arcs already over dropped,
the last arc stretched to the new horizon end `T_end`.

If the plant's priority heat pump state `on_now` differs from the plan's at the new origin (the realisation missed or
advanced a switch), a 1-min arc of the plant's state is put in front, so the planned switch is due in 1 min (SP_PAC
`P_now` if that arc runs). If the plan's first arc ends within 2 min anyway, that arc is dropped instead.
"""
function shift_schedule(sc::Schedule, Δ, on_now::Bool, P_now, T_end)
    A     = n_arcs(sc)
    on    = [arc_on(sc.on0, a) for a in 1:A]
    P_arc = Float64[]                                               # SP_PAC of each arc (NaN when off)
    c     = 0
    for a in 1:A
        c += on[a] ? 1 : 0
        push!(P_arc, on[a] ? sc.P[c] : NaN)
    end
    kept = [a for a in 1:A if sc.τ[a+1] - Δ > 1e-6]                 # arcs that end after the new origin
    τ    = [0.0; [sc.τ[a+1] - Δ for a in kept]]
    on_k = on[kept]
    P_k  = P_arc[kept]
    if on_k[1] != on_now
        if τ[2] < 2 / 60 && length(on_k) > 1                        # the plan reaches the plant's state within 2 min
            τ    = [0.0; τ[3:end]]
            on_k = on_k[2:end]
            P_k  = P_k[2:end]
        else                                                        # a 1-min arc of the plant's state in front
            τ    = [0.0; 1 / 60; τ[2:end]]
            on_k = [on_now; on_k]
            P_k  = [on_now ? P_now : NaN; P_k]
        end
    end
    τ[end] = T_end
    return Schedule(on_k[1], τ, P_k[on_k])
end

"""
    drop_charge(sc, c) -> Schedule

The schedule without its charge c: the arcs around it merge into one off-arc (the off-arc before it runs on to the
horizon end if the charge was the last arc).
"""
function drop_charge(sc::Schedule, c::Int)
    a = findall(x -> arc_on(sc.on0, x), 1:n_arcs(sc))[c]            # its arc [τ_{a−1}, τ_a]
    τ = a == n_arcs(sc) ? deleteat!(copy(sc.τ), a) : deleteat!(copy(sc.τ), [a, a + 1])
    return Schedule(sc.on0, τ, deleteat!(copy(sc.P), c))
end

"""
    charge_to_drop(sc) -> Int

The charge to drop first: the shortest one that starts inside the horizon (0 if there is none; the charge running at the
origin is never dropped, it has started already).
"""
function charge_to_drop(sc::Schedule)
    starts = [a for a in 1:n_arcs(sc) if arc_on(sc.on0, a) && !(a == 1 && sc.on0)]
    if isempty(starts)
        return 0
    end
    a = starts[argmin([sc.τ[a+1] - sc.τ[a] for a in starts])]
    return charge_of_arc(sc, a)
end

"""
    can_add_charge(sc, D_min) -> Bool

An off-arc of `sc` is long enough to take a new charge (`NEW_CHARGE.length`) with an off-arc of at least D_min on
each side.
"""
can_add_charge(sc::Schedule, D_min) =
    any(!arc_on(sc.on0, a) && sc.τ[a+1] - sc.τ[a] > NEW_CHARGE.length + 2 * D_min for a in 1:n_arcs(sc))

"""
    add_charge(sc; P_new = NEW_CHARGE.P) -> Schedule

The schedule with a new charge (`NEW_CHARGE.length`, 40 min) in the middle of its longest off-arc, at SP_PAC `P_new`.
Check `can_add_charge` first: the off-arcs left on each side must stay above the shortest arc.
"""
function add_charge(sc::Schedule; P_new = NEW_CHARGE.P)
    offs = [a for a in 1:n_arcs(sc) if !arc_on(sc.on0, a)]
    a    = offs[argmax([sc.τ[a+1] - sc.τ[a] for a in offs])]
    mid  = (sc.τ[a] + sc.τ[a+1]) / 2
    τ    = sort([sc.τ; mid - NEW_CHARGE.length / 2; mid + NEW_CHARGE.length / 2])
    c    = charge_of_arc(sc, a)                                     # charges before it
    return Schedule(sc.on0, τ, insert!(copy(sc.P), c + 1, P_new))
end
