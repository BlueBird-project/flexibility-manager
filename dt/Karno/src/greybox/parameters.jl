# Parameter table: every model constant is a `Par`, fixed or fitted, collected in a `ParSet`.
#
# Two scales are used for a fitted parameter θ with bounds [lo, hi]:
#   θ  natural value (what the model sees)
#   φ  estimation scale: φ = log θ when lo > 0, else φ = θ. The optimizer works here, inside the box
#      [φ(lo), φ(hi)]; standard errors and the Hessian live here too.
#
# Sections: 1. one parameter   2. the table   3. the estimation scale φ   4. changing a table
#           5. printing, saving and loading

export Par, ParSet, parvalues, fitted_names, set_values, set_fit, phi_of, phi_bounds, values_from_phi, from_phi,
       at_bound, save_pars, load_values


## 1. One parameter
"""
    Par(name, value, lower, upper, fit, unit = "", info = "")

One model constant.

- `value`: the value used when `fit = false`, the start value when `fit = true`.
- `lower`, `upper`: bounds, used only when the parameter is fitted. With `lower > 0` the parameter is
  estimated on the log scale (relative steps, relative standard errors).
- `unit`, `info`: free text for the printed table.

# Example
```julia
Par(:V_b, 0.34, 0.03, 1.2, true, "m³", "stirred layer at the bottom port")
```
"""
struct Par
    name::Symbol
    value::Float64
    lower::Float64
    upper::Float64
    fit::Bool
    unit::String
    info::String

    function Par(name, value, lower, upper, fit, unit = "", info = "")
        # The bounds matter only for a fitted parameter
        if fit && !(lower <= value <= upper)
            error("Par $name: start value $value outside [$lower, $upper]")
        end
        if fit && !(lower < upper)
            error("Par $name: lower bound must be below upper bound")
        end
        return new(Symbol(name), value, lower, upper, fit, unit, info)
    end
end


## 2. The table
"""
    ParSet(pars::Vector{Par})

The full parameter table of a model (fixed and fitted). Names must be unique.

Use `parvalues(ps)` to get a `NamedTuple` (`p.V_b`, ...) for the model functions, `set_fit` to move
parameters between fixed and fitted, `set_values` to load values (e.g. from an earlier fit).
"""
struct ParSet
    pars::Vector{Par}

    function ParSet(pars::Vector{Par})
        all_names = [p.name for p in pars]
        if length(unique(all_names)) != length(all_names)
            duplicates = all_names[findall(n -> count(==(n), all_names) > 1, all_names)]
            error("ParSet: duplicate names $(duplicates)")
        end
        return new(pars)
    end
end

Base.names(ps::ParSet)                  = [p.name for p in ps.pars]
Base.getindex(ps::ParSet, name::Symbol) = ps.pars[findfirst(p -> p.name == name, ps.pars)]
Base.length(ps::ParSet)                 = length(ps.pars)

"Names of the fitted parameters, in table order."
fitted_names(ps::ParSet) = [p.name for p in ps.pars if p.fit]

"""
    parvalues(ps) -> NamedTuple

All parameter values (`Float64`) by name, e.g. `p = parvalues(ps); p.V_b`.
"""
function parvalues(ps::ParSet)
    par_names  = Tuple(names(ps))
    par_values = Tuple(p.value for p in ps.pars)
    return NamedTuple{par_names}(par_values)
end


## 3. The estimation scale φ
"`true` when the parameter is estimated on the log scale (lower bound > 0)."
is_log_scale(p::Par) = p.lower > 0

"φ of a natural value θ: log θ on the log scale, else θ."
phi_value(p::Par, θ) = is_log_scale(p) ? log(θ) : θ

"θ of an estimation-scale value φ: exp φ on the log scale, else φ."
theta_value(p::Par, φ) = is_log_scale(p) ? exp(φ) : φ

"""
    phi_of(ps) -> Vector

Fitted parameters on the estimation scale φ (log θ when lower > 0).
"""
phi_of(ps::ParSet) = [phi_value(p, p.value) for p in ps.pars if p.fit]

"""
    phi_bounds(ps) -> (lo, hi)

Bounds of the fitted parameters on the φ scale (the box of the optimizer).
"""
function phi_bounds(ps::ParSet)
    lo = [phi_value(p, p.lower) for p in ps.pars if p.fit]
    hi = [phi_value(p, p.upper) for p in ps.pars if p.fit]
    return lo, hi
end

"""
    values_from_phi(ps, φ) -> NamedTuple

All parameter values with the fitted ones taken from `φ` (estimation scale). The element type follows
`φ`, so ForwardDiff dual numbers pass through to the model.
"""
function values_from_phi(ps::ParSet, φ::AbstractVector{T}) where {T}
    par_values = Vector{T}(undef, length(ps))
    j = 0                                           # fitted parameters read from φ so far
    for (i, p) in enumerate(ps.pars)
        if p.fit
            j += 1
            par_values[i] = theta_value(p, φ[j])    # fitted: from φ
        else
            par_values[i] = T(p.value)              # fixed: its value, in the number type of φ
        end
    end
    if j != length(φ)
        error("values_from_phi: $(length(φ)) values for $j fitted parameters")
    end
    return NamedTuple{Tuple(names(ps))}(Tuple(par_values))
end

"""
    from_phi(ps, φ) -> ParSet

A copy of `ps` with the fitted values taken from `φ` (estimation scale). θ = exp(φ) is clamped to
[lower, upper] against rounding (exp(log(hi)) can be one ulp above hi).
"""
function from_phi(ps::ParSet, φ)
    pars = Par[]
    j = 0                                           # fitted parameters read from φ so far
    for p in ps.pars
        if p.fit
            j += 1
            θ = clamp(theta_value(p, φ[j]), p.lower, p.upper)
            push!(pars, Par(p.name, θ, p.lower, p.upper, true, p.unit, p.info))
        else
            push!(pars, p)
        end
    end
    return ParSet(pars)
end


## 4. Changing a table
"""
    set_values(ps, vals; clamp_to_bounds = true, verbose = true) -> ParSet

A copy of `ps` with values replaced from `vals` (`Dict` or `NamedTuple` name => value). Names in
`vals` that are not in `ps` are ignored. Fitted start values outside the bounds are clamped to them
(with `clamp_to_bounds = false` they raise an error instead). `verbose` prints how many values were
set and the names that were not.
"""
function set_values(ps::ParSet, vals; clamp_to_bounds = true, verbose = true)
    # name => value, whatever the key type (Symbol or String) and the number type
    new_values = Dict(Symbol(k) => Float64(v) for (k, v) in pairs(vals))

    pars = Par[]
    for p in ps.pars
        if !haskey(new_values, p.name)
            push!(pars, p)                          # not in vals: unchanged
            continue
        end
        v = new_values[p.name]
        if p.fit && clamp_to_bounds
            v = clamp(v, p.lower, p.upper)          # a start value must lie inside the bounds
        end
        push!(pars, Par(p.name, v, p.lower, p.upper, p.fit, p.unit, p.info))
    end

    if verbose
        n_set   = count(n -> haskey(new_values, n), names(ps))
        not_set = filter(n -> !haskey(new_values, n), names(ps))
        println("set_values: ", n_set, " of ", length(ps), " values set; not set: ", join(not_set, ", "))
    end
    return ParSet(pars)
end

"""
    set_fit(ps, names...; fit = true) -> ParSet

A copy of `ps` with the listed parameters made fitted (`fit = true`) or fixed (`fit = false`).
"""
function set_fit(ps::ParSet, nms::Symbol...; fit = true)
    for n in nms
        if !(n in names(ps))
            error("set_fit: no parameter $n")
        end
    end

    pars = Par[]
    for p in ps.pars
        if p.name in nms
            push!(pars, Par(p.name, p.value, p.lower, p.upper, fit, p.unit, p.info))
        else
            push!(pars, p)
        end
    end
    return ParSet(pars)
end

"""
    at_bound(ps; rtol = 1e-3) -> Vector{Symbol}

Fitted parameters within `rtol` (fraction of the φ range) of a bound.
"""
function at_bound(ps::ParSet; rtol = 1e-3)
    out = Symbol[]
    for p in ps.pars
        if !p.fit
            continue
        end
        φ    = phi_value(p, p.value)
        φ_lo = phi_value(p, p.lower)
        φ_hi = phi_value(p, p.upper)
        distance = min(φ - φ_lo, φ_hi - φ)          # to the nearest bound, on the φ scale
        if distance < rtol * (φ_hi - φ_lo)
            push!(out, p.name)
        end
    end
    return out
end


## 5. Printing, saving and loading
function Base.show(io::IO, ::MIME"text/plain", ps::ParSet)
    @printf(io, "%-10s %11s %9s %9s  %-5s %-8s %s\n", "name", "value", "lower", "upper", "fit", "unit", "meaning")
    for p in ps.pars
        lower  = p.fit ? @sprintf("%.3g", p.lower) : ""      # bounds are shown for fitted parameters only
        upper  = p.fit ? @sprintf("%.3g", p.upper) : ""
        status = p.fit ? "fit" : "fixed"
        @printf(io, "%-10s %11.5g %9s %9s  %-5s %-8s %s\n", p.name, p.value, lower, upper, status, p.unit, p.info)
    end
    n_fit   = count(p -> p.fit, ps.pars)
    n_fixed = count(p -> !p.fit, ps.pars)
    print(io, n_fit, " fitted, ", n_fixed, " fixed")
end

"""
    save_pars(path, ps)

Write the table as CSV (name, value, lower, upper, fit, unit, info). `load_values(path)` reads it back.
"""
function save_pars(path, ps::ParSet)
    mkpath(dirname(path))
    open(path, "w") do io
        println(io, "name,value,lower,upper,fit,unit,info")
        for p in ps.pars
            fields = [p.name, repr(p.value), repr(p.lower), repr(p.upper), p.fit, "\"$(p.unit)\"", "\"$(p.info)\""]
            println(io, join(fields, ","))
        end
    end
    return path
end

"""
    load_values(path) -> Dict{Symbol,Float64}

Name => value from a CSV whose first two columns are name and value (written by `save_pars`, or by
R `write.csv(data.frame(name, value))`). Use with `set_values`.
"""
function load_values(path)
    loaded = Dict{Symbol,Float64}()
    for (i, line) in enumerate(eachline(path))
        if i == 1
            continue                                # header
        end
        fields = split(line, ',')
        name   = Symbol(strip(fields[1], '"'))
        loaded[name] = parse(Float64, strip(fields[2], '"'))
    end
    return loaded
end
