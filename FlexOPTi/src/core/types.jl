# TODO : Consider 3 structures MP, MPX, MPY with 
# TODO   respectively the code params, the input (forecasts, digital twin, trading),
# TODO   and the optimization output (control action, state prediction, etc)

# Abstract types for multiple dispatch
abstract type AbstractBuilding end
abstract type AbstractHeatBuilding <: AbstractBuilding end
abstract type AbstractElecBuilding <: AbstractBuilding end

# Define Each pilot 
# Each parameters specific to the pilot could be defined here 
struct Montcada <: AbstractElecBuilding end 
struct Ewh      <: AbstractElecBuilding end
struct Karno    <: AbstractHeatBuilding end 

"""
resolve_building(name::String) -> AbstractBuilding

This function is extended by building modules to create the correct building type.
"""
function resolve_building(name::String)
    resolve_building(Val(Symbol(name)))
end

function resolve_building(::Val{name}) where name
    error("Building '$name' not registered")
end


"""
mutable struct O
        
    O(Hu::Int, Δt::Float64, T::Float64, init_condition::Bool, pilot, ...)

Define code parameters

    - Hu::Int : MPC control horizon in steps, computed from `T` and `Δt` (`Hu = T⋅3600/Δt`)
    - Δt::Float64 : MPC step [s]
    - T::Float64 : MPC control horizon [h]
    - init_condition::Bool : Use explicitely initial conditions
pilot::String : Pilot string identification 
                "EWH", "Montcada", ...
    - soft_temperature::Bool : Relax the temperature bounds into soft constraints,
                penalising violations in the objective instead of forbidding them.
    - slack_penalty::Float64 : Penalty of temperature violation in W/K, multiplied by
                the peak price and Δt in the objective. Must stay well above the
                energy term so comfort is never traded for money.
    - use_pv::Bool : Include the PV production and the rest of the building
                consumption (forecasts) in the grid power balance of the objective.
    - time_limit::Float64 : Solver time limit in seconds (Inf = no limit). When it is
                reached, the best solution found so far is returned.
"""
mutable struct O
    Hu::Int                 # horizon [steps], computed from T and Δt
    Δt::Float64             # step [s]
    T::Float64              # horizon [h]
    init_condition::Bool
    # name::String
    pilot::Union{String, AbstractBuilding, Nothing}

    loglevel::String
    logoutput::String
    logfile::String
    log_with_time::Bool
    solver::String
    mip_gap::Float64        # relative MIP gap tolerance (e.g. 0.01 = 1%)
    warm_start::Bool        # if true, mpc_update accepts a previous OY and uses it as initial guess
    milp_horizon::Int       # steps with binary constraints; remainder relaxed to [0,1] (0 = full LP, Hu = full MILP)

    continuous_dynamo::Bool

    output_file::String
    compute_datetime::Union{String, ZonedDateTime, Nothing}

    # Market price parameters
    market_country::Union{String, Nothing}  # country used to look up market_id from the Trading Manager
    variable_Hu::Bool       # if true, Hu shrinks to available published price slots
    tm_base_url::String     # base URL of the Trading Manager service

    # Comfort constraint softening
    soft_temperature::Bool  # if true, temperature bounds become soft (slack-penalised) instead of hard
    slack_penalty::Float64  # cost per K⋅step of temperature violation

    # PV
    use_pv::Bool            # if true, PV and rest-of-building forecasts enter the grid power balance

    # Solver
    time_limit::Float64     # solver time limit [s] (Inf = no limit); the best solution found is returned
end

"""
    Used for batch MPC formulation

    X = M⋅ξ1 + Ξ⋅U + Ψ⋅Δ
    where ξ1 are the initial condition and Δ a stack of the disturbances (forecasts)
    return BatchDynamics(M, Ξ, Ψ, C, ξ1, Δ)
"""
struct BatchDynamics
   M::Matrix{Float64}   # State mapping   
   Ξ::Matrix{Float64}   # Control mapping
   Ψ::Matrix{Float64}   # Disturbance mapping
   ξ1::Vector{Float64}  # Initial conditions
   Δ::Vector{Float64}   # Disturbances / Forecasts
end

"""
mutable struct OX

    OX(digital_twin::Vector{String, Any}, forecast::Vector{String, Any}, constraints::MPConstraints, x0::Vector{Real})

    digital_twin::Vector{String, Any}  : digital_twin to be obtained from digital_twin API
    sensors::Vector{Dict{String, Any}} : Sensor file 
    forecast::Vector{String, Any} : forecasts to be obtained from forecasts API
    constraints::MPConstraints : MPC optimization constraints
"""
struct OX
    digital_twin::Dict{String, Any}
    sensors::Union{Vector{Dict{String, Any}}, Nothing}
    forecast::Union{Dict{String, Any}, Nothing}
    constraints::Dict{Symbol, Any}
    dynamics::Any
    prices::Union{Vector{Float64}, Nothing}  # buy price [EUR/kWh] per MPC step, length Hu
end

"""
    Depreciated.
"""
struct OY
    output_dic::Dict{Symbol, Any}
end

