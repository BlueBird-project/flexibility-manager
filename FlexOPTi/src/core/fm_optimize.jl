"""
    optimize(digital_twin_file, sensors_file, forecasts_file; kwargs...) -> Dict{Symbol,Any}

Run a one-step Model Predictive Control (MPC) optimization for a selected
building (pilot). This function acts as the main API entry point: it loads
model data, configures options, dispatches to the appropriate pilot-specific
MPC implementation, and returns structured optimization results.

# Arguments
- `digital_twin_file::AbstractString`  
  Path to the digital twin JSON file containing model structure,
  identified dynamics, and metadata.

- `sensors_file::AbstractString`  
  Path to the sensors JSON file containing current measurements
  used as initial conditions.

- `forecasts_file::AbstractString`  
  Path to the forecasts JSON file containing disturbance predictions
  (e.g., weather, occupancy, etc.).

# Keyword Arguments (kwargs...)

All keyword arguments override fields of the default options object `O`
(see `default_code_parameter()`).

## Core MPC Parameters
- `T::Float64`  
  Control horizon [h]. The number of steps `Hu = T⋅3600/Δt` is computed from it
  and must be a whole number. `Hu` itself is not an argument.
  Default: `24.0`.

- `Δt::Float64`  
  MPC step [s]. Default: `900.0`.

- `init_condition::Bool`  
  Whether to enforce special initial-condition handling logic.
  Default: `false`.

- `pilot::String` (**required**)  
  Name of the building/pilot to optimize. Used for multiple dispatch
  via `resolve_building(pilot)`.  
  Example: `pilot="Montcada"`.

- `solver::String`  
  MILP/LP solver name (must correspond to a loaded JuMP optimizer).
  Example: `"HiGHS"`, `"Gurobi"`, etc.  
  Default: `"HiGHS"`.

- `compute_datetime::ZonedDateTime`  
  Start time of the MPC horizon. If not provided, defaults to current
  UTC time.

## Comfort Constraint Softening
- `soft_temperature::Bool`
  If `true`, the room temperature bounds become soft: violations are allowed
  but penalised in the objective. Keeps the problem feasible when the
  comfort band cannot be met. Default: `false` (hard bounds).

- `slack_penalty::Float64`
  Penalty of temperature violation in W/K: 1 K of violation in one room during
  one step costs like `slack_penalty` W bought at the horizon's highest price
  (`slack_penalty × max|price| × Δt` per K⋅step). Default `1e6`, which is far
  above the energy term, so the comfort band is only left when the problem would
  otherwise be infeasible. Lower it to let the optimizer trade comfort for
  money deliberately.

## PV
- `use_pv::Bool`
  If `true`, the grid power is `p_grid = p_HVAC + p_rest - PVused` (total building
  consumption minus the PV used; PV is free and the extra PV is curtailed, no export),
  with the PV production and the rest of the building consumption read from the
  forecast file (Montcada: `PVEnergyPredicted` in kWh and `NonHVACEnergyPredicted`
  in Wh, per step). If `false`, `p_grid = p_HVAC`. Default: `false`.

## Solver
- `mip_gap::Float64`
  Relative MIP gap at which the solver stops (e.g. `0.02` = 2%). Default: `1e-4`.

- `milp_horizon::Int`
  Number of first MPC steps with binary variables; the following steps are
  relaxed to [0,1] (faster, only the first step is applied). `0` = full LP,
  `Hu` = full MILP. Default: `1`.

- `time_limit::Float64`
  Solver time limit in seconds. When it is reached, the best solution found so
  far is returned (`OPT_status = TIME_LIMIT`); if none was found, the outputs
  are NaN. Default: `Inf` (no limit).

## Asset Constraints
Any keyword that is not a field of `O` is forwarded to the pilot's
`build_constraints` (see `?FlexOPTi.build_constraints`). Each constraint is a
single scalar applied over the whole horizon. Unknown keywords throw an
`ArgumentError`.
Example (Montcada, °C): `T_low = 21.0, T_high = 26.0, SP_low = 19.0`.

## Warm start
- `oy_prev::Union{Dict{Symbol,Any}, Nothing}`
  Output of the previous step, passed to the pilot's `mpc_update` as initial
  guess when `warm_start = true`. Default: `nothing`.

## Logging Parameters
- `loglevel::String`  
  Logging verbosity (`"debug"`, `"info"`, `"warn"`, `"error"`).  
  Default: `"info"`.

- `logoutput::String`  
  Logging output mode (e.g., `"console"`, `"file"`, `"combined"`).  
  Default: `"combined"`.

- `logfile::String`  
  Log file name (used when file logging is enabled).  
  Default: `"fm.log"`.

- `log_with_time::Bool`  
  Whether to prepend timestamps to log entries.  
  Default: `true`.

## Output Parameters
- `output_file::String`  
  Filename where optimization results are exported.  
  Default: `"output.txt"`.

  # Returns
- `oy::Dict{Symbol,Any}` — Optimization results as documented in `mpc_update`.
  See `?mpc_update` for a full description of all returned fields
  (objective value, temperatures, setpoints, power flows, hybrid variables,
  solver status, options, and execution context).
"""
function optimize(digital_twin_file,
                  sensors_file::Union{AbstractString, Nothing}   = nothing,
                  forecasts_file::Union{AbstractString, Nothing} = nothing;
                  kwargs...)

	process_start_datetime = Dates.now()

	# Standard code parameters
	o = default_code_parameter()
	# Override defaults from keyword args (kwargs... is a NamedTuple).
	# Fields of `O` configure the run; anything else is a constraint override
	# forwarded to the pilot's `build_constraints`.
	haskey(kwargs, :Hu) && throw(ArgumentError(
		"`Hu` is computed from the horizon `T` [h] and the step `Δt` [s]: pass `T` instead (e.g. T = 24.0)."))
	oy_prev = get(kwargs, :oy_prev, nothing)
	constraint_kwargs = Dict{Symbol, Any}()
	for (k, v) in kwargs
        if k == :oy_prev
            continue
        elseif hasproperty(o, k)
            setproperty!(o, k, v)
        else
            constraint_kwargs[k] = v
        end
    end
	o.Hu = horizon_steps(o.T, o.Δt)

	# FlexOPTi's logger for this call; the caller's global logger is restored afterwards
	caller_logger = global_logger()
	set_logging(o)
	try
		return _optimize(o, constraint_kwargs, process_start_datetime,
		                 digital_twin_file, sensors_file, forecasts_file, oy_prev)
	finally
		global_logger(caller_logger)
	end
end

function _optimize(o::O, constraint_kwargs, process_start_datetime,
                   digital_twin_file, sensors_file, forecasts_file,
                   oy_prev::Union{Dict{Symbol,Any}, Nothing} = nothing)

	# Dispatch to the right pilot
	if o.pilot === nothing
		throw(ArgumentError("No pilot (Building) selected. Select a pilot as 
		        FM.optimize(args ; pilot = \"PilotName\", kwargs...)"))
	elseif o.pilot isa String
		@info "Working with pilot $(o.pilot)"
		o.pilot = resolve_building(o.pilot) # o.pilot data structure for multiple dispatch
	end

	# Built before reading any input so that a misspelled kwarg fails fast
	# instead of being silently ignored.
	constraint_names = Tuple(keys(constraint_kwargs))
	if !hasmethod(build_constraints, Tuple{typeof(o.pilot)}, constraint_names)
		throw(ArgumentError("Unknown keyword argument(s) $(join(constraint_names, ", ")) " *
		        "for pilot $(nameof(typeof(o.pilot))): neither an option of `O` nor a " *
		        "constraint accepted by `build_constraints`. See `?FlexOPTi.build_constraints`."))
	end
	@info "Building the constraints."
	isempty(constraint_kwargs) || @info "Constraint overrides: $(join(["$k = $v" for (k, v) in constraint_kwargs], ", "))"
	constraints = build_constraints(o.pilot; constraint_kwargs...)

	@info "Starting one step optimization: compute_datetime=$(o.compute_datetime), T=$(o.T) h, Hu=$(o.Hu), Δt=$(o.Δt) s, " *
	      "soft_temperature=$(o.soft_temperature), use_pv=$(o.use_pv), mip_gap=$(o.mip_gap), milp_horizon=$(o.milp_horizon), time_limit=$(o.time_limit) s"

	# TODO : With the API cach the lattest dynamics in a module digital twin and if the API gives nothing use the lattest catch data
	@info "Reading the digital twin from $digital_twin_file."
	digital_twin = parse_digital_twin(o.pilot, o, digital_twin_file)

	# Todo : Get from API/Database
	@info "Reading the sensors from $sensors_file."
	sensors = parse_sensors(o.pilot, sensors_file)

	# TODO : Similar with forecasts
	@info "Reading the forecasts from $forecasts_file."
	forecasts = parse_forecasts(o.pilot, o, forecasts_file)

	# Fetch day-ahead market prices; updates o.Hu in-place if o.variable_Hu == true
	@info "Fetching market prices (country=$(o.market_country)) from $(o.tm_base_url)."
	prices, prices_quality = fetch_market_prices(o)

	# Build the dynamics (dispatched per pilot)
	dynamo = build_dynamics(o.pilot, o, digital_twin, sensors, forecasts)

	# Store in the input structure
	ox = OX(digital_twin, sensors, forecasts, constraints, dynamo, prices)

	# Pass the configured Params `O` and inputs `OX` to the MPC
	opt_time = @elapsed begin
		oy = mpc_update(o.pilot, o, ox, oy_prev) # One step prediction
	end
	@info "Optimization terminated with status $(oy[:OPT_status]) in $(@sprintf("%.2f", opt_time)) s " *
	      "(cost = $(oy[:OPT_cost]), gap = $(@sprintf("%.2f", 100*get(oy, :OPT_gap, NaN))) %)."
	oy[:prices_quality] = prices_quality

	process_end_datetime = Dates.now()
	process_elapsed_time_in_sec = (process_end_datetime - process_start_datetime) / Second(1)

	# Add time metadata (pilot-dispatched for source datetime extraction)
	add_date_time_metadata!(o.pilot, oy,
		process_start_datetime, process_end_datetime,
		process_elapsed_time_in_sec)

	return oy
end


"""
    horizon_steps(T, Δt) -> Int

Number of MPC steps in a horizon of `T` hours with steps of `Δt` seconds.
Throws an `ArgumentError` if `T` is not a whole number of steps.
"""
function horizon_steps(T::Real, Δt::Real)::Int
	steps = T * 3600 / Δt
	isinteger(round(steps; digits = 9)) && steps ≥ 1 || throw(ArgumentError(
		"The horizon T = $T h is not a whole number (≥ 1) of steps Δt = $Δt s."))
	return round(Int, steps)
end

"""
  o::O = default_code_parameter()

  Create and return the default MPC options structure `O`.
  
  These parameters define horizon length, logging configuration,
  solver selection, output settings, and start time.
  All fields can be overridden via `kwargs...` in `optimize`.
"""
function default_code_parameter()

	# Code parameters
	T              = 24.0   # Controller horizon [h]
	Δt             = 900.0  # Sampling time [seconds]
	Hu             = horizon_steps(T, Δt) # Controller horizon [steps]
	init_condition = false
	pilot          = nothing

	# Logging parameters
	loglevel       = "info"
	logoutput      = "combined"
	logfile        = "fm.log"
	log_with_time  = true
	solver         = "HiGHS"
	mip_gap        = 1e-4   # relative MIP gap (override via kwargs, e.g. mip_gap=0.01)
	warm_start     = false  # warm-starting disabled by default
	milp_horizon   = 1      # only first step binary by default; set to Hu for full MILP

	# Dynamics (DT) hyperparameters
	continuous_dynamo = true # Use continuous dynamics (true) or discrete (false)

	# Miscelanous
	output_file = "output.txt"

	compute_datetime = now(tz"UTC") # Use current time if not specified

	# Market price parameters
	market_country = nothing                 # resolved to market_id at query time via TM registry
	variable_Hu    = false                   # set true to auto-size horizon to published slots
	tm_base_url    = "http://localhost:9090" # Trading Manager service URL

	# Comfort constraint softening
	soft_temperature = false # hard temperature bounds by default
	# Comfort violation penalty [W/K]: 1 K of violation in one room during one
	# step costs like slack_penalty W bought at the horizon's highest price, i.e.
	# λ = slack_penalty × max|price| × Δt per K⋅step (independent of the price
	# level and of Δt). This is an exact-penalty formulation: above the largest
	# shadow price of the temperature bounds the solution matches the
	# hard-constrained one, so the band is only left when it has to be. Scale
	# reference — on the Montcada test data the violation stops shrinking at
	# ~2e4 W/K, so 1e6 W/K (= 100 EUR per K⋅h at 0.1 EUR/kWh) keeps a ~50× margin
	# while leaving the energy cost visible to the relative MIP gap.
	slack_penalty    = 1e6

	# PV
	use_pv = false # PV and rest of the building consumption not in the objective by default

	# Solver
	time_limit = Inf # solver time limit [s], no limit by default

	return O(Hu, Δt, T, init_condition, pilot,
		loglevel, logoutput, logfile, log_with_time, solver,
		mip_gap, warm_start, milp_horizon,
		continuous_dynamo,
		output_file, compute_datetime,
		market_country, variable_Hu, tm_base_url,
		soft_temperature, slack_penalty,
		use_pv,
		time_limit)
end

function add_date_time_metadata!(pilot, oy::Dict{Symbol, Any},
	start_datetime::DateTime, end_datetime::DateTime,
	process_elapsed_time_in_sec::Float64)::Dict{Symbol, Any}

	oy[:OPT_start_date_time ] = string(start_datetime)
	oy[:OPT_end_date_time   ] = string(end_datetime)
	oy[:OPT_elapsed_time_sec] = process_elapsed_time_in_sec

	# Pilot-specific extraction of source datetimes
	fill_source_datetimes!(pilot, oy)

	return oy
end

# Fallback for pilots that don't override: use compute_datetime from o
function fill_source_datetimes!(::AbstractBuilding, oy::Dict{Symbol, Any})
	dt_str = string(oy[:o].compute_datetime)
	oy[:DT_datetime       ] = dt_str
	oy[:forecasts_datetime] = dt_str
	oy[:sensors_datetime  ] = dt_str
	return oy
end