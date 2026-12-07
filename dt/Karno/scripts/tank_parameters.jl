# Parameter table of the tank model (TankModel). One line per parameter:
#     Par(name, value, lower, upper, fit, unit, meaning)
# fit = true: estimated (value = start, bounds used); fit = false: held at value (bounds ignored).
# Values: the R fit HYWg_n150_v100 (front model with thickness state, old days), 4 significant digits.
# Parameters a configuration does not use (kd, ginv, wb with 1 hot and 1 cold layer; wt with the
# thickness state; Hb without the bypass; beta, g1H with conserving = true; eps_j without) are dropped by
# check_parameters.
# Diffusion sd: temperatures in K/√h, x in m³/√h, lw in 1/√h.

TANK_PARAMETERS = ParSet([
    #   name      value     lower   upper  fit    unit         meaning
    # --- geometry
    Par(:V_band,  1.02,     0,      0,     false, "m³",        "band between the two port levels"),
    Par(:V1,      0.44,     0,      0,     false, "m³",        "cap above the top port"),
    Par(:V4,      1.02,     0,      0,     false, "m³",        "foot below the bottom port"),
    Par(:V_b,     0.4032,   0.03,   1.2,   true,  "m³",        "stirred layer at the bottom port (TT6.02)"),
    Par(:V_h_min, 0.1,      0,      0,     false, "m³",        "smallest hot-zone volume"),
    Par(:V_c_min, 0.15,     0,      0,     false, "m³",        "smallest cold-zone volume"),
    Par(:Vm,      0.01459,  0.01,   0.5,   true,  "m³",        "pipe volume seen by the ASHP return meter"),
    # --- heat losses, district
    Par(:k,       0.0014,   1e-4,   0.5,   false, "1/h",       "tank heat-loss rate (fitted for conserving = true)"),
    Par(:km,      0.05985,  1e-3,   5,     true,  "1/h",       "heat-loss rate of the meter pipe"),
    Par(:T_amb,   20,       0,      0,     false, "°C",        "plant-room temperature"),
    Par(:rho_cp,  1.161,    0,      0,     false, "kWh/m³K",   "volumetric heat capacity of water"),
    Par(:ua_p,    0.002506, 1e-4,   0.2,   true,  "kW/K",      "district pipe loss added to the heat q"),
    # --- mixing
    Par(:beta,    4.642,    0.5,    5,     true,  "-",         "entrainment per inflow, front above the port"),
    Par(:g1,      0.2168,   1e-3,   10,    true,  "m³/h",      "cap exchange at zero flow"),
    Par(:g1H,     1.546,    1e-3,   10,    true,  "-",         "cap exchange per inflow"),
    Par(:eps_j,   8.085,    0.1,    50,    true,  "-",         "jet ratio: cap exchange and entrainment per inflow (conserving = true)"),
    Par(:g4,      0.2144,   1e-3,   2,     true,  "m³/h",      "foot exchange"),
    Par(:K,       1.408,    0.01,   10,    true,  "m³/h",      "stirring at the bottom port by the HP flow (× sig)"),
    Par(:eps_b,   0.3425,   1e-3,   10,    true,  "-",         "stirring at the bottom port per district flow"),
    Par(:kd,      0.01424,  1e-4,   1,     true,  "m⁶/h",      "diffusion between layers (> 1 layer)"),
    Par(:ginv,    2,        0,      0,     false, "m³/h",      "mixing of an inversion between layers (> 1 layer)"),
    Par(:wb,      0.25,     0,      0,     false, "K",         "width of the inversion switch (> 1 layer)"),
    # --- front and switches
    Par(:wj,      0.1487,   0.02,   1,     true,  "m³",        "width of the front-at-band-bottom switch"),
    Par(:we,      0.05,     0,      0,     false, "m³",        "width of the front switches (entrainment, volumes, stop)"),
    Par(:w_indic, 0.05,     0,      0,     false, "m³",        "width of the front-above-port switch"),
    Par(:x_min,   0.3,      0,      0,     false, "m³",        "highest front position is −x_min"),
    Par(:wf,      0.25,     0,      0,     false, "K",         "width of the inflow-into-cap switch"),
    Par(:wT,      0.1,      0,      0,     false, "K",         "width of the district ΔT ≥ 1 K limit"),
    Par(:wD,      0.02,     0,      0,     false, "m³/h",      "width of the soft min(D_q, V_dist)"),
    Par(:wS,      0.02,     0,      0,     false, "m³/h",      "width of the net up/down flow split"),
    # --- front thickness (thickness = true): law fixed at the multi-step choice
    Par(:wr,      0.117,    0.01,   0.5,   false, "m³",        "thickness at inlet Richardson number 0.75"),
    Par(:nw,      1.5,      0,      4,     false, "-",         "exponent of the thickness law"),
    Par(:Vw,      1.0,      0.05,   5,     false, "m³",        "inflow volume over which the thickness relaxes"),
    Par(:wR2,     0.25,     0,      0,     false, "K",         "width of the T_sup − C_n > 0 switch"),
    Par(:wt,      0.0884,   0.01,   0.5,   true,  "m³",        "constant thickness (thickness = false)"),
    # --- cap bypass (bypass = true)
    Par(:Hb,      3.3,      0.05,   50,    true,  "m³/h",      "inflow at which half of a hot inflow bypasses the cap"),
    # --- diffusion (process noise)
    Par(:s_x,     0.3841,   1e-4,   1,     true,  "m³/√h",     "front position"),
    Par(:s_Th,    0.06816,  1e-4,   5,     true,  "K/√h",      "each hot layer"),
    Par(:s_Tc,    1.717,    1e-4,   5,     true,  "K/√h",      "each cold layer"),
    Par(:s_Tb,    0.4539,   1e-4,   5,     true,  "K/√h",      "stirred layer"),
    Par(:s_T1,    2.677,    1e-4,   5,     true,  "K/√h",      "cap"),
    Par(:s_T4,    2.428,    1e-4,   5,     true,  "K/√h",      "foot"),
    Par(:s_Tm,    1.682,    1e-4,   5,     true,  "K/√h",      "return meter"),
    Par(:s_lw,    0.02,     1e-4,   1,     true,  "1/√h",      "log front thickness"),
    # --- observation noise
    Par(:s_top,   0.02486,  1e-3,   2,     true,  "K",         "T_top (TT6.01)"),
    Par(:s_bot,   0.04048,  1e-3,   2,     true,  "K",         "T_bot (TT6.02)"),
    Par(:s_ret,   0.04975,  1e-3,   2,     true,  "K",         "T_ret (ASHP return meter)"),
])
