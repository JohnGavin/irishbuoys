#' Targets Plan: Wave Analysis
#'
#' This plan performs comprehensive wave analysis including:
#' - Rogue wave detection and analysis
#' - Trend decomposition (seasonal and long-term)
#' - Extreme value analysis with return levels
#' - Gust factor analysis
#'
#' Uses crew for parallel execution where beneficial.

# Note: Validation functions are now in R/validation.R using pointblank
# - validate_buoy_data(): Comprehensive validation for buoy data
# - validate_rogue_events(): Validation for rogue wave detection results
# - validate_tibble_rows_basic(): Simple fallback validation

# Row validation helper - fails pipeline if data has too few rows
validate_tibble_rows <- function(data, target_name, min_rows = 1) {
  if (!is.data.frame(data)) return(data)
  if (nrow(data) < min_rows) {
    cli::cli_abort(c(
      "x" = "Target {target_name} returned {nrow(data)} rows",
      "i" = "Expected at least {min_rows} rows"
    ))
  }
  data
}

plan_wave_analysis <- list(


  # ========================================
  # Data Loading
  # ========================================

  # Per-station data from DuckDB. Each station is its own target with a

  # content-based hash, so new records for M2 don't invalidate M6's copulas.
  # The combined `analysis_data` target (below) recombines them for targets
  # that need the full dataset (trends, seasonal means, etc.).
  tarchetypes::tar_map(
    values = list(station = c("M2", "M3", "M4", "M5", "M6")),
    names = "station",
    targets::tar_target(
      analysis_per_station,
      {
        force(data_version) # rebuild when the database content changes (runs after data_update)
        con <- connect_duckdb()
        on.exit(DBI::dbDisconnect(con))
        # An hour stays in when any variable was read: each analysis drops
        # only the hours that lack its own variable. (Asking for a wave height
        # here removed wind readings from the wind results.)
        data <- buoy_tbl(con) |>
          dplyr::filter(.data$station_id == station) |>
          qc_filter_usable() |>
          dplyr::select(
            "station_id", "time", "wave_height", "hmax", "wave_period", "tp",
            "wind_speed", "wind_direction", "gust", "atmospheric_pressure",
            "sea_temperature", "qc_flag",
            # for the stuck-record test of flag_wave_faults()
            "mean_wave_direction", "thtp", "sprtp"
          ) |>
          dplyr::arrange(.data$time) |>
          dplyr::collect()
        data$time <- as.POSIXct(data$time, tz = "UTC")
        sid <- unique(data$station_id)[1]
        cli::cli_alert_success("Station {sid}: {nrow(data)} observations")
        data
      }
    )
  ),

  # Combined analysis_data: bind per-station targets.
  # Content-hash means this only rebuilds if any station's data actually changed.
  targets::tar_target(
    analysis_data,
    {
      data <- dplyr::bind_rows(
        analysis_per_station_M2,
        analysis_per_station_M3,
        analysis_per_station_M4,
        analysis_per_station_M5,
        analysis_per_station_M6
      )
      cli::cli_alert_success("Loaded {nrow(data)} observations with a usable quality flag")
      # Hmax of rows in sensor-fault episodes, and Hs and mean period of repeated
      # or impossible records, are set to NA (raw values kept in *_raw) so rogue-wave
      # counts, return levels, lags, trends and records leave them out. No row
      # is removed. See R/wave_faults.R.
      data <- mask_wave_faults(data)
      cli::cli_alert_info(
        "{sum(data$wave_fault)} row{?s} in suspected sensor-fault episodes: Hmax left out"
      )
      cli::cli_alert_info(
        "{sum(data$wave_hs_fault)} row{?s} with a repeated or impossible record: Hs left out"
      )
      validate_buoy_data(data, "analysis_data", min_rows = 100)
    }
  ),

  # ========================================
  # Two Types of Wave Record (R/wave_record_type.R)
  # ========================================

  # Committed tables; editing one makes its readers out of date
  targets::tar_target(
    wave_record_periods_file, "inst/extdata/wave_record_periods.csv", format = "file"
  ),
  targets::tar_target(
    wave_record_pairs_file, "inst/extdata/wave_record_pairs.csv", format = "file"
  ),
  targets::tar_target(
    wave_record_periods, read_wave_record_periods(wave_record_periods_file)
  ),

  # Warns when recent readings no longer fit the last period of a station
  targets::tar_target(
    wave_record_type_check,
    check_wave_record_type(analysis_data, wave_record_periods)
  ),

  # Rogue waves, eligible hours and rate by station and type
  targets::tar_target(
    rogue_by_type,
    rogue_by_record_type(analysis_data, wave_record_periods)
  ),

  # Median Hmax/Hs by type, and per station and quarter
  targets::tar_target(
    record_ratios,
    record_type_ratios(analysis_data, wave_record_periods)
  ),
  targets::tar_target(
    record_ratio_quarters,
    record_ratio_by_quarter(analysis_data, wave_record_periods)
  ),
  targets::tar_target(
    plot_record_ratio,
    create_plot_record_ratio(record_ratio_quarters)
  ),

  # Missing data grid: daily observation counts by station
  # Derives from analysis_data (full 6-year history) instead of DuckDB
  # (which may only have recent data depending on when tar_make() last ran)
  targets::tar_target(
    missing_data_grid,
    {
      result <- analysis_data |>
        dplyr::mutate(date = as.Date(time)) |>
        dplyr::group_by(station_id, date) |>
        dplyr::summarise(
          n_obs = dplyr::n(),
          n_wave_height = sum(!is.na(wave_height)),
          n_hmax = sum(!is.na(hmax)),
          n_wind_speed = sum(!is.na(wind_speed)),
          n_gust = sum(!is.na(gust)),
          n_pressure = sum(!is.na(atmospheric_pressure)),
          n_sea_temp = sum(!is.na(sea_temperature)),
          .groups = "drop"
        ) |>
        dplyr::arrange(station_id, date)

      validate_tibble_rows(result, "missing_data_grid", min_rows = 1)
    }
  ),

  # ========================================
  # Rogue Wave Analysis
  # ========================================

  # Detect rogue waves across all data
  targets::tar_target(
    rogue_wave_events,
    {
      force(data_version) # rebuild when the database content changes
      con <- connect_duckdb()
      on.exit(DBI::dbDisconnect(con))

      events <- detect_rogue_waves(con)  # limits: rogue_wave_rule()
      # Validate rogue wave events with pointblank
      validate_rogue_events(events, "rogue_wave_events", min_rows = 1)
    }
  ),

  # Analyze rogue wave statistics
  targets::tar_target(
    rogue_wave_statistics,
    {
      force(data_version) # rebuild when the database content changes
      con <- connect_duckdb()
      on.exit(DBI::dbDisconnect(con))

      analyze_rogue_statistics(con)  # limits: rogue_wave_rule()
    }
  ),

  # Analyze conditions associated with rogue waves
  targets::tar_target(
    rogue_wave_conditions,
    {
      # Add weather condition categories
      rogues <- rogue_wave_events

      if (nrow(rogues) > 0) {
        # Wind speed categories: Beaufort force ranges, wind speed in knots
        # (wind_category_kn() uses the one Beaufort definition)
        rogues$wind_category <- wind_category_kn(rogues$wind_speed)

        # Station depth categories, derived from the published water depth
        # (cut-offs: station_depth_category()); a station without a depth is
        # "Unknown", never a guess
        station_depths <- station_info  # target: from the station snapshot file
        rogues$depth_category <- station_depth_category(
          station_depths$depth_m[match(rogues$station_id, station_depths$station_id)]
        )

        # Time of day
        rogues$hour <- as.integer(format(rogues$time, "%H"))
        rogues$time_of_day <- dplyr::case_when(
          rogues$hour >= 6 & rogues$hour < 12 ~ "Morning",
          rogues$hour >= 12 & rogues$hour < 18 ~ "Afternoon",
          rogues$hour >= 18 & rogues$hour < 22 ~ "Evening",
          TRUE ~ "Night"
        )

        # Season
        rogues$month <- as.integer(format(rogues$time, "%m"))
        rogues$season <- dplyr::case_when(
          rogues$month %in% c(12, 1, 2) ~ "Winter",
          rogues$month %in% c(3, 4, 5) ~ "Spring",
          rogues$month %in% c(6, 7, 8) ~ "Summer",
          rogues$month %in% c(9, 10, 11) ~ "Autumn"
        )
      }

      validate_tibble_rows(rogues, "rogue_wave_conditions", min_rows = 1)
    }
  ),

  # ========================================
  # Trend Analysis
  # ========================================

  # Seasonal decomposition of wave heights
  targets::tar_target(
    wave_height_seasonal,
    {
      # Use M3 as representative station (longest continuous record)
      m3_data <- analysis_data[analysis_data$station_id == "M3", ]

      if (nrow(m3_data) >= 168) {  # At least 1 week
        decompose_stl(m3_data, variable = "wave_height", frequency = "daily")
      } else {
        cli::cli_alert_warning("Insufficient M3 data for STL decomposition")
        NULL
      }
    }
  ),

  # Seasonal means by variable
  targets::tar_target(
    seasonal_means_wave,
    {
      result <- calculate_seasonal_means(analysis_data, variable = "wave_height")
      validate_tibble_rows(result, "seasonal_means_wave", min_rows = 1)
    }
  ),

  targets::tar_target(
    seasonal_means_wind,
    {
      result <- calculate_seasonal_means(analysis_data, variable = "wind_speed")
      validate_tibble_rows(result, "seasonal_means_wind", min_rows = 1)
    }
  ),

  # Annual trends
  targets::tar_target(
    annual_trends_wave,
    {
      result <- calculate_annual_trends(analysis_data, variable = "wave_height")
      validate_tibble_rows(result, "annual_trends_wave", min_rows = 1)
    }
  ),

  targets::tar_target(
    annual_trends_wind,
    {
      result <- calculate_annual_trends(analysis_data, variable = "wind_speed")
      validate_tibble_rows(result, "annual_trends_wind", min_rows = 1)
    }
  ),

  # Anomaly detection
  targets::tar_target(
    wave_anomalies,
    {
      result <- detect_anomalies(analysis_data, variable = "wave_height", threshold = 3)
      validate_tibble_rows(result, "wave_anomalies", min_rows = 1)
    }
  ),

  # ========================================
  # Extreme Value Analysis - GPD Per-Station (using mev package)
  # ========================================

  # GPD per-station wave height using mev::fit.gpd() directly
  targets::tar_target(
    gpd_wave_per_station,
    {
      stations <- unique(analysis_data$station_id)
      thresholds <- c(low = 0.90, medium = 0.95, high = 0.99)

      results <- lapply(stations, function(st) {
        d <- analysis_data[analysis_data$station_id == st & !is.na(analysis_data$wave_height), ]

        station_results <- lapply(names(thresholds), function(thr_name) {
          u <- stats::quantile(d$wave_height, thresholds[thr_name])
          exceedances <- d$wave_height[d$wave_height > u]

          if (length(exceedances) < 30) {
            return(list(
              station = st, threshold = thr_name, u = as.numeric(u),
              n_exceed = length(exceedances), error = "Insufficient exceedances (<30)"
            ))
          }

          tryCatch({
            # Use mev::fit.gpd() which returns scale and shape parameters
            fit <- mev::fit.gpd(xdat = exceedances, threshold = as.numeric(u))
            list(
              station = st, threshold = thr_name, u = as.numeric(u),
              n_exceed = length(exceedances),
              scale = fit$estimate["scale"],
              shape = fit$estimate["shape"],
              se_scale = fit$std.err["scale"],
              se_shape = fit$std.err["shape"]
            )
          }, error = function(e) {
            list(
              station = st, threshold = thr_name, u = as.numeric(u),
              n_exceed = length(exceedances), error = e$message
            )
          })
        })
        names(station_results) <- names(thresholds)
        station_results
      })
      names(results) <- stations
      results
    }
  ),

  # GPD per-station wind speed using mev::fit.gpd()
  targets::tar_target(
    gpd_wind_per_station,
    {
      stations <- unique(analysis_data$station_id)
      thresholds <- c(low = 0.90, medium = 0.95, high = 0.99)

      results <- lapply(stations, function(st) {
        d <- analysis_data[analysis_data$station_id == st & !is.na(analysis_data$wind_speed), ]

        station_results <- lapply(names(thresholds), function(thr_name) {
          u <- stats::quantile(d$wind_speed, thresholds[thr_name])
          exceedances <- d$wind_speed[d$wind_speed > u]

          if (length(exceedances) < 30) {
            return(list(
              station = st, threshold = thr_name, u = as.numeric(u),
              n_exceed = length(exceedances), error = "Insufficient exceedances (<30)"
            ))
          }

          tryCatch({
            fit <- mev::fit.gpd(xdat = exceedances, threshold = as.numeric(u))
            list(
              station = st, threshold = thr_name, u = as.numeric(u),
              n_exceed = length(exceedances),
              scale = fit$estimate["scale"],
              shape = fit$estimate["shape"],
              se_scale = fit$std.err["scale"],
              se_shape = fit$std.err["shape"]
            )
          }, error = function(e) {
            list(
              station = st, threshold = thr_name, u = as.numeric(u),
              n_exceed = length(exceedances), error = e$message
            )
          })
        })
        names(station_results) <- names(thresholds)
        station_results
      })
      names(results) <- stations
      results
    }
  ),

  # GPD per-station Hmax using mev::fit.gpd()
  targets::tar_target(
    gpd_hmax_per_station,
    {
      stations <- unique(analysis_data$station_id)
      thresholds <- c(low = 0.90, medium = 0.95, high = 0.99)

      results <- lapply(stations, function(st) {
        d <- analysis_data[analysis_data$station_id == st & !is.na(analysis_data$hmax), ]

        station_results <- lapply(names(thresholds), function(thr_name) {
          u <- stats::quantile(d$hmax, thresholds[thr_name])
          exceedances <- d$hmax[d$hmax > u]

          if (length(exceedances) < 30) {
            return(list(
              station = st, threshold = thr_name, u = as.numeric(u),
              n_exceed = length(exceedances), error = "Insufficient exceedances (<30)"
            ))
          }

          tryCatch({
            fit <- mev::fit.gpd(xdat = exceedances, threshold = as.numeric(u))
            list(
              station = st, threshold = thr_name, u = as.numeric(u),
              n_exceed = length(exceedances),
              scale = fit$estimate["scale"],
              shape = fit$estimate["shape"],
              se_scale = fit$std.err["scale"],
              se_shape = fit$std.err["shape"]
            )
          }, error = function(e) {
            list(
              station = st, threshold = thr_name, u = as.numeric(u),
              n_exceed = length(exceedances), error = e$message
            )
          })
        })
        names(station_results) <- names(thresholds)
        station_results
      })
      names(results) <- stations
      results
    }
  ),

  # GPD per-station gust using mev::fit.gpd()
  targets::tar_target(
    gpd_gust_per_station,
    {
      stations <- unique(analysis_data$station_id)
      thresholds <- c(low = 0.90, medium = 0.95, high = 0.99)

      results <- lapply(stations, function(st) {
        d <- analysis_data[analysis_data$station_id == st & !is.na(analysis_data$gust), ]

        station_results <- lapply(names(thresholds), function(thr_name) {
          u <- stats::quantile(d$gust, thresholds[thr_name])
          exceedances <- d$gust[d$gust > u]

          if (length(exceedances) < 30) {
            return(list(
              station = st, threshold = thr_name, u = as.numeric(u),
              n_exceed = length(exceedances), error = "Insufficient exceedances (<30)"
            ))
          }

          tryCatch({
            fit <- mev::fit.gpd(xdat = exceedances, threshold = as.numeric(u))
            list(
              station = st, threshold = thr_name, u = as.numeric(u),
              n_exceed = length(exceedances),
              scale = fit$estimate["scale"],
              shape = fit$estimate["shape"],
              se_scale = fit$std.err["scale"],
              se_shape = fit$std.err["shape"]
            )
          }, error = function(e) {
            list(
              station = st, threshold = thr_name, u = as.numeric(u),
              n_exceed = length(exceedances), error = e$message
            )
          })
        })
        names(station_results) <- names(thresholds)
        station_results
      })
      names(results) <- stations
      results
    }
  ),

  # ========================================
  # Per-Station Return Levels (GPD-based)
  # ========================================

  # Compute return levels from all 4 per-station GPD fits (95% threshold)
  targets::tar_target(
    return_levels_per_station,
    {
      # Variable mapping: target -> variable column -> label. The key
      # `rogue_wave` (kept, it is in the API) holds the levels of ALL Hmax
      # readings, the highest single wave of each record, not of rogue waves.
      var_map <- list(
        avg_wave  = list(gpd = gpd_wave_per_station, label = "Avg Wave (m)"),
        rogue_wave = list(gpd = gpd_hmax_per_station, label = "Highest Single Wave (m)"),
        avg_wind  = list(gpd = gpd_wind_per_station, label = "Avg Wind (kn)"),
        wind_gust = list(gpd = gpd_gust_per_station, label = "Wind Gust (kn)")
      )

      all_results <- lapply(names(var_map), function(var_name) {
        gpd_fits <- var_map[[var_name]]$gpd
        label <- var_map[[var_name]]$label

        station_results <- lapply(names(gpd_fits), function(st) {
          # Use "medium" (95%) threshold fit
          fit <- gpd_fits[[st]][["medium"]]
          if (is.null(fit)) return(NULL)

          rl <- calculate_gpd_return_levels(
            fit,
            return_periods = c(1, 5, 10),
            n_obs_per_year = 8760
          )

          rl$station <- st
          rl$variable <- var_name
          rl$variable_label <- label
          rl
        })

        dplyr::bind_rows(station_results)
      })

      result <- dplyr::bind_rows(all_results)

      cli::cli_alert_success(
        "Computed {nrow(result)} return levels ({length(unique(result$station))} stations x {length(unique(result$variable))} variables x 3 periods)"
      )

      result
    }
  ),

  # ========================================
  # Confidence Interval Comparison (Issues #51 + #52)
  # ========================================

  # Order-statistics CIs for 95th/99th quantiles per station
  targets::tar_target(
    order_stats_ci_per_station,
    {
      var_map <- list(
        avg_wave   = "wave_height",
        rogue_wave = "hmax",
        avg_wind   = "wind_speed",
        wind_gust  = "gust"
      )

      all_results <- lapply(names(var_map), function(var_name) {
        col <- var_map[[var_name]]
        stations <- unique(analysis_data$station_id)

        station_results <- lapply(stations, function(st) {
          vals <- analysis_data[[col]][
            analysis_data$station_id == st & !is.na(analysis_data[[col]])
          ]
          if (length(vals) < 100) return(NULL)

          ci <- ci_order_statistics(vals, probs = c(0.95, 0.99))
          ci$station <- st
          ci$variable <- var_name
          ci
        })

        dplyr::bind_rows(station_results)
      })

      result <- dplyr::bind_rows(all_results)
      cli::cli_alert_success(
        "Computed {nrow(result)} order-statistics CIs"
      )
      result
    }
  ),

  # Bootstrap CIs for GPD return levels per station (block_size=48 for hourly)
  # In-memory computation — safe for crew worker
  targets::tar_target(
    bootstrap_ci_per_station,
    {
      var_map <- list(
        avg_wave   = "wave_height",
        rogue_wave = "hmax",
        avg_wind   = "wind_speed",
        wind_gust  = "gust"
      )

      all_results <- lapply(names(var_map), function(var_name) {
        col <- var_map[[var_name]]
        stations <- unique(analysis_data$station_id)

        station_results <- lapply(stations, function(st) {
          d <- analysis_data[
            analysis_data$station_id == st & !is.na(analysis_data[[col]]),
          ]
          if (nrow(d) < 100) return(NULL)

          ci <- ci_bootstrap_return_levels(
            d,
            variable = col,
            return_periods = c(1, 5, 10),
            n_boot = 500,
            block_size = 48,
            seed = 42
          )
          ci$station <- st
          ci$variable <- var_name
          ci
        })

        dplyr::bind_rows(station_results)
      })

      result <- dplyr::bind_rows(all_results)
      cli::cli_alert_success(
        "Computed {nrow(result)} bootstrap CIs ({length(unique(result$station))} stations x {length(unique(result$variable))} variables)"
      )
      result
    },
    deployment = "worker"
  ),

  # Combined CI comparison: delta-method vs order-stats vs bootstrap
  targets::tar_target(
    ci_comparison_per_station,
    {
      # Delta-method CIs from return_levels_per_station (already has method="GPD")
      delta <- return_levels_per_station
      if (!is.null(delta)) {
        delta$method <- "delta"
        delta <- delta[, c("return_period", "return_level", "lower", "upper",
                           "station", "variable", "method")]
      }

      # Bootstrap CIs
      boot <- bootstrap_ci_per_station
      if (!is.null(boot)) {
        boot <- boot[, c("return_period", "return_level", "lower", "upper",
                          "station", "variable", "method")]
      }

      result <- dplyr::bind_rows(delta, boot)
      cli::cli_alert_success(
        "CI comparison table: {nrow(result)} rows, methods: {paste(unique(result$method), collapse=', ')}"
      )
      result
    }
  ),

  # ========================================
  # GEV Pooled Analysis (illustrative, n=8 years only)
  # ========================================

  # Fit GEV to annual maximum wave heights (all stations combined)
  # NOTE: Limited to ~8 annual maxima - illustrative only
  targets::tar_target(
    gev_wave_pooled,
    {
      wave_data <- analysis_data[!is.na(analysis_data$wave_height), ]
      fit_gev_annual_maxima(wave_data, variable = "wave_height")
    }
  ),

  # GEV return levels (pooled, illustrative)
  targets::tar_target(
    return_levels_wave_pooled,
    calculate_return_levels(gev_wave_pooled, c(10, 50, 100))
  ),

  # Fit GEV to annual maximum wind speeds (pooled)
  targets::tar_target(
    gev_wind_pooled,
    {
      wind_data <- analysis_data[!is.na(analysis_data$wind_speed), ]
      fit_gev_annual_maxima(wind_data, variable = "wind_speed")
    }
  ),

  targets::tar_target(
    return_levels_wind_pooled,
    calculate_return_levels(gev_wind_pooled, c(10, 50, 100))
  ),

  # Fit GEV to annual maximum Hmax (pooled)
  targets::tar_target(
    gev_hmax_pooled,
    {
      hmax_data <- analysis_data[!is.na(analysis_data$hmax), ]
      fit_gev_annual_maxima(hmax_data, variable = "hmax")
    }
  ),

  targets::tar_target(
    return_levels_hmax_pooled,
    calculate_return_levels(gev_hmax_pooled, c(10, 50, 100))
  ),

  # Return level plot data for visualization (pooled GEV)
  targets::tar_target(
    return_level_curves_wave,
    create_return_level_plot_data(gev_wave_pooled, max_return_period = 200)
  ),

  targets::tar_target(
    return_level_curves_wind,
    create_return_level_plot_data(gev_wind_pooled, max_return_period = 200)
  ),

  # ========================================
  # Gust Factor Analysis ("Rogue Wind")
  # ========================================

  targets::tar_target(
    gust_factor_analysis,
    {
      result <- analyze_gust_factor(analysis_data, min_wind_speed = 5)
      validate_tibble_rows(result, "gust_factor_analysis", min_rows = 1)
    }
  ),

  # Compare rogue wave vs rogue gust occurrence
  targets::tar_target(
    rogue_comparison,
    {
      result <- compare_rogue_wave_gust(analysis_data)
      validate_tibble_rows(result, "rogue_comparison", min_rows = 1)
    }
  ),

  # ========================================
  # Summary Reports
  # ========================================

  # Comprehensive analysis summary
  targets::tar_target(
    analysis_summary,
    {
      list(
        data_summary = list(
          n_observations = nrow(analysis_data),
          stations = unique(analysis_data$station_id),
          date_range = range(analysis_data$time),
          variables = names(analysis_data)
        ),
        rogue_waves = list(
          n_events = nrow(rogue_wave_events),
          statistics = rogue_wave_statistics
        ),
        trends = list(
          seasonal_wave = seasonal_means_wave,
          seasonal_wind = seasonal_means_wind,
          annual_wave = annual_trends_wave,
          annual_wind = annual_trends_wind
        ),
        extremes = list(
          gpd_wave = gpd_wave_per_station,
          gpd_wind = gpd_wind_per_station,
          gpd_hmax = gpd_hmax_per_station,
          gpd_gust = gpd_gust_per_station,
          return_levels_per_station = return_levels_per_station,
          gev_wave_pooled = return_levels_wave_pooled,
          gev_wind_pooled = return_levels_wind_pooled,
          gev_hmax_pooled = return_levels_hmax_pooled
        ),
        gev_pooled_fits = list(
          wave_height = list(
            parameters = gev_wave_pooled$parameters,
            n_years = gev_wave_pooled$n_years,
            annual_maxima = gev_wave_pooled$annual_maxima
          ),
          hmax = list(
            parameters = gev_hmax_pooled$parameters,
            n_years = gev_hmax_pooled$n_years,
            annual_maxima = gev_hmax_pooled$annual_maxima
          ),
          wind_speed = list(
            parameters = gev_wind_pooled$parameters,
            n_years = gev_wind_pooled$n_years,
            annual_maxima = gev_wind_pooled$annual_maxima
          )
        ),
        gust_analysis = gust_factor_analysis,
        rogue_comparison = rogue_comparison,
        generated = Sys.time()
      )
    }
  ),

  # ========================================
  # Pre-computed Plots (for vignettes)
  # ========================================

  # All stations rogue wave scatter plot
  # Sample to max 2000 events to reduce HTML size (keep most extreme)
  targets::tar_target(
    plot_rogue_all,
    {
      events <- rogue_wave_events
      if (nrow(events) > 2000) {
        events <- events[order(-events$rogue_ratio), ][1:2000, ]
      }
      create_plot_rogue_all(events)
    }
  ),

  # Rogue waves by station subplot with rangeslider
  # Sample to max 500 events per station to reduce HTML size
  targets::tar_target(
    plot_rogue_by_station,
    {
      events <- rogue_wave_events
      if (nrow(events) > 2500) {
        # Keep top events per station
        events <- events |>
          dplyr::group_by(station_id) |>
          dplyr::slice_max(order_by = rogue_ratio, n = 500) |>
          dplyr::ungroup()
      }
      create_plot_rogue_by_station(events)
    }
  ),

  # Wind speed by Beaufort scale
  targets::tar_target(
    plot_wind_beaufort,
    create_plot_wind_beaufort(rogue_wave_conditions)
  ),

  # Week of year stacked bar
  targets::tar_target(
    plot_week_of_year,
    create_plot_week_of_year(rogue_wave_conditions)
  ),

  # Time of day bar plot
  targets::tar_target(
    plot_time_of_day,
    create_plot_time_of_day(rogue_wave_conditions)
  ),

  # Monthly wave height bar plot
  targets::tar_target(
    plot_monthly_wave,
    create_plot_monthly_wave(seasonal_means_wave)
  ),

  # Monthly wind speed bar plot
  targets::tar_target(
    plot_monthly_wind,
    create_plot_monthly_wind(seasonal_means_wind)
  ),

  # Annual trends line plot
  targets::tar_target(
    plot_annual_trends,
    create_plot_annual_trends(annual_trends_wave)
  ),

  # Return levels plots
  targets::tar_target(
    plot_return_levels_wave,
    create_plot_return_levels(return_levels_wave_pooled, variable = "wave")
  ),

  targets::tar_target(
    plot_return_levels_wind,
    create_plot_return_levels(return_levels_wind_pooled, variable = "wind")
  ),

  targets::tar_target(
    plot_return_levels_hmax,
    create_plot_return_levels(return_levels_hmax_pooled, variable = "hmax")
  ),

  # Per-station return level plots (GPD-based)
  targets::tar_target(
    plot_return_levels_per_station_wave,
    create_plot_return_levels_per_station(return_levels_per_station, "avg_wave")
  ),

  targets::tar_target(
    plot_return_levels_per_station_rogue,
    create_plot_return_levels_per_station(return_levels_per_station, "rogue_wave")
  ),

  targets::tar_target(
    plot_return_levels_per_station_wind,
    create_plot_return_levels_per_station(return_levels_per_station, "avg_wind")
  ),

  targets::tar_target(
    plot_return_levels_per_station_gust,
    create_plot_return_levels_per_station(return_levels_per_station, "wind_gust")
  ),

  # Gust factor plots
  targets::tar_target(
    plot_gust_by_category,
    create_plot_gust_by_category(gust_factor_analysis)
  ),

  targets::tar_target(
    plot_rogue_gusts,
    create_plot_rogue_gusts(gust_factor_analysis)
  ),

  # STL decomposition plot (pre-computed)
  targets::tar_target(
    plot_stl,
    create_plot_stl(wave_height_seasonal)
  ),

  # Rogue gust events (gust_ratio > 1.5)
  targets::tar_target(
    rogue_gust_events,
    {
      result <- analysis_data |>
        dplyr::filter(!is.na(.data$gust), !is.na(.data$wind_speed), .data$wind_speed > 0) |>
        dplyr::mutate(gust_ratio = .data$gust / .data$wind_speed) |>
        dplyr::filter(.data$gust_ratio > 1.5) |>
        dplyr::select(.data$time, .data$station_id, .data$wind_speed, .data$gust,
                      .data$gust_ratio, .data$wave_height, .data$hmax)
      validate_tibble_rows(result, "rogue_gust_events", min_rows = 1)
    }
  ),

  # Rogue gusts plots (new Rogue Gusts page)
  targets::tar_target(
    plot_rogue_gusts_all,
    create_plot_rogue_gusts_all(rogue_gust_events)
  ),

  targets::tar_target(
    plot_rogue_gusts_by_station,
    create_plot_rogue_gusts_by_station(rogue_gust_events)
  ),

  targets::tar_target(
    plot_gusts_vs_waves,
    create_plot_gusts_vs_waves(analysis_data)
  ),

  # Wave exceedance Manhattan and Q-Q (issue #116): one p-value per record from
  # p_hmax_exceedance(), N = ib_record_duration_s() / mean period. The Manhattan
  # draws only records with -log10(p) >= 2 to keep the published figure small
  # (the title reports the counts); the Q-Q keeps the whole upper tail. The
  # pre-plot data checks are in each figure's caption.
  targets::tar_target(
    plot_wave_manhattan,
    create_plot_wave_manhattan(analysis_data, min_nlog10_p = 2)
  ),

  targets::tar_target(
    plot_exceedance_qq,
    create_plot_exceedance_qq(analysis_data)
  ),

  # ========================================
  # Validation Reports (pointblank)
  # ========================================

  # Generate pointblank validation reports for the website
  targets::tar_target(
    validation_reports,
    generate_validation_reports(
      analysis_data = analysis_data,
      rogue_events = rogue_wave_events,
      output_dir = "docs/articles"
    )
  ),

  # ========================================
  # Trend Analysis: Outliers, Mann-Kendall, ACF
  # ========================================

  targets::tar_target(
    wave_outliers_iqr,
    detect_outliers_iqr(analysis_data, variable = "wave_height", multiplier = 1.5)
  ),

  targets::tar_target(
    wave_mann_kendall,
    mann_kendall_test(analysis_data, variable = "wave_height", time_col = "time")
  ),

  targets::tar_target(
    wave_acf_summary,
    compute_acf_summary(analysis_data, variable = "wave_height", max_lag = 48)
  ),

  # ========================================
  # Random Forest Wave Prediction
  # ========================================

  targets::tar_target(
    wave_features,
    prepare_wave_features(analysis_data, lags = 1:3)
  ),

  targets::tar_target(
    wave_rf_model,
    train_wave_model(wave_features, seed = 42),
    deployment = "worker"
  ),

  targets::tar_target(
    wave_rf_eval,
    evaluate_wave_model(wave_rf_model, wave_features)
  ),

  targets::tar_target(
    wave_rf_report,
    wave_model_report(wave_rf_model, wave_rf_eval)
  )
)
