#' Targets Plan: Joint Distribution Analysis
#'
#' This plan analyzes joint distributions and dependencies between buoys,
#' including cross-correlations, time-lagged predictions, and copula models.
#'
#' @name plan_joint_analysis
NULL

plan_joint_analysis <- list(

  # The committed station snapshot (positions, depths, source place names) as
  # a tracked file: editing it, or rebuilding it, makes every target that reads
  # station positions, depths or names out of date. Targets whose function
  # reads the snapshot itself name `station_snapshot_file` in their command
  # for that reason (tests/testthat/test-station-reference.R checks it).
  targets::tar_target(
    station_snapshot_file,
    "inst/extdata/station_snapshot.csv",
    format = "file"
  ),

  # Station information and distance matrix
  targets::tar_target(
    station_info,
    {
      station_snapshot_file
      get_station_info()
    }
  ),

  targets::tar_target(
    station_distances,
    station_distance_matrix(station_info)
  ),

  # Which station pairs have open water between them: EMODnet elevations
  # sampled along each straight line, committed with source and fetch date
  # (written by inst/scripts/build_station_snapshot.R). A pair whose line
  # crosses land has no expected lag.
  targets::tar_target(
    station_paths_file,
    "inst/extdata/station_paths.csv",
    format = "file"
  ),

  targets::tar_target(
    station_paths,
    {
      station_snapshot_file
      station_paths_file
      read_station_paths()
    }
  ),

  # Expected swell travel time from M6, computed from the distances and paths above
  targets::tar_target(
    m6_expected_lag_table,
    expected_lag_table(station_distances, from = "M6", paths = station_paths)
  ),

  targets::tar_target(
    m6_expected_lag_summary,
    expected_lag_summary(station_distances, from = "M6", paths = station_paths)
  ),

  targets::tar_target(
    m6_expected_lag_note,
    expected_lag_note(paths = station_paths)
  ),

  # The sentence under the pair-correlation table: the reference period and its speed
  targets::tar_target(
    pair_expected_lag_note,
    expected_lag_note(swell_reference_period_s, paths = station_paths)
  ),

  # Caveat shown beside every displayed depth (what the depth is, and where
  # the NDBC cross-check disagrees), built from the snapshot
  targets::tar_target(
    station_depth_note,
    {
      station_snapshot_file
      station_depth_caveat(get_station_reference())
    }
  ),

  # Drift check: committed station snapshot vs live ERDDAP. Warns on a
  # difference, only informs when ERDDAP cannot be reached, and never errors,
  # so an outage cannot break the pipeline or the storm alert.
  targets::tar_target(
    station_drift,
    {
      station_snapshot_file
      check_station_drift()
    },
    cue = targets::tar_cue(mode = "always")
  ),

  # Cross-correlation analysis for wave height
  targets::tar_target(
    pair_correlations_wave,
    {
      # Use analysis_data from plan_wave_analysis
      station_snapshot_file  # distances come from the snapshot
      station_paths_file     # and the land check from the paths file
      analyze_station_pairs(analysis_data, variable = "wave_height", max_lag = 48)
    }
  ),

  # Cross-correlation analysis for wind speed
  targets::tar_target(
    pair_correlations_wind,
    {
      station_snapshot_file
      station_paths_file
      analyze_station_pairs(analysis_data, variable = "wind_speed", max_lag = 48)
    }
  ),

  # Cross-correlation analysis for hmax
  targets::tar_target(
    pair_correlations_hmax,
    {
      station_snapshot_file
      station_paths_file
      analyze_station_pairs(analysis_data, variable = "hmax", max_lag = 48)
    }
  ),

  # M6 prediction models - M6 is furthest offshore
  targets::tar_target(
    m6_predicts_m2_wave,
    predict_station_lagged(analysis_data, "M6", "M2", "wave_height")
  ),

  targets::tar_target(
    m6_predicts_m3_wave,
    predict_station_lagged(analysis_data, "M6", "M3", "wave_height")
  ),

  targets::tar_target(
    m6_predicts_m4_wave,
    predict_station_lagged(analysis_data, "M6", "M4", "wave_height")
  ),

  targets::tar_target(
    m6_predicts_m5_wave,
    predict_station_lagged(analysis_data, "M6", "M5", "wave_height")
  ),

  # Combine M6 predictions
  targets::tar_target(
    m6_prediction_summary,
    {
      predictions <- list(
        M2 = m6_predicts_m2_wave,
        M3 = m6_predicts_m3_wave,
        M4 = m6_predicts_m4_wave,
        M5 = m6_predicts_m5_wave
      )

      # Extract summary metrics
      data.frame(
        target_station = names(predictions),
        lag_hours = sapply(predictions, function(x) x$lag_hours),
        r_squared = sapply(predictions, function(x) x$r_squared),
        rmse = sapply(predictions, function(x) x$rmse),
        n_obs = sapply(predictions, function(x) x$n_obs),
        distance_km = c(
          station_distances["M6", "M2"],
          station_distances["M6", "M3"],
          station_distances["M6", "M4"],
          station_distances["M6", "M5"]
        ),
        row.names = NULL,
        stringsAsFactors = FALSE
      )
    }
  ),

  # The sentences under the M6 table, written from its numbers
  targets::tar_target(
    m6_prediction_text,
    prediction_summary_text(m6_prediction_summary, "M6")
  ),

  # The sign convention of every lag on the page
  targets::tar_target(
    lag_sign_text,
    lag_sign_note
  ),

  # Joint extreme analysis for wave height
  targets::tar_target(
    joint_extremes_wave,
    analyze_joint_extremes(analysis_data, "wave_height", threshold_quantile = 0.95)
  ),

  # Joint extreme analysis for hmax
  targets::tar_target(
    joint_extremes_hmax,
    analyze_joint_extremes(analysis_data, "hmax", threshold_quantile = 0.95)
  ),

  # Copula analysis for adjacent station pairs (in-memory, safe for crew workers)
  # M6-M2: far-west Atlantic station to the Irish Sea station
  targets::tar_target(
    copula_m6_m2_wave,
    fit_bivariate_copula(analysis_data, "M6", "M2", "wave_height", "gumbel"),
    deployment = "worker"
  ),

  # M6-M5: far-west Atlantic station to the south-east-coast station
  targets::tar_target(
    copula_m6_m5_wave,
    fit_bivariate_copula(analysis_data, "M6", "M5", "wave_height", "gumbel"),
    deployment = "worker"
  ),

  # M2-M3: Irish Sea station and south-west-coast station (not neighbours)
  targets::tar_target(
    copula_m2_m3_wave,
    fit_bivariate_copula(analysis_data, "M2", "M3", "wave_height", "gumbel"),
    deployment = "worker"
  ),

  # Adjacent ring: 5 geographically adjacent pairs (was C(5,2)=10).
  # Ring order (as chosen on the earlier, wrong map; revisit with the corrected positions):
  # M6 → M5 → M4 → M3 → M2 → M6.
  # Non-adjacent pairs (M6-M3, M6-M4, M2-M4, M2-M5, M3-M5) removed to halve
  # copula runtime (~2.5 min saved per tar_make). Restored if needed for
  # cross-network dependence analysis.
  targets::tar_target(
    copula_m3_m4_wave,
    fit_bivariate_copula(analysis_data, "M3", "M4", "wave_height", "gumbel"),
    deployment = "worker"
  ),

  targets::tar_target(
    copula_m4_m5_wave,
    fit_bivariate_copula(analysis_data, "M4", "M5", "wave_height", "gumbel"),
    deployment = "worker"
  ),

  # Copula summary — 5 adjacent pairs
  targets::tar_target(
    copula_summary,
    {
      copulas <- list(
        `M6-M2` = copula_m6_m2_wave,
        `M6-M5` = copula_m6_m5_wave,
        `M2-M3` = copula_m2_m3_wave,
        `M3-M4` = copula_m3_m4_wave,
        `M4-M5` = copula_m4_m5_wave
      )

      data.frame(
        pair = names(copulas),
        kendall_tau = sapply(copulas, function(x) {
          if (is.null(x$error)) x$tau else NA
        }),
        upper_tail_dep = sapply(copulas, function(x) {
          if (is.null(x$error)) x$tail_dependence$upper else NA
        }),
        lower_tail_dep = sapply(copulas, function(x) {
          if (is.null(x$error)) x$tail_dependence$lower else NA
        }),
        n_obs = sapply(copulas, function(x) {
          if (is.null(x$error)) x$n_obs else NA
        }),
        row.names = NULL,
        stringsAsFactors = FALSE
      )
    }
  ),

  # Combined summary for vignette
  targets::tar_target(
    joint_analysis_results,
    list(
      station_info = station_info,
      station_distances = station_distances,
      pair_correlations = list(
        wave_height = pair_correlations_wave,
        wind_speed = pair_correlations_wind,
        hmax = pair_correlations_hmax
      ),
      m6_predictions = m6_prediction_summary,
      joint_extremes = list(
        wave_height = joint_extremes_wave,
        hmax = joint_extremes_hmax
      ),
      copula_summary = copula_summary
    )
  )
)
