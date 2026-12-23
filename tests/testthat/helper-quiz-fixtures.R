# Fixtures for the problem-audit quiz tests. There is no local targets store
# (it exists only in the CI cache), so the reducers and the builder are
# exercised on tables shaped like the real upstream targets. The real answers
# are proven by the CI build.

quiz_stations <- c("M2", "M3", "M4", "M5", "M6")

# Raw upstream targets, with the column names the real targets have.
quiz_fixture_upstream <- function() {
  list(
    wave_vignette_missing_summary = data.frame(
      station_id = quiz_stations,
      total_days = c(2400, 2410, 1500, 2395, 2380),
      days_wave_obs = c(2380, 2340, 1350, 2300, 2350),
      days_wind_obs = c(2390, 2300, 1400, 2380, 2300),
      days_hmax_obs = c(2370, 2330, 1340, 2290, 2345),
      pct_wave = c(99.2, 97.1, 90.0, 96.0, 98.7),
      pct_wind = c(99.6, 95.4, 93.3, 99.4, 96.6),
      pct_hmax = c(98.8, 96.7, 89.3, 95.6, 98.5),
      stringsAsFactors = FALSE
    ),
    wave_vignette_gpd_params = data.frame(
      variable = rep(c("Avg Wave", "Rogue Wave", "Wind Gust"), each = 5),
      station = rep(quiz_stations, 3),
      threshold_value = 1,
      n_exceedances = c(
        500, 480, 470, 460, 450,
        120, 95, 140, 60, 110,
        310, 300, 290, 280, 270
      ),
      scale = 1,
      shape = c(
        0.10, 0.11, 0.12, 0.13, 0.14,
        -0.05, 0.02, 0.04, 0.06, 0.08,
        -0.20, -0.02, -0.10, 0.03, -0.15
      ),
      se_scale = 0.1,
      se_shape = 0.1,
      stringsAsFactors = FALSE
    ),
    wave_vignette_threshold_sens = data.frame(
      threshold = c("low", "medium", "high"),
      quantile = c("90%", "95%", "99%"),
      u = c(3, 4, 6),
      n_exceed = c(900, 450, 90),
      scale = 1,
      shape = 0.1,
      stringsAsFactors = FALSE
    ),
    wave_vignette_gev_pooled_params = data.frame(
      Variable = c("Signif Wave", "Max Wave", "Wind Speed"),
      Location = 1, Scale = 1, Shape = 0.1,
      N_years = c(8, 8, 7),
      stringsAsFactors = FALSE
    ),
    return_levels_per_station = data.frame(
      return_period = rep(c(1, 5, 10), times = 10),
      return_level = c(
        rep(c(8, 9, 10), 1), rep(c(7, 8.5, 9.1), 1), rep(c(6, 7, 7.9), 1),
        rep(c(7.5, 8, 8.9), 1), rep(c(6.5, 7.2, 8.2), 1),
        rep(c(20, 22, 25), 5)
      ),
      station = rep(rep(quiz_stations, each = 3), 2),
      variable = rep(c("avg_wave", "rogue_wave"), each = 15),
      stringsAsFactors = FALSE
    ),
    rogue_wave_events = data.frame(
      station_id = rep(quiz_stations, times = c(40, 31, 12, 25, 18)),
      rogue_ratio = 2.1,
      stringsAsFactors = FALSE
    ),
    missing_data_grid = data.frame(
      station_id = "M2",
      date = as.Date("2026-12-01") + 0:9,
      stringsAsFactors = FALSE
    )
  )
}

# Reducer outputs, as the plan_quiz.R targets produce them.
quiz_fixture_sources <- function() {
  u <- quiz_fixture_upstream()
  list(
    missing = quiz_reduce_missing(u$wave_vignette_missing_summary),
    gpd = quiz_reduce_gpd(u$wave_vignette_gpd_params),
    threshold = quiz_reduce_threshold(u$wave_vignette_threshold_sens),
    gev = quiz_reduce_gev(u$wave_vignette_gev_pooled_params),
    return_levels = quiz_reduce_return_levels(u$return_levels_per_station),
    rogue = quiz_reduce_rogue(u$rogue_wave_events)
  )
}

# A project file that tests read (plan sources, vignettes). NA when the test is
# run from an installed package, where the source tree is absent.
quiz_project_file <- function(rel) {
  candidates <- c(
    testthat::test_path("..", "..", rel),
    file.path(getwd(), rel),
    file.path(getwd(), "..", "..", rel)
  )
  hit <- candidates[file.exists(candidates)]
  if (length(hit) == 0L) NA_character_ else normalizePath(hit[1L])
}

quiz_asset_file <- function(name) {
  p <- system.file("quiz", name, package = "irishbuoys")
  if (nzchar(p)) p else quiz_project_file(file.path("inst", "quiz", name))
}
