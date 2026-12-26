# Every place that publishes a number of rogue waves must give the same number.
# One small database goes through the real target commands, the package
# functions, the published Parquet and the weekly email (irishbuoys#114).

count_plans <- c(
  "plan_wave_analysis.R", "plan_dashboard.R", "plan_dashboard_vignette.R",
  "plan_quality_control.R", "plan_wave_vignette.R", "plan_api.R", "plan_telemetry.R"
)

# Inside the last full week, so that the email sees the same rows. Two genuine
# rogue waves, both at M6; one of them with Hs of exactly 2 m. And five
# readings that a looser rule would count:
#   M3 a ratio of 2.4 in a sea of 1.5 m;
#   M4 a wave record repeated once, with a ratio of 2.3 (a sensor fault);
#   M5 a ratio of 5 (a sensor fault);
#   M2 ratios above 2 in rows whose quality flag is 9 (missing) or NA.
one_count_rows <- function() {
  t <- week_times(days = 5)
  i <- seq_along(t)
  sea <- function(station) {
    hs <- 2.6 + 0.3 * sin(i / 3)
    data.frame(
      time = t, station_id = station, wave_height = hs, hmax = 1.6 * hs,
      wave_period = 6 + sin(i / 5), tp = 9 + sin(i / 7),
      mean_wave_direction = 200 + i / 10, thtp = 205 + i / 9, sprtp = 30 + i / 8,
      wind_speed = 25, gust = 33, qc_flag = 0L
    )
  }
  set <- function(d, row, hs, hmax) {
    d$wave_height[row] <- hs
    d$hmax[row] <- hmax
    d
  }
  m2 <- set(set(sea("M2"), 30, 4, 9), 60, 4, 9)
  m2$qc_flag[30] <- 9L
  m2$qc_flag[60] <- NA_integer_
  m3 <- set(sea("M3"), 40, 1.5, 3.6)
  m4 <- sea("M4")
  record <- c("wave_height", "wave_period", "tp", "mean_wave_direction", "thtp", "sprtp")
  m4[51, record] <- m4[50, record]
  m4$hmax[51] <- 2.3 * m4$wave_height[51]
  m5 <- set(sea("M5"), 70, 3, 15)
  m6 <- set(set(sea("M6"), 20, 4, 9), 90, 2, 4.5)
  rbind(m2, m3, m4, m5, m6)
}

test_that("every published count of rogue waves is the same number", {
  db <- make_obs_db(one_count_rows())
  out <- run_targets(
    c(paste0("analysis_per_station_M", 2:6), "analysis_data", "rogue_wave_events",
      "rogue_wave_statistics", "rogue_comparison", "wave_vignette_rogue_table",
      "dashboard_buoy_data", "dash_vignette_rogue", "rogue_waves",
      "wave_record_periods", "rogue_by_type", "record_ratios", "wave_record_cautions",
      "api_rogue_waves", "telemetry_rogue_frequency"),
    count_plans, db, values = list(
      data_update = NULL, data_version = NULL,
      wave_record_periods_file = wave_record_file("wave_record_periods.csv")
    )
  )
  parquet <- flag_wave_faults(qc_filter_usable(one_count_rows()))
  email <- suppressMessages(generate_weekly_summary(db_path = db))
  html <- create_email_summary(email)$html_str
  counts <- c(
    analysis_page = nrow(out$rogue_wave_events),
    analysis_table = nrow(out$wave_vignette_rogue_table),
    statistics = out$rogue_wave_statistics$overall$rogue_count,
    by_station = sum(out$rogue_wave_statistics$by_station$rogue_count),
    comparison = out$rogue_comparison$n_events[1],
    analysis_data = sum(is_rogue_wave(out$analysis_data$hmax, out$analysis_data$wave_height)),
    dashboard = nrow(out$dash_vignette_rogue$rogue_waves),
    dashboard_storms = sum(out$dash_vignette_rogue$rogue_merged$`Rogue Wave?` == "Yes"),
    api = out$api_rogue_waves$data$n_events,
    by_type = sum(out$rogue_by_type$rogue_waves[out$rogue_by_type$station_id != "All"]),
    api_by_type = sum(out$api_rogue_waves$data$record_type_totals$rogue_waves),
    quality = nrow(out$rogue_waves),
    telemetry = sum(out$telemetry_rogue_frequency$rogue_events),
    parquet = sum(is_rogue_wave(parquet$hmax, parquet$wave_height, parquet$wave_fault)),
    email = sum(email$extreme_events$event_type == "Rogue Wave")
  )
  expect_equal(counts, stats::setNames(rep(2, length(counts)), names(counts)))
  expect_match(html, "Showing all 2 events", fixed = TRUE)
  # and they are the same readings
  expect_setequal(out$rogue_waves$hmax, c(9, 4.5))
  expect_setequal(out$rogue_wave_events$hmax, c(9, 4.5))
  expect_setequal(email$extreme_events$value[email$extreme_events$event_type == "Rogue Wave"], c(9, 4.5))
})

test_that("the telemetry figure states the rule and the number of events", {
  skip_if_not_installed("ggplot2")
  p <- eval_target("plan_telemetry.R", "plan_telemetry", "plot_telemetry_rogue_frequency", list(
    telemetry_rogue_frequency = data.frame(
      month = as.POSIXct(c("2024-01-01", "2024-02-01"), tz = "UTC"), station_id = "M6",
      total_observations = 700L, rogue_events = c(5L, 7L), rogue_pct = c(0.7, 1)
    )
  ))
  expect_match(p$labels$subtitle, rogue_wave_rule_text(), fixed = TRUE)
  expect_match(p$labels$subtitle, "12 events", fixed = TRUE)
})
