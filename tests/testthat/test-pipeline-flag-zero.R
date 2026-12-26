# ERDDAP delivers every row with quality flag 0 (not checked). A pipeline step
# that kept flag 1 only would silently return nothing, so these tests run the
# real targets on a database in which every flag is 0.

flag_zero_db <- function(env = parent.frame()) {
  t <- week_times(days = 3)
  n <- length(t)
  rows <- data.frame(
    time = t, station_id = "M3", qc_flag = 0L,
    wave_height = 3 + 0.2 * sin(seq_len(n)),
    wave_period = 8 + sin(seq_len(n) / 2)
  )
  rows$hmax <- 1.6 * rows$wave_height
  rows$hmax[30] <- 2.4 * rows$wave_height[30] # one plausible rogue wave
  rows$wave_height[50] <- 16                  # one wave-height outlier
  rows$hmax[50] <- 26
  rows$wave_period[50] <- 14                  # as long as so high a sea needs
  make_obs_db(rows, env = env)
}

run_qc_target <- function(target, db) {
  suppressMessages(eval_target(
    "plan_quality_control.R", "plan_quality_control", target,
    list(data_version = 1, connect_duckdb = function(...) {
      irishbuoys::connect_duckdb(db_path = db)
    })
  ))
}

test_that("rogue_waves finds the rogue wave when every quality flag is 0", {
  got <- run_qc_target("rogue_waves", flag_zero_db())
  expect_equal(nrow(got), 1L)
  expect_equal(got$station_id, "M3")
  expect_equal(got$height_ratio, 2.4, tolerance = 1e-6)
})

test_that("rogue_waves leaves out missing-flag rows and sensor faults", {
  db <- flag_zero_db()
  con <- connect_duckdb(db_path = db)
  rows <- dplyr::collect(dplyr::tbl(con, "buoy_data"))
  rows <- rows[order(rows$time), ]
  DBI::dbDisconnect(con)

  missing_flag <- rows
  missing_flag$qc_flag[30] <- 9L
  expect_equal(nrow(run_qc_target("rogue_waves", make_obs_db(missing_flag))), 0L)

  faulty <- rows
  faulty$hmax[30] <- 5 * faulty$wave_height[30] # not a possible wave
  expect_equal(nrow(run_qc_target("rogue_waves", make_obs_db(faulty))), 0L)
})

test_that("outlier_check finds the outliers when every quality flag is 0", {
  got <- run_qc_target("outlier_check", flag_zero_db())
  expect_setequal(got$variable, c("wave_height", "hmax"))
})
