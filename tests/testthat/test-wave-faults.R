# Tests for R/wave_faults.R (irishbuoys#114): sensor-fault episodes are flagged
# as whole episodes and left out of Hmax-based figures, never deleted.

fault_rows <- function(...) {
  d <- data.frame(...)
  if (!"station_id" %in% names(d)) d$station_id <- "M2"
  d
}

at <- function(h) as.POSIXct("2026-10-23 00:00", tz = "UTC") + 3600 * h

test_that("the real M2 fault of 2026-10-23 is flagged as one episode, including the 2.77 row", {
  m2 <- read_m2_fault_fixture()
  f <- flag_wave_faults(m2)
  row <- function(hh) f[format(f$time, "%Y-%m-%d %H") == paste("2026-10-23", hh), ]
  # the 14:00 row alone is below any single-row bound
  expect_equal(round(row("14")$hmax / row("14")$wave_height, 2), 2.77)
  expect_true(row("14")$wave_fault)
  expect_equal(row("14")$wave_fault_reason, "episode")
  # the rows of the e-mail's rogue table
  for (hh in c("11", "14", "15", "16", "17", "18")) {
    expect_true(row(hh)$wave_fault, info = hh)
  }
  expect_equal(row("15")$wave_fault_reason, "ratio")
  expect_equal(row("10")$wave_fault_reason, "hmax_zero")
  # the stuck run to 2026-10-30 08:00 is in it, and the sensor recovers
  expect_true(f$wave_fault[f$time == as.POSIXct("2026-10-30 08:00", tz = "UTC")])
  expect_false(any(f$wave_fault[f$time > as.POSIXct("2026-10-30 10:00", tz = "UTC")]))
  # the hours before the fault stay in
  expect_false(any(f$wave_fault[f$time < as.POSIXct("2026-10-23 09:00", tz = "UTC")]))
})

test_that("a per-row bound alone would have missed rows of that episode (control)", {
  m2 <- read_m2_fault_fixture()
  bound <- .wave_fault_rules$max_hmax_hs_ratio
  by_row <- !is.na(m2$hmax) & m2$hmax > bound * m2$wave_height
  f <- flag_wave_faults(m2)
  expect_gt(sum(f$wave_fault), sum(by_row))
  expect_true(any(f$wave_fault & !by_row & m2$hmax > 0))
})

test_that("genuine rogue events survive: no row of them is flagged", {
  g <- utils::read.csv(test_path("fixtures", "genuine_rogue_events.csv"),
                       stringsAsFactors = FALSE)
  g$time <- as.POSIXct(g$time, format = "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
  f <- flag_wave_faults(g)
  centre <- format(f$time, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC") == f$event_time
  expect_equal(sum(centre), 20L)
  ratio <- f$hmax / f$wave_height
  expect_true(all(ratio[centre] > 2 & ratio[centre] <= 2.6))
  expect_false(any(f$wave_fault[centre]))
})

test_that("rows exactly on each bound: ratio 3 is kept, just above is flagged", {
  hs <- 4
  d <- fault_rows(time = at(c(0, 10, 20)), wave_height = hs,
                  hmax = c(3 * hs, 3 * hs + 0.001, 2 * hs),
                  wave_period = c(7, 8, 9))
  f <- flag_wave_faults(d)
  expect_equal(f$wave_fault, c(FALSE, TRUE, FALSE))
  expect_equal(f$wave_fault_reason[2], "ratio")
})

test_that("Hmax of 0, Hmax below Hs and Hmax equal to Hs are told apart", {
  d <- fault_rows(time = at(c(0, 10, 20, 30)),
                  wave_height = c(3, 3, 3, 3),
                  hmax = c(0, 2.9, 3, 5), wave_period = 5:8)
  f <- flag_wave_faults(d)
  expect_equal(f$wave_fault_reason, c("hmax_zero", "hmax_below_hs", NA, NA))
})

test_that("missing values are not faults", {
  d <- fault_rows(time = at(c(0, 10)), wave_height = c(NA, 3),
                  hmax = c(5, NA), wave_period = c(7, 8))
  expect_false(any(flag_wave_faults(d)$wave_fault))
})

test_that("stuck: 6 identical Hs and period rows are flagged, 5 are not", {
  mk <- function(n) fault_rows(time = at(seq_len(n) - 1), wave_height = 2.695,
                               hmax = 4, wave_period = 4.922)
  expect_equal(sum(flag_wave_faults(mk(5))$wave_fault), 0L)
  expect_equal(sum(flag_wave_faults(mk(6))$wave_fault), 6L)
  expect_equal(unique(flag_wave_faults(mk(6))$wave_fault_reason), "hs_stuck")
})

test_that("stuck needs the period too, and a gap ends the run", {
  hs_only <- fault_rows(time = at(0:7), wave_height = 1.2, hmax = 2,
                        wave_period = c(5, 5.1, 5.2, 5.3, 5.4, 5.5, 5.6, 5.7))
  expect_false(any(flag_wave_faults(hs_only)$wave_fault))
  no_period <- hs_only[, c("time", "station_id", "wave_height", "hmax")]
  expect_false(any(flag_wave_faults(no_period)$wave_fault))
  gap <- fault_rows(time = at(c(0:2, 10:12)), wave_height = 1.2, hmax = 2,
                    wave_period = 6)
  expect_false(any(flag_wave_faults(gap)$wave_fault))
})

test_that("episodes: rows within 3 h of each other merge, further apart do not", {
  ok <- flag_wave_faults(fault_rows(
    time = at(0:6), wave_height = 3, hmax = c(12, 5, 5, 12, 5, 5, 5),
    wave_period = c(5, 6, 7, 8, 9, 10, 11)
  ))
  # rows 0 and 3 are 3 h apart: one episode, rows 1 and 2 go with it
  expect_equal(ok$wave_fault, c(TRUE, TRUE, TRUE, TRUE, TRUE, FALSE, FALSE))
  far <- flag_wave_faults(fault_rows(
    time = at(0:7), wave_height = 3, hmax = c(12, 5, 5, 5, 12, 5, 5, 5),
    wave_period = 5:12
  ))
  # 4 h apart: two episodes, padded by 1 h; rows 2 and 3 are in neither
  expect_equal(far$wave_fault, c(TRUE, TRUE, FALSE, TRUE, TRUE, TRUE, FALSE, FALSE))
})

test_that("episodes never cross stations", {
  d <- rbind(
    fault_rows(time = at(0:3), station_id = "M2", wave_height = 3,
               hmax = c(12, 5, 5, 5), wave_period = 5:8),
    fault_rows(time = at(0:3), station_id = "M3", wave_height = 3,
               hmax = c(5, 5, 5, 5), wave_period = 5:8)
  )
  f <- flag_wave_faults(d)
  expect_true(any(f$wave_fault[f$station_id == "M2"]))
  expect_false(any(f$wave_fault[f$station_id == "M3"]))
})

test_that("row order is kept and no row is dropped", {
  m2 <- read_m2_fault_fixture()
  shuffled <- m2[sample(nrow(m2)), ]
  f <- flag_wave_faults(shuffled)
  expect_equal(f$time, shuffled$time)
  expect_equal(nrow(f), nrow(m2))
  expect_equal(f$wave_fault[order(f$time)], flag_wave_faults(m2)$wave_fault)
})

test_that("mask_faulty_hmax blanks Hmax only, keeps Hs and the raw value", {
  m2 <- read_m2_fault_fixture()
  m <- mask_faulty_hmax(m2)
  expect_equal(nrow(m), nrow(m2))
  expect_true(all(is.na(m$hmax[m$wave_fault])))
  expect_equal(m$hmax_raw, m2$hmax)
  expect_equal(m$wave_height, m2$wave_height)
  expect_equal(m$hmax[!m$wave_fault], m2$hmax[!m$wave_fault])
})

test_that("summarise_wave_faults counts rows per station", {
  d <- rbind(
    fault_rows(time = at(0:3), station_id = "M2", wave_height = 3,
               hmax = c(12, 5, 5, 5), wave_period = 5:8),
    fault_rows(time = at(0:1), station_id = "M3", wave_height = 3,
               hmax = c(5, 5), wave_period = 5:6)
  )
  s <- summarise_wave_faults(flag_wave_faults(d))
  expect_equal(s$station_id, c("M2", "M3"))
  expect_equal(s$n_rows, c(4L, 2L))
  expect_equal(s$n_fault, c(2L, 0L))
  expect_equal(s$n_episode_only, c(1L, 0L))
})

test_that("bad input aborts with a message", {
  expect_error(flag_wave_faults(1:3), "must be a data frame")
  expect_error(flag_wave_faults(data.frame(time = 1)), "Missing")
  d <- fault_rows(time = "2026-10-23", wave_height = 3, hmax = 5)
  expect_error(flag_wave_faults(d), "date-times")
  empty <- data.frame(time = as.POSIXct(character(), tz = "UTC"),
                      station_id = character(), wave_height = numeric(),
                      hmax = numeric())
  expect_equal(nrow(flag_wave_faults(empty)), 0L)
})

test_that("the ratio bound has one home, shared with the storm summary", {
  expect_equal(formals(storm_valid_reading)$max_ratio, quote(.wave_fault_rules$max_hmax_hs_ratio))
  expect_false(exists("storm_max_hmax_hs_ratio"))
  expect_true(storm_valid_reading(9, 3))
  expect_false(storm_valid_reading(9.01, 3))
  src <- paste(deparse(body(irishbuoys:::.ib_exceedance_prep)), collapse = " ")
  expect_no_match(src, "> 3)", fixed = TRUE)
  expect_match(src, ".wave_fault_rules", fixed = TRUE)
})

test_that("the seed record: faults stay a small share and kept rogue events stay plausible", {
  path <- test_path("..", "..", "docs", "vignettes", "data", "buoy_data.parquet")
  skip_if_not(file.exists(path))
  d <- as.data.frame(arrow::read_parquet(path))
  f <- flag_wave_faults(d)
  s <- summarise_wave_faults(f)
  expect_true(all(s$share_fault < 0.06))
  rogue <- !is.na(f$hmax) & f$wave_height >= 2 & f$hmax > 2 * f$wave_height
  kept <- rogue & !f$wave_fault
  expect_gt(sum(kept) / sum(rogue), 0.9)
  expect_lte(max((f$hmax / f$wave_height)[kept]), .wave_fault_rules$max_hmax_hs_ratio)
  # every rogue event lost to a ratio test really is above the bound
  lost_ratio <- rogue & f$wave_fault_reason %in% "ratio"
  expect_true(all((f$hmax / f$wave_height)[lost_ratio] > .wave_fault_rules$max_hmax_hs_ratio))
})

# ---- rogue-wave detection and statistics on a database ----------------------

fault_and_genuine_db <- function(env = parent.frame()) {
  m2 <- read_m2_fault_fixture()
  i <- seq_along(m2$time)
  hs <- 2.2 + 0.3 * sin(i / 3)
  m6 <- data.frame(time = m2$time, station_id = "M6", wave_height = hs,
                   hmax = 1.6 * hs, wave_period = 6 + sin(i / 5), qc_flag = 1L)
  m6$wave_height[40] <- 4
  m6$hmax[40] <- 9                        # a clean rogue wave, ratio 2.25
  make_obs_db(rbind(m2, m6), env = env)
}

test_that("detect_rogue_waves lists the clean rogue wave, not the fault rows, and counts them", {
  db <- fault_and_genuine_db()
  con <- connect_duckdb(db_path = db)
  on.exit(DBI::dbDisconnect(con))
  res <- suppressMessages(detect_rogue_waves(con))
  expect_equal(res$station_id, "M6")
  expect_equal(res$hmax, 9)
  # the six rows of the M2 fault that met the rule (ratio 2.77 to 8.1)
  expect_equal(attr(res, "n_suspect_excluded"), 6L)
})

test_that("detect_rogue_waves: a start_date inside the episode still sees it (context)", {
  db <- fault_and_genuine_db()
  con <- connect_duckdb(db_path = db)
  on.exit(DBI::dbDisconnect(con))
  # starts after the first symptoms (10:00) but before the 14:00 row (2.77)
  res <- suppressMessages(detect_rogue_waves(
    con, start_date = as.POSIXct("2026-10-23 13:30", tz = "UTC"),
    stations = "M2"
  ))
  expect_equal(nrow(res), 0L)
  expect_equal(attr(res, "n_suspect_excluded"), 5L)
})

test_that("analyze_rogue_statistics leaves the fault out and reports how many", {
  db <- fault_and_genuine_db()
  con <- connect_duckdb(db_path = db)
  on.exit(DBI::dbDisconnect(con))
  st <- suppressMessages(analyze_rogue_statistics(con))
  expect_equal(st$overall$rogue_count, 1L)
  expect_equal(st$overall$max_hmax, 9)
  expect_gt(st$overall$suspect_excluded, 6L)
  expect_equal(st$by_station$suspect_excluded[st$by_station$station_id == "M6"], 0L)
  expect_gt(st$by_station$suspect_excluded[st$by_station$station_id == "M2"], 6L)
})
