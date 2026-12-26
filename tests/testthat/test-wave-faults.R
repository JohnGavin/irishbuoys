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
                  hmax = c(0, 2.8, 3, 5), wave_period = 5:8)
  f <- flag_wave_faults(d)
  expect_equal(f$wave_fault_reason, c("hmax_zero", "hmax_below_hs", NA, NA))
})

test_that("calm sea is not a fault: coarse steps give odd ratios and an Hmax one step below Hs", {
  # recorded M2 readings: ratios of 4 to 5.3 with Hs of 0.12 to 0.47 m, and Hmax
  # one reporting step below Hs (the last two rows)
  d <- fault_rows(time = at(10 * 0:6),
                  wave_height = c(0.117, 0.234, 0.352, 0.469, 0.469, 0.625, 1.016),
                  hmax = c(0.625, 1.094, 1.406, 1.563, 0.313, 0.469, 0.938), wave_period = 3:9)
  f <- flag_wave_faults(d)
  expect_false(any(f$wave_fault))
  expect_equal(mask_wave_faults(d)$hmax, d$hmax)
  # the limits still hold where the sea is not calm
  rough <- fault_rows(time = at(10 * 0:3), wave_height = c(0.5, 0.5, 4.688, 4.688),
                      hmax = c(1.5, 1.6, 4.375, 4.532), wave_period = 3:6)
  expect_equal(flag_wave_faults(rough)$wave_fault_reason, c(NA, "ratio", "hmax_below_hs", NA))
  # and an Hmax that no calm sea can hold is a fault: M3, 2026-03-14 22:00
  spike <- fault_rows(time = at(0), wave_height = 0.352, hmax = 2.813, wave_period = 3)
  expect_equal(flag_wave_faults(spike)$wave_fault_reason, "ratio")
})

test_that("missing values are not faults", {
  d <- fault_rows(time = at(c(0, 10)), wave_height = c(NA, 3),
                  hmax = c(5, NA), wave_period = c(7, 8))
  expect_false(any(flag_wave_faults(d)$wave_fault))
})

# A steady wave record of `n` hourly rows, every column repeated.
repeated <- function(n, ..., start = 0) {
  fault_rows(time = at(start + seq_len(n) - 1), wave_height = 2.695, hmax = 4 + seq_len(n) / 100,
             wave_period = 4.922, tp = 8.2, mean_wave_direction = 210,
             thtp = 215.1, sprtp = 30.4, ...)
}

test_that("stuck: with directions and spread recorded, two identical records are enough", {
  one <- flag_wave_faults(repeated(1))
  expect_false(any(one$wave_fault | one$wave_stuck))
  two <- flag_wave_faults(repeated(2))
  expect_equal(two$wave_stuck, c(TRUE, TRUE))
  expect_equal(two$wave_fault_reason, c("hs_stuck", "hs_stuck"))
})

test_that("the real M4 repeat of 2026-01-11 is flagged, with its two former rogue waves", {
  # recorded rows, 16:00 to 23:00 UTC (committed seed data)
  m4 <- fault_rows(
    time = as.POSIXct("2026-01-11 16:00", tz = "UTC") + 3600 * 0:7, station_id = "M4",
    wave_height = c(3.750, rep(3.164, 4), rep(5.039, 3)),
    hmax = c(5.781, 5.156, 5.000, 6.719, 6.563, 8.438, 6.875, 7.813),
    wave_period = c(7.617, rep(6.797, 4), rep(8.086, 3)),
    tp = c(10.547, rep(9.141, 4), rep(9.961, 3)),
    mean_wave_direction = c(229, rep(215, 4), rep(246, 3)),
    thtp = c(241.875, rep(229.219, 4), rep(247.5, 3)),
    sprtp = c(92.813, rep(143.438, 4), rep(87.188, 3))
  )
  f <- flag_wave_faults(m4)
  expect_equal(f$wave_stuck, c(FALSE, rep(TRUE, 7)))
  expect_equal(sum(is_rogue_wave(m4$hmax, m4$wave_height)), 2L)
  expect_equal(sum(is_rogue_wave(m4$hmax, m4$wave_height, f$wave_fault)), 0L)
})

test_that("a direction or the spread that still changes means the record is not stuck", {
  for (col in c("tp", "mean_wave_direction", "thtp", "sprtp")) {
    d <- repeated(30)
    d[[col]] <- d[[col]] + seq_len(30)
    f <- flag_wave_faults(d)
    expect_false(any(f$wave_stuck), info = col)
    expect_false(any(f$wave_fault), info = col)
  }
})

test_that("the rows needed rise as fewer directions are recorded", {
  stuck_rows <- function(n, missing) {
    d <- repeated(n)
    d[missing] <- NA_real_
    sum(flag_wave_faults(d)$wave_stuck)
  }
  # three of four: the spread, or the mean direction, was not recorded
  expect_equal(stuck_rows(2, "sprtp"), 2L)
  expect_equal(stuck_rows(2, "mean_wave_direction"), 2L)
  # two of four
  expect_equal(stuck_rows(3, c("sprtp", "mean_wave_direction")), 0L)
  expect_equal(stuck_rows(4, c("sprtp", "mean_wave_direction")), 4L)
  # none: chance runs reach 23 rows in the record (M6, early 2019)
  none <- c("tp", "mean_wave_direction", "thtp", "sprtp")
  expect_equal(stuck_rows(23, none), 0L)
  expect_equal(stuck_rows(24, none), 24L)
  # a table without the columns is the same as one in which they are empty
  d <- repeated(24)
  expect_equal(sum(flag_wave_faults(d[setdiff(names(d), none)])$wave_stuck), 24L)
  expect_equal(sum(flag_wave_faults(d[-1, setdiff(names(d), none)])$wave_stuck), 0L)
})

test_that("stuck needs the period, and a gap ends the run", {
  d <- repeated(30)
  expect_false(any(flag_wave_faults(d[setdiff(names(d), "wave_period")])$wave_fault))
  gap <- rbind(repeated(1), repeated(1, start = 4))
  expect_false(any(flag_wave_faults(gap)$wave_stuck))
  near <- rbind(repeated(1), repeated(1, start = 3))
  expect_true(all(flag_wave_faults(near)$wave_stuck))
})

test_that("Hmax of 0 in calm sea is a floor, not a fault, and has no margin", {
  limit <- .wave_fault_rules$hmax_floor_hs
  d <- fault_rows(time = at(0:4), wave_height = c(0.35, 0.3, 0.234, 0.3, 0.35),
                  hmax = c(0.6, 0.5, 0, 0.5, 0.6), wave_period = 3:7)
  f <- flag_wave_faults(d)
  expect_false(any(f$wave_fault))
  expect_equal(f$wave_fault_reason, c(NA, NA, "hmax_floor", NA, NA))
  # its Hmax is missing, its Hs stays, the hours beside it are untouched
  m <- mask_wave_faults(d)
  expect_equal(m$hmax, c(0.6, 0.5, NA, 0.5, 0.6))
  expect_equal(m$wave_height, d$wave_height)
  # at the limit it is a fault, just below it is not
  edge <- fault_rows(time = at(c(0, 10)), wave_height = c(limit, limit - 0.001),
                     hmax = 0, wave_period = 5:6)
  expect_equal(flag_wave_faults(edge)$wave_fault_reason, c("hmax_zero", "hmax_floor"))
})

test_that("a calm zero inside a fault episode belongs to the episode", {
  d <- fault_rows(time = at(0:2), wave_height = c(3, 0.3, 3), hmax = c(12, 0, 12),
                  wave_period = 5:7)
  expect_equal(flag_wave_faults(d)$wave_fault_reason, c("ratio", "episode", "ratio"))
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

test_that("mask_wave_faults also blanks Hs in the stuck record, and only there", {
  m2 <- read_m2_fault_fixture()
  m <- mask_wave_faults(m2)
  expect_equal(sum(m$wave_stuck), 162L)  # 15:00 on the 23rd to 08:00 on the 30th
  expect_true(all(is.na(m$wave_height[m$wave_stuck])))
  expect_equal(m$wave_height[!m$wave_stuck], m2$wave_height[!m$wave_stuck])
  # rows of the episode with a moving Hs keep it
  expect_gt(sum(m$wave_fault & !is.na(m$wave_height)), 0L)
  expect_equal(m$wave_height_raw, m2$wave_height)
  expect_equal(m$hmax, mask_faulty_hmax(m2)$hmax)
  expect_equal(nrow(m), nrow(m2))
})

test_that("summarise_wave_faults keeps faults, rogue waves, Hs and calm zeros apart", {
  d <- rbind(
    fault_rows(time = at(0:4), station_id = "M2", wave_height = c(3, 3, 3, NA, 3),
               hmax = c(5, 12, 5, NA, 5), wave_period = 5:9),
    fault_rows(time = at(0:1), station_id = "M3", wave_height = c(0.2, 0.3),
               hmax = c(0, 0.5), wave_period = 5:6)
  )
  d$time[4] <- at(2) + 1800          # an hour of the episode without a reading
  s <- summarise_wave_faults(flag_wave_faults(d))
  expect_equal(s$station_id, c("M2", "M3"))
  expect_equal(s$n_rows, c(5L, 2L))
  expect_equal(s$n_fault, c(3L, 0L))
  expect_equal(s$n_episode_only, c(2L, 0L))
  expect_equal(s$n_hmax_left_out, c(3L, 0L))
  expect_equal(s$n_rogue_left_out, c(1L, 0L))
  expect_equal(s$n_hs_left_out, c(0L, 0L))
  expect_equal(s$n_hmax_floor, c(0L, 1L))
  # an episode hour without an Hmax is a flagged row, but no reading left out
  d$wave_fault <- NULL
  gone <- d[c(1, 2, 4), ]
  gone$time <- at(0:2)
  s <- summarise_wave_faults(flag_wave_faults(gone))
  expect_equal(c(s$n_fault, s$n_hmax_left_out), c(3L, 2L))
  # masking first gives the same counts
  expect_equal(summarise_wave_faults(mask_wave_faults(gone)), s)
})

test_that("the published note states each count separately", {
  s <- data.frame(n_hmax_left_out = c(3000, 182), n_rogue_left_out = c(140, 4),
                  n_hs_left_out = c(70, 1), n_hs_repeated = c(1, 0), n_hs_steep = c(5, 0),
                  n_hs_zero = c(61, 1), n_hs_run_down = c(3, 0), n_hmax_floor = c(2000, 135))
  txt <- wave_left_out_note(s)
  expect_match(txt, "3,182 Hmax readings", fixed = TRUE)
  expect_match(txt, "Of these, 144 would have counted as rogue waves", fixed = TRUE)
  expect_match(txt, "Hs is left out as well in 71 hours: 1 in", fixed = TRUE)
  expect_match(txt, "62 with an Hs of exactly 0", fixed = TRUE)
  expect_match(txt, "5 in which the waves would be too steep to exist", fixed = TRUE)
  expect_match(txt, "3 just before or after", fixed = TRUE)
  expect_match(txt, "the first reading of such a run is probably real, but it is left out", fixed = TRUE)
  expect_match(txt, "not as faults: 2,135 Hmax readings of 0 in calm sea", fixed = TRUE)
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

# The seed record grows by itself every few hours, and one long fault moves a
# station's share by itself, so this test holds the flags to their definition
# and sets no limit on how many there are.
test_that("the seed record: every flag has its reason, and no symptom is missed", {
  path <- test_path("..", "..", "docs", "vignettes", "data", "buoy_data.parquet")
  skip_if_not(file.exists(path))
  d <- as.data.frame(arrow::read_parquet(path))
  d <- d[order(d$station_id, d$time), ]
  f <- flag_wave_faults(d)
  r <- .wave_fault_rules
  ratio <- d$hmax / d$wave_height
  read <- !is.na(d$hmax) & !is.na(d$wave_height) & d$wave_height > 0
  calm_sea <- d$wave_height < r$hmax_floor_hs
  symptom <- f$wave_stuck | (read & ifelse(
    calm_sea, d$hmax > r$max_hmax_hs_ratio * r$hmax_floor_hs + r$hmax_step,
    ratio > r$max_hmax_hs_ratio | d$hmax == 0 | d$hmax < d$wave_height - r$hmax_step
  ))
  # both ways: a symptom is a flag with its own reason, and the other flagged
  # rows lie within the margin or between two symptoms of one episode
  expect_true(all(f$wave_fault[symptom]))
  own_reason <- c("ratio", "hmax_zero", "hmax_below_hs", "hs_stuck")
  expect_identical(symptom, f$wave_fault_reason %in% own_reason)
  # an impossible Hs is marked by itself, without the hours beside it
  single <- f$wave_fault_reason %in% c("hs_zero", "steep")
  only <- which(f$wave_fault & !symptom & !single)
  near <- vapply(only, function(i) {
    t <- as.numeric(d$time[symptom & d$station_id == d$station_id[i]])
    before <- t[t <= as.numeric(d$time[i])]
    after <- t[t >= as.numeric(d$time[i])]
    to_before <- if (length(before)) as.numeric(d$time[i]) - max(before) else Inf
    to_after <- if (length(after)) min(after) - as.numeric(d$time[i]) else Inf
    min(to_before, to_after) <= r$pad_hours * 3600 ||
      to_before + to_after <= r$merge_gap_hours * 3600
  }, logical(1))
  expect_true(all(near))
  # a stuck row repeats a neighbour: same Hs, period and recorded directions
  cols <- c("wave_height", "wave_period", r$stuck_extra_columns)
  n <- nrow(d)
  same_as_next <- Reduce(`&`, lapply(cols, function(v) {
    eq <- d[[v]][-1] == d[[v]][-n]
    is.na(eq) | eq
  })) & d$station_id[-1] == d$station_id[-n]
  repeats <- c(FALSE, same_as_next) | c(same_as_next, FALSE)
  expect_true(all(repeats[f$wave_stuck]))
  # calm zeros are marked, never flagged
  calm <- f$wave_fault_reason %in% "hmax_floor"
  expect_true(all(d$hmax[calm] == 0 & d$wave_height[calm] < r$hmax_floor_hs))
  expect_false(any(f$wave_fault[calm]))
  # the test has something to hold on to
  expect_gt(sum(symptom), 0L)
  expect_gt(sum(calm), 0L)
})

test_that("the seed record has no Hmax of 0 near the calm-sea limit, so its place does not matter", {
  path <- test_path("..", "..", "docs", "vignettes", "data", "buoy_data.parquet")
  skip_if_not(file.exists(path))
  d <- as.data.frame(arrow::read_parquet(path))
  limit <- .wave_fault_rules$hmax_floor_hs
  hs <- d$wave_height[d$hmax %in% 0 & !is.na(d$wave_height)]
  expect_equal(sum(hs > limit - 0.1 & hs < limit + 0.1), 0L)
  expect_gt(sum(hs < limit), 100L)
})

# ---- Hs that no sea can have: too steep, or exactly 0 ------------------------

test_that("the five impossible heights at M6 in 2019 are marked, their neighbours are not", {
  # recorded rows: the hour before, the false height, the hour after
  m6 <- fault_rows(
    time = as.POSIXct("2019-08-19 02:00", tz = "UTC") + 3600 * 0:2, station_id = "M6",
    wave_height = c(3.125, 15.703, 2.891), hmax = NA_real_,
    wave_period = c(6.563, 5.977, 6.445), tp = c(11.133, 10.547, 9.961)
  )
  f <- flag_wave_faults(m6)
  expect_equal(f$wave_fault, c(FALSE, TRUE, FALSE))
  expect_equal(f$wave_fault_reason, c(NA, "steep", NA))
  expect_equal(f$wave_hs_fault, c(FALSE, TRUE, FALSE))
  m <- mask_wave_faults(m6)
  # the period belongs to the same impossible record and goes with the height
  expect_equal(m$wave_height, c(3.125, NA, 2.891))
  expect_equal(m$wave_period, c(6.563, NA, 6.445))
  expect_equal(m$wave_height_raw, m6$wave_height)
  expect_equal(m$wave_period_raw, m6$wave_period)
  expect_equal(m$tp, m6$tp)
})

test_that("the highest real Hs and the steepest real seas are kept", {
  # M6 2020-10-27 22:00 (the record), M4 2026-02-02 13:00 (steepness 0.096)
  d <- fault_rows(time = at(c(0, 10)), wave_height = c(15.117, 3.281),
                  hmax = c(22.266, 4.688), wave_period = c(13.828, 4.688))
  expect_false(any(flag_wave_faults(d)$wave_hs_fault))
  # the limit itself is kept, just above it is not
  limit <- .wave_fault_rules$max_steepness
  hs <- limit * 1.56 * 25
  edge <- fault_rows(time = at(c(0, 10)), wave_height = c(hs - 1e-6, hs + 1e-6),
                     hmax = NA_real_, wave_period = 5)
  expect_equal(flag_wave_faults(edge)$wave_fault_reason, c(NA, "steep"))
})

test_that("a jump from the neighbours is no fault: M5 in February 2021", {
  # recorded rows, 2021-02-13 16:00 to 20:00: 5.859 m at 18:00 is a real reading
  # between two copies of an old record. A rule on jumps would delete the real one.
  m5 <- fault_rows(
    time = as.POSIXct("2021-02-13 16:00", tz = "UTC") + 3600 * 0:4, station_id = "M5",
    wave_height = c(5.547, 1.172, 5.859, 1.172, 1.172), hmax = c(7.5, 0, 7.852, 0, 0),
    wave_period = c(7.617, 4.57, 7.734, 4.57, 4.57), tp = c(9.141, 9.141, 9.609, 9.141, 9.141),
    mean_wave_direction = c(166, 270, 173, 270, 270),
    thtp = c(156.094, 227.813, 153.281, 227.813, 227.813),
    sprtp = c(24.961, 35.156, 30.234, 35.156, 35.156)
  )
  f <- flag_wave_faults(m5)
  expect_false(f$wave_hs_fault[3])
  expect_equal(mask_wave_faults(m5)$wave_height[3], 5.859)
  # and in the committed record every one of these jumps stays in
  path <- test_path("..", "..", "docs", "vignettes", "data", "buoy_data.parquet")
  skip_if_not(file.exists(path))
  d <- as.data.frame(arrow::read_parquet(path))
  d <- d[d$station_id == "M5" & d$time >= as.POSIXct("2021-02-11", tz = "UTC") &
           d$time < as.POSIXct("2021-02-22", tz = "UTC") & !is.na(d$wave_height), ]
  jump <- d$wave_height >= 3 & !is.na(d$hmax)
  expect_gt(sum(jump), 20L)
  expect_false(any(flag_wave_faults(d)$wave_hs_fault[jump]))
})

test_that("an Hs of exactly 0 is a missing reading, and a single one leaves its neighbours in", {
  # recorded rows, M6 2019-08-18 11:00 to 15:00
  m6 <- fault_rows(
    time = as.POSIXct("2019-08-18 11:00", tz = "UTC") + 3600 * 0:4, station_id = "M6",
    wave_height = c(3.984, 0, 3.828, 0, 3.359), hmax = c(5.313, NA, NA, NA, 4.688),
    wave_period = c(7.031, 5.742, 6.914, 4.453, 6.797)
  )
  f <- flag_wave_faults(m6)
  expect_equal(f$wave_fault_reason, c(NA, "hs_zero", NA, "hs_zero", NA))
  expect_equal(f$wave_hs_fault, c(FALSE, TRUE, FALSE, TRUE, FALSE))
  m <- mask_wave_faults(m6)
  expect_equal(m$wave_height, c(3.984, NA, 3.828, NA, 3.359))
  expect_equal(m$hmax, m6$hmax)
  # Hmax of 0 beside it is not a calm sea either
  z <- mask_wave_faults(fault_rows(time = at(0), wave_height = 0, hmax = 0, wave_period = 0))
  expect_equal(z$wave_fault_reason, "hs_zero")
  expect_true(is.na(z$hmax) && is.na(z$wave_height) && is.na(z$wave_period))
})

test_that("the run-down before M3 went to 0 in March 2026 is left out with the zeros", {
  # recorded rows, 2026-03-14 11:00, 12:00 and 21:00 to 2026-03-15 01:00
  m3 <- fault_rows(
    time = as.POSIXct("2026-03-14 00:00", tz = "UTC") + 3600 * c(11, 12, 21:25), station_id = "M3",
    wave_height = c(4.102, 4.453, 1.992, 0.352, 0.117, 0, 0),
    hmax = c(7.344, 6.406, 3.906, 2.813, 0.469, 0, 0),
    wave_period = c(8.789, 9.141, 8.906, 8.086, 12.656, 17.813, 16.172)
  )
  f <- flag_wave_faults(m3)
  expect_equal(f$wave_hs_fault, c(FALSE, FALSE, rep(TRUE, 5)))
  expect_equal(f$wave_fault_reason, c(NA, NA, "episode", "ratio", "episode", "hs_zero", "hs_zero"))
  # an Hmax fault with no zero near it keeps its Hs
  expect_false(any(flag_wave_faults(m3[1:5, ])$wave_hs_fault))
})

test_that("each reason for leaving Hs out is counted once", {
  d <- rbind(
    fault_rows(time = at(c(0, 20, 21, 40)), station_id = "M2", wave_height = c(12, 0, 0, 3),
               hmax = c(NA, 0, NA, 5), wave_period = c(4, 5, 6, 7)),
    fault_rows(time = at(0:3), station_id = "M3", wave_height = c(3, 1, 0, 0),
               hmax = c(5, 6, 0, 0), wave_period = 5:8)
  )
  s <- summarise_wave_faults(mask_wave_faults(d))
  expect_equal(s$n_hs_steep, c(1L, 0L))
  expect_equal(s$n_hs_zero, c(2L, 2L))
  expect_equal(s$n_hs_run_down, c(0L, 2L))
  expect_equal(s$n_hs_repeated, c(0L, 0L))
  expect_equal(s$n_hs_left_out, c(3L, 4L))
  expect_equal(s, summarise_wave_faults(flag_wave_faults(d)))
})

test_that("the seed record: impossible heights and zeros are all left out, and no rogue wave with them", {
  path <- test_path("..", "..", "docs", "vignettes", "data", "buoy_data.parquet")
  skip_if_not(file.exists(path))
  d <- as.data.frame(arrow::read_parquet(path))
  m <- mask_wave_faults(d)
  hs <- m$wave_height
  steep <- calculate_wave_steepness(hs, m$wave_period)
  expect_equal(sum(hs %in% 0), 0L)
  expect_lte(max(steep, na.rm = TRUE), .wave_fault_rules$max_steepness)
  # the limit is in a gap of the record: nothing real is near it
  expect_equal(sum(m$wave_fault_reason %in% "steep"), 5L)
  s <- summarise_wave_faults(m)
  expect_equal(sum(s$n_hs_left_out), sum(m$wave_hs_fault & !is.na(d$wave_height)))
  expect_equal(sum(s$n_hs_left_out),
               sum(s$n_hs_repeated + s$n_hs_steep + s$n_hs_zero + s$n_hs_run_down))
  expect_equal(max(hs[m$station_id == "M6"], na.rm = TRUE), 15.117)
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
