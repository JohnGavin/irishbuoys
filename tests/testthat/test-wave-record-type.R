# The two types of wave record (R/wave_record_type.R): the type is read from the
# peak period, labels follow the committed table, the split adds up to the
# published total, and pages and API say that counts mix the two.

utc <- function(x) as.POSIXct(x, tz = "UTC")

seed_readings <- function() {
  path <- test_path("..", "..", "docs", "vignettes", "data", "buoy_data.parquet")
  skip_if_not(file.exists(path), "committed Parquet not in this checkout")
  as.data.frame(arrow::read_parquet(path))
}

# Hourly readings of one type at one station: `between` is how many of ten
# peak periods lie at a value that only the older type uses.
readings <- function(start, n, between, station = "M3", ratio = 1.5, hs = 3) {
  tp <- rep_len(c(rep(9.258, between), rep(9.141, 10 - between)), n)
  data.frame(station_id = station, time = utc(start) + 3600 * (seq_len(n) - 1),
             wave_height = hs, hmax = ratio * hs, tp = tp, sprtp = 40)
}

periods_of <- function(...) {
  p <- data.frame(...)
  p$start <- utc(p$start)
  p$end <- utc(NA)
  p
}

# ---- labels ------------------------------------------------------------------

test_that("readings are labelled by the known dates of each station", {
  known <- utils::read.csv(text = "
station_id,time,type
M2,2021-06-01 00:00,older
M2,2022-11-21 12:00,older
M2,2022-11-21 13:00,newer
M2,2026-12-01 00:00,unclear
M3,2022-11-21 12:00,older
M3,2022-11-21 13:00,newer
M3,2021-02-15 00:00,unclear
M4,2020-06-01 00:00,older
M4,2020-08-15 00:00,newer
M4,2022-11-21 12:00,older
M4,2022-11-21 13:00,newer
M4,2026-03-15 00:00,unclear
M5,2020-05-01 00:00,newer
M5,2022-11-21 13:00,newer
M5,2023-03-15 00:00,newer
M5,2024-07-18 15:00,newer
M5,2024-07-18 16:00,older
M5,2026-07-27 21:00,older
M5,2026-07-27 22:00,newer
M6,2019-03-01 00:00,unclear
M6,2020-07-01 00:00,newer
M6,2022-11-21 12:00,older
M6,2022-11-22 12:00,unclear
M6,2022-11-23 11:00,newer
M6,2023-08-01 00:00,older
M6,2024-06-01 00:00,newer", strip.white = TRUE)
  known$time <- utc(known$time)
  expect_equal(label_wave_record_type(known)$wave_record_type, known$type)
})

test_that("the last period is open; before the first one, or elsewhere, nothing is claimed", {
  p <- periods_of(station_id = "M3", start = c("2020-01-01", "2022-01-01"),
                  record_type = c("older", "newer"))
  d <- data.frame(station_id = c("M3", "M3", "M3", "M9"),
                  time = utc(c("2019-12-31", "2021-12-31", "2099-01-01", "2023-01-01")))
  expect_equal(label_wave_record_type(d, p)$wave_record_type, c("unclear", "older", "newer", "unclear"))
  # row order and other columns are kept
  d$x <- 1:4
  expect_equal(label_wave_record_type(d[4:1, ], p)$x, 4:1)
})

test_that("the committed table is what the script derives from the committed data", {
  d <- qc_filter_usable(seed_readings())
  derived <- derive_wave_record_periods(d)
  table <- read_wave_record_periods()
  # the table was made from newer data: compare the periods that begin inside
  # the seed; M2 was still of the newer type at its end
  table <- table[table$start <= max(d$time), ]
  cols <- c("station_id", "start", "record_type")
  expect_equal(derived[cols], table[cols], ignore_attr = TRUE)
  expect_true(all(is.na(derived$end[!duplicated(derived$station_id, fromLast = TRUE)])))
})

test_that("the values of the newer type are those it reported, and none is missing", {
  d <- seed_readings()
  reported <- unique(d$tp[d$station_id %in% c("M2", "M3") & d$time >= utc("2023-01-01") & !is.na(d$tp)])
  expect_setequal(round(reported, 3), .wave_record_rules$newer_tp)
})

# ---- how the periods are found -----------------------------------------------

test_that("a change of type is dated to the hour, from the peak period alone", {
  d <- rbind(readings("2022-01-01", 500, 8), readings("2022-01-21 20:00", 500, 0, ratio = 1.5))
  p <- derive_wave_record_periods(d)
  expect_equal(p$record_type, c("older", "newer"))
  # the ten readings repeat a pattern: the last in-between value is 3 rows from the end
  expect_lte(abs(as.numeric(p$start[2] - utc("2022-01-21 20:00"), units = "hours")), 3)
  # Hmax plays no part: turning the ratios round changes nothing
  d$hmax <- rev(d$hmax) * 2
  expect_equal(derive_wave_record_periods(d), p)
  expect_equal(derive_wave_record_periods(d[setdiff(names(d), "hmax")]), p)
})

test_that("a chance run of half a day is no change, and types that alternate are unclear", {
  run <- rbind(readings("2022-01-01", 400, 8), readings("2022-01-17 16:00", 12, 0),
               readings("2022-01-18 04:00", 400, 8))
  expect_equal(derive_wave_record_periods(run)$record_type, "older")
  mixed <- rbind(readings("2022-01-01", 400, 8), readings("2022-01-17 16:00", 400, 4),
                 readings("2022-02-03 08:00", 400, 0))
  expect_equal(derive_wave_record_periods(mixed)$record_type, c("older", "unclear", "newer"))
})

test_that("readings without a directional spread decide nothing", {
  # M5, February to April 2023: in-between values, but no spread
  d <- readings("2023-01-01", 600, 0)
  d$tp[200:300] <- 9.258
  d$sprtp[200:300] <- NA
  expect_equal(derive_wave_record_periods(d)$record_type, "newer")
  # more than a week of them in a row is unclear
  long <- readings("2023-01-01", 900, 0)
  long$sprtp[301:600] <- NA
  p <- derive_wave_record_periods(long)
  expect_equal(p$record_type, c("newer", "unclear", "newer"))
  expect_equal(p$n_informative, c(300L, 0L, 300L))
  # an outage is not such a run
  gap <- readings("2023-01-01", 900, 0)[c(1:300, 601:900), ]
  expect_equal(derive_wave_record_periods(gap)$record_type, "newer")
  none <- readings("2023-01-01", 50, 0)
  none$sprtp <- NA_real_
  expect_equal(derive_wave_record_periods(none)$record_type, "unclear")
})

# ---- the check of recent readings --------------------------------------------

test_that("the check warns when recent readings disagree with the table, and only then", {
  p <- periods_of(station_id = c("M3", "M5"), start = "2020-01-01", record_type = c("newer", "older"))
  fits <- rbind(readings("2030-01-01", 336, 0), readings("2030-01-01", 336, 8, "M5"))
  expect_no_warning(ok <- check_wave_record_type(fits, p))
  expect_equal(ok$status, c("agrees", "agrees"))
  wrong <- rbind(readings("2030-01-01", 336, 8), readings("2030-01-01", 336, 8, "M5"))
  expect_warning(bad <- check_wave_record_type(wrong, p), "no longer fits the recent readings at M3")
  expect_equal(bad$status, c("differs", "agrees"))
  expect_equal(bad$observed[1], "older")
  expect_match(wave_record_check_note(bad), "they do NOT fit it at M3", fixed = TRUE)
  # too little to go on is its own answer
  blind <- wrong[wrong$station_id == "M3", ]
  blind$sprtp <- NA_real_
  expect_no_warning(none <- check_wave_record_type(blind, p))
  expect_equal(none$status, "cannot tell")
  expect_match(wave_record_check_note(none), "they cannot tell the type at M3", fixed = TRUE)
})

test_that("just after a change that the table knows, the check does not warn", {
  p <- periods_of(station_id = "M3", start = c("2020-01-01", "2029-12-29"), record_type = c("older", "newer"))
  d <- rbind(readings("2029-12-20", 216, 8), readings("2029-12-29", 72, 0))
  expect_no_warning(out <- check_wave_record_type(d, p))
  expect_equal(out$status, "agrees")
})

# ---- the split ---------------------------------------------------------------

test_that("the split by type adds up to the total, in rogue waves and in hours", {
  d <- mask_wave_faults(qc_filter_usable(seed_readings()))
  split <- rogue_by_record_type(d)
  stations <- split[split$station_id != "All", ]
  all <- split[split$station_id == "All", ]
  rule <- rogue_wave_rule()
  hours <- sum(!is.na(d$hmax) & !is.na(d$wave_height) & d$wave_height >= rule$min_hs)
  expect_equal(sum(stations$rogue_waves), sum(is_rogue_wave(d$hmax, d$wave_height)))
  expect_equal(sum(all$rogue_waves), sum(stations$rogue_waves))
  expect_equal(c(sum(stations$eligible_hours), sum(all$eligible_hours)), c(hours, hours))
  # the reason for all this: at every station the newer type gives more
  rate <- function(s, type) stations$rogue_pct[stations$station_id == s & stations$record_type == type]
  for (s in paste0("M", 2:6)) expect_gt(rate(s, "newer"), 3 * rate(s, "older"))
})

test_that("the split leaves suspect readings out, marked or masked", {
  d <- readings("2024-01-01", 10, 0, ratio = 1.5)
  d$hmax[1:2] <- 7
  d$wave_fault <- c(TRUE, rep(FALSE, 9))
  marked <- rogue_by_record_type(d)
  expect_equal(marked$rogue_waves[1], 1L)
  expect_equal(marked$eligible_hours[1], 9L)
  expect_equal(marked$rogue_pct[1], 11.11)
  d$hmax[1] <- NA
  expect_equal(rogue_by_record_type(d), marked)
  expect_equal(nrow(rogue_by_record_type(d[0, ])), 0L)
})

test_that("the ratios per quarter keep the two types apart", {
  d <- rbind(readings("2022-10-01", 100, 8, ratio = 1.4), readings("2022-12-01", 100, 0, ratio = 1.6))
  q <- record_ratio_by_quarter(d)
  expect_equal(q$quarter, as.Date(c("2022-10-01", "2022-10-01")))
  expect_equal(q$record_type, c("newer", "older"))
  expect_equal(q$ratio, c(1.6, 1.4))
  expect_equal(nrow(record_ratio_by_quarter(d, min_readings = 101L)), 0L)
  expect_equal(record_type_ratios(d), c(newer = 1.6, older = 1.4))
  alt <- record_ratio_alt_text(q)
  expect_match(alt, "the 1 dots of the older type lie between 1.40 and 1.40", fixed = TRUE)
  expect_null(create_plot_record_ratio(q[0, ]))
  p <- plotly::plotly_build(create_plot_record_ratio(q))
  expect_setequal(unlist(lapply(p$x$data, function(t) t$name)), c("older type", "newer type"))
})

# ---- the same sea ------------------------------------------------------------

test_that("the paired hours: same buoy, hour and wind, same Hs, higher Hmax", {
  pairs <- read_wave_record_pairs()
  s <- summarise_wave_record_pairs(pairs)
  expect_equal(c(s$station_id, s$n_hours), c("M6", "47"))
  expect_equal(c(s$first, s$last), utc(c("2022-11-21 13:00", "2022-11-23 11:00")))
  expect_equal(round(c(s$hs, s$hmax, s$period), 3), c(1.011, 1.138, 1))
  expect_equal(round(c(s$ratio_older, s$ratio_newer), 3), c(1.426, 1.622))
  wind <- tapply(pairs$wind_speed, as.numeric(pairs$time), function(w) length(unique(w)))
  expect_true(all(wind == 1L))
  # the types were not told apart by Hmax: no newer record has an in-between value
  expect_false(any(.wave_record_between(pairs)[pairs$record_type == "newer"], na.rm = TRUE))
  expect_error(summarise_wave_record_pairs(pairs[-1, ]), "one older and one newer")
})

test_that("bad input aborts with a message", {
  expect_error(label_wave_record_type(data.frame(time = 1)), "Missing")
  expect_error(label_wave_record_type(data.frame(station_id = "M3", time = "2020-01-01")), "date-times")
  expect_error(read_wave_record_periods(tempfile()), "File not found")
  f <- withr::local_tempfile(lines = c("station_id,start,end,record_type", "M3,2020-01-01T00:00:00Z,,odd"))
  expect_error(read_wave_record_periods(f), "unknown type")
})

# ---- words -------------------------------------------------------------------

small_split <- function() {
  rogue_by_record_type(rbind(
    readings("2021-06-01", 100, 8), transform(readings("2024-06-01", 50, 0), hmax = c(7, rep(4.5, 49)))
  ))
}

test_that("the cautions give both counts, both bases and both rates", {
  txt <- rogue_type_caution(small_split())
  expect_match(txt, "0 rogue waves in 100 hours of the older type (0.00%) and 1 in 50 hours of the newer type (2.00%)",
               fixed = TRUE)
  expect_match(txt, "Do not compare counts between years or buoys", fixed = TRUE)
  expect_match(txt, "(wave_analysis.html#wave-record-types)", fixed = TRUE)
  hmax <- hmax_type_caution("Hmax return levels", c(newer = 1.61, older = 1.44))
  expect_match(hmax, "Hmax return levels mix two types", fixed = TRUE)
  expect_match(hmax, "1.44 in the older type and 1.61 in the newer type", fixed = TRUE)
  expect_match(propagation_type_caution(small_split()), "no proof that rogue waves travel", fixed = TRUE)
})

test_that("the explanation takes its numbers from the data", {
  pairs <- summarise_wave_record_pairs(read_wave_record_pairs())
  txt <- paste(wave_record_explanation(
    small_split(), c(older = 1.23, newer = 1.45), pairs, read_wave_record_periods()
  ), collapse = "\n")
  for (part in c("For 47 hours at M6", "Hs is 1% higher", "Hmax is 14% higher", "period is the same",
                 "1 in 50 hours", "1.23 in the older type and 1.45 in the newer",
                 "21 November 2022, at M2, M3, M4 and M5", "does not say which instrument")) {
    expect_match(txt, part, fixed = TRUE)
  }
  pairs$hmax <- 0.9
  other <- wave_record_explanation(small_split(), c(older = 1.23, newer = 1.45), pairs, read_wave_record_periods())
  expect_match(paste(other, collapse = " "), "Hmax is 10% lower", fixed = TRUE)
})

test_that("the usual ratio and the rogue share are given for both types", {
  d <- rbind(readings("2021-06-01", 100, 8, ratio = 1.4), readings("2024-06-01", 100, 0, ratio = 1.6))
  d$wind_speed <- 10
  d$gust <- 12
  expect_match(typical_ratios(d)$wave, "1.4 to 1.6 (the middle value of Hmax/Hs is 1.40 in the older type and 1.60",
               fixed = TRUE)
  expect_match(rogue_share_note(d), "by type of wave record: 0 rogue waves in 100 hours of the older type", fixed = TRUE)
})

# ---- pipeline, API and pages -------------------------------------------------

type_plans <- c("plan_wave_analysis.R", "plan_wave_vignette.R", "plan_api.R", "plan_spatial_extreme_values.R")

test_that("rogue-waves.json gains the split and the caution; no key is renamed", {
  root <- test_path("..", "..")
  skip_if_not(dir.exists(file.path(root, "R", "tar_plans")), "source tree not available")
  events <- data.frame(station_id = "M3", time = utc(c("2021-06-01", "2024-06-01")), hmax = 7, wave_height = 3)
  out <- run_targets(
    c("wave_record_periods", "wave_record_text", "wave_record_cautions", "api_rogue_waves", "api_extremes",
      "wave_vignette_type_split", "wave_vignette_type_periods", "spatial_type_caution"),
    type_plans, db = NULL,
    values = list(
      wave_record_periods_file = wave_record_file("wave_record_periods.csv"),
      wave_record_pairs_file = wave_record_file("wave_record_pairs.csv"),
      rogue_wave_events = events, rogue_by_type = small_split(), record_ratios = c(older = 1.44, newer = 1.61),
      return_levels_per_station = data.frame(
        station = "M3", variable = "rogue_wave", return_period = 1, return_level = 9, lower = 8, upper = 10
      ),
      ci_comparison_per_station = NULL
    )
  )
  json <- jsonlite::fromJSON(jsonlite::toJSON(
    out$api_rogue_waves, auto_unbox = TRUE, POSIXt = "ISO8601", na = "null"
  ))$data
  expect_named(json, c("n_events", "events", "caution", "record_type_totals", "by_record_type", "record_type_periods"))
  expect_equal(json$n_events, 2L)
  expect_equal(json$events$wave_record_type, c("older", "newer"))
  expect_equal(json$record_type_totals$rogue_waves, c(0L, 1L))
  expect_equal(json$by_record_type$station_id, c("M3", "M3"))
  expect_true(all(c("eligible_hours", "rogue_waves", "rogue_pct") %in% names(json$by_record_type)))
  expect_match(json$caution, "johngavin.github.io/irishbuoys/articles/wave_analysis.html#wave-record-types", fixed = TRUE)
  expect_true(all(c("method", "return_levels", "ci_comparison", "caution") %in% names(out$api_extremes$data)))
  expect_named(out$api_extremes$data$return_levels$M3, "rogue_wave")
  expect_match(generate_api_methods()$data$rogue_wave_detection$wave_record_types, "two types of wave record")
  expect_equal(nrow(out$wave_vignette_type_periods), nrow(out$wave_record_periods))
  expect_match(out$spatial_type_caution, "travel between buoys", fixed = TRUE)
})

test_that("every place with a rogue count or an Hmax result carries the caution", {
  root <- test_path("..", "..")
  skip_if_not(dir.exists(file.path(root, "vignettes")), "source tree not available")
  section <- function(file, from, to) {
    lines <- readLines(file.path(root, file), warn = FALSE)
    at <- match(c(from, to), lines)
    expect_false(anyNA(at), label = paste(file, from, to))
    paste(lines[at[1]:at[2]], collapse = "\n")
  }
  wave <- "vignettes/wave_analysis.qmd"
  carries <- list(
    list(wave, "# Rogue Waves", "## All Events", "wave_record_cautions$rogue"),
    list(wave, "#### Exceedance Manhattan", "#### Exceedance Q-Q", "wave_record_cautions$exceedance"),
    list(wave, "#### Exceedance Q-Q", "#### Data Table", "wave_record_cautions$exceedance"),
    list(wave, "# Hourly Max", "## Hourly Patterns", "wave_record_cautions$return_levels"),
    list(wave, "#### Two Types of Wave Record", "#### M2", "cat(wave_record_text"),
    # the links lead here; Quarto drops the id of a heading that becomes a tab
    list(wave, "#### Two Types of Wave Record", "#### M2", paste0("::: {#", .wave_record_anchor, "}")),
    list("vignettes/dashboard_static.qmd", "# Forecasts", "## Forecast Tables", "wave_record_cautions$return_levels_elsewhere"),
    list("vignettes/dashboard_static.qmd", "#### Rogue Waves", "#### Extreme Gusts (Top 1%)",
         "wave_record_cautions$rogue_caption"),
    list("vignettes/telemetry.qmd", "### Rogue Wave Frequency {#rogue-events}", "## Database {#database}",
         "wave_record_cautions$rogue_elsewhere"),
    list("vignettes/api-usage.qmd", "## Rogue Waves {#rogue-waves}", "## Data Dictionary {#data-dictionary}",
         "$rogue_elsewhere"),
    list("inst/articles/spatial_extremes.qmd", "## H3: Rogue Wave Spatial Propagation", "## Max-Stable Process",
         "spatial_type_caution")
  )
  for (x in carries) {
    expect_match(section(x[[1]], x[[2]], x[[3]]), x[[4]], fixed = TRUE, label = paste(x[[1]], x[[2]]))
  }
})

test_that("levels of all Hmax readings are not called rogue waves", {
  root <- test_path("..", "..")
  skip_if_not(dir.exists(file.path(root, "vignettes")), "source tree not available")
  files <- file.path(root, c("R/tar_plans/plan_wave_analysis.R", "R/tar_plans/plan_wave_vignette.R",
                             "vignettes/wave_analysis.qmd", "vignettes/dashboard_static.qmd"))
  text <- unlist(lapply(files, readLines, warn = FALSE))
  expect_length(grep('Rogue Wave \\(m\\)|Return Levels: Rogue Wave|name = "Rogue Wave"', text, value = TRUE), 0L)
  # the key of the API stays
  expect_true(any(grepl("rogue_wave = list(gpd = gpd_hmax_per_station", text, fixed = TRUE)))
})
