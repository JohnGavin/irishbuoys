# Rebuilds the two small fixtures of test-wave-faults.R. Run from the package
# root, inside the project shell:
#   Rscript tests/testthat/fixtures/fetch_wave_fault_fixtures.R
# The M2 file is fetched from the public ERDDAP server (read-only GET); the
# genuine-event file is cut from the committed seed data. Nothing is sent.
# See README.md in this folder for what each file is and why.
suppressMessages(devtools::load_all(quiet = TRUE))
out_dir <- file.path("tests", "testthat", "fixtures")

# ---- 1. M2, 2026-10-22 12:00 to 2026-10-31 00:00 UTC ------------------------
raw <- download_buoy_data(
  start_date = "2026-10-22", end_date = "2026-10-31", stations = "M2",
  variables = c("time", "station_id", "WaveHeight", "Hmax", "WavePeriod",
                "QC_Flag")
)
m2 <- data.frame(
  time = format(raw$time, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
  station_id = raw$station_id,
  wave_height = raw$WaveHeight, hmax = raw$Hmax,
  wave_period = raw$WavePeriod, qc_flag = raw$QC_Flag
)
keep <- raw$time >= as.POSIXct("2026-10-22 12:00", tz = "UTC") &
  raw$time <= as.POSIXct("2026-10-31 00:00", tz = "UTC")
m2 <- m2[keep, ]
m2 <- m2[order(m2$time), ]
utils::write.csv(m2, file.path(out_dir, "m2_2026-10_fault.csv"),
                 row.names = FALSE)
cat("M2 rows:", nrow(m2), "\n")

# ---- 2. Genuine rogue events from the committed seed data -------------------
# Picked WITHOUT the fault detector: the top-Hs events per station whose Hmax/Hs
# is between 2 and 2.6 and whose 13 surrounding hourly rows (6 h either side)
# all have Hmax between Hs and 2.6 x Hs, at least 48 h apart.
d <- arrow::read_parquet("docs/vignettes/data/buoy_data.parquet")
d <- as.data.frame(d[, c("time", "station_id", "wave_height", "hmax",
                         "wave_period", "qc_flag")])
d <- d[order(d$station_id, d$time), ]
picked <- list()
for (s in unique(d$station_id)) {
  x <- d[d$station_id == s, ]
  ratio <- x$hmax / x$wave_height
  cand <- which(!is.na(ratio) & x$wave_height >= 3 & ratio > 2 & ratio <= 2.6)
  cand <- cand[order(-x$wave_height[cand])]
  chosen <- integer()
  for (i in cand) {
    if (i <= 12 || i > nrow(x) - 12) next
    w <- (i - 6):(i + 6)
    full_hours <- as.numeric(difftime(x$time[i + 6], x$time[i - 6], units = "hours")) == 12
    ok <- full_hours && all(!is.na(x$hmax[w]) & !is.na(x$wave_height[w])) &&
      all(x$hmax[w] >= x$wave_height[w] & x$hmax[w] <= 2.6 * x$wave_height[w])
    far <- all(abs(as.numeric(difftime(x$time[i], x$time[chosen], units = "hours"))) >= 48)
    if (ok && (length(chosen) == 0 || far)) chosen <- c(chosen, i)
    if (length(chosen) == 4) break
  }
  for (i in chosen) {
    w <- (i - 12):(i + 12)
    y <- x[w, ]
    y$event_time <- format(x$time[i], "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
    picked[[length(picked) + 1]] <- y
  }
}
g <- do.call(rbind, picked)
g$time <- format(g$time, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
utils::write.csv(g, file.path(out_dir, "genuine_rogue_events.csv"),
                 row.names = FALSE)
cat("Genuine events:", length(picked), " rows:", nrow(g), "\n")
