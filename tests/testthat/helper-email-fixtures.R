# Fixtures for the weekly-email tests: databases of a chosen age, and a
# recorder that stands in for the mail server. Nothing here sends mail.

all_station_ids <- function() paste0("M", 2:6)

# Hourly rows for each station; `last` is a named vector of days since the
# last observation (counted from 12:00 UTC yesterday).
aged_rows <- function(last = c(M2 = 0, M3 = 0, M4 = 0, M5 = 0, M6 = 0), days = 9) {
  end <- as.POSIXct(Sys.Date() - 1, tz = "UTC") + 12 * 3600
  do.call(rbind, lapply(names(last), function(s) {
    stop_at <- end - last[[s]] * 24 * 3600
    t <- seq(stop_at - days * 24 * 3600, stop_at, by = "hour")
    i <- seq_along(t)
    data.frame(
      time = t, station_id = s, qc_flag = 0L,
      wave_height = 2 + 0.2 * sin(i), wave_period = 7 + sin(i / 2)
    )
  }))
}

# Work in a temporary folder whose inst/extdata/irish_buoys.duckdb holds `rows`,
# so functions that read the project database by its default path read this one.
local_project_db <- function(rows = aged_rows(), env = parent.frame()) {
  db <- make_obs_db(rows, env = env)
  root <- withr::local_tempdir(.local_envir = env)
  dir.create(file.path(root, "inst", "extdata"), recursive = TRUE)
  file.copy(db, file.path(root, "inst", "extdata", "irish_buoys.duckdb"))
  withr::local_dir(root, .local_envir = env)
  invisible(root)
}

# Replace blastula's sender with a recorder. `fail` makes it refuse, as a mail
# server with an expired password would. Returns a function: number of sends.
local_mail_recorder <- function(fail = NULL, env = parent.frame()) {
  n <- 0L
  testthat::local_mocked_bindings(
    smtp_send = function(...) {
      n <<- n + 1L
      if (!is.null(fail)) stop(fail)
      invisible(TRUE)
    },
    .package = "blastula", .env = env
  )
  withr::local_envvar(
    c(GMAIL_USERNAME = "someone@example.org", GMAIL_APP_PASSWORD = "pw",
      IRISHBUOYS_DRY_RUN = "false"),
    .local_envir = env
  )
  function() n
}

# Ingestion statistics: hours since the newest observation, M2 to M6
ages_stats <- function(ages_hours) {
  tibble::tibble(
    station_id = paste0("M", seq_along(ages_hours) + 1L),
    latest = Sys.time() - ages_hours * 3600
  )
}
