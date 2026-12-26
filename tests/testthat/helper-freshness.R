# Helpers for the freshness tests: run scripts/freshness_monitor.sh against a
# fixture reply with the issue script replaced by a recorder, under a fixed clock.

monitor_script <- function() {
  path <- testthat::test_path("..", "..", "scripts", "freshness_monitor.sh")
  testthat::skip_if_not(dir.exists(dirname(path)), "scripts/ is not in this checkout")
  if (!file.exists(path)) stop("scripts/freshness_monitor.sh is missing", call. = FALSE)
  normalizePath(path)
}

need_jq <- function() {
  if (nzchar(Sys.which("jq"))) {
    return(invisible(TRUE))
  }
  if (nzchar(Sys.getenv("CI"))) stop("jq is not installed on this CI runner", call. = FALSE)
  testthat::skip("jq is not installed")
}

now_text <- "2026-12-25T12:00:00Z"
now_epoch <- as.numeric(as.POSIXct(now_text, format = "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"))

# The expected limit of each source, in hours (the numbers the CHANGELOG states)
limits <- c(erddap = 24, `live-api` = 72, `live-parquet` = 72, hf = 72)

# ISO text `hours` before the fixed clock
hours_before <- function(hours, z = "Z") {
  format(as.POSIXct(now_epoch - hours * 3600, origin = "1970-01-01", tz = "UTC"), "%Y-%m-%dT%H:%M:%S", tz = "UTC") |>
    paste0(z)
}

# A reply body of the right shape for `source`, holding `stamp`
body_for <- function(source, stamp) {
  switch(source,
    erddap = c("time", "UTC", stamp),
    `live-api` = jsonlite::toJSON(list(data = list(observations = list(
      list(station_id = "M3", time = hours_before(500, "")),
      list(station_id = "M2", time = stamp)
    ))), auto_unbox = TRUE),
    `live-parquet` = jsonlite::toJSON(list(data = list(parquet_newest = stamp)), auto_unbox = TRUE),
    hf = jsonlite::toJSON(list(
      list(path = ".gitattributes", lastCommit = list(date = hours_before(1))),
      list(path = "buoy_data.parquet", lastCommit = list(date = stamp))
    ), auto_unbox = TRUE),
    website = c(
      "<html>", '{"title":"Rogue waves (2019-02-04 to 2026-06-18)"}',
      sprintf('{"title":"Max Wave (m) (2019-01-21 to %s)"}', substr(stamp, 1L, 10L))
    )
  )
}

# Run the monitor with a recorder instead of the issue script.
run_monitor <- function(source, body = NULL, issue_exit = 0L) {
  skip_on_os("windows")
  need_jq()
  dir <- withr::local_tempdir(.local_envir = parent.frame())
  recorder <- file.path(dir, "issue_script.sh")
  calls <- file.path(dir, "issue_calls.log")
  writeLines(c(
    "#!/usr/bin/env bash",
    sprintf('echo "$@" >> %s', shQuote(calls)),
    sprintf("exit %d", issue_exit)
  ), recorder)
  body_file <- file.path(dir, "body.json")
  if (!is.null(body)) writeLines(body, body_file)
  out <- suppressWarnings(system2(
    "bash", c(shQuote(monitor_script()), shQuote(source), shQuote(body_file)),
    stdout = TRUE, stderr = FALSE,
    env = c(
      paste0("FRESHNESS_NOW=", format(now_epoch, scientific = FALSE)),
      paste0("ISSUE_SCRIPT=", recorder),
      paste0("RUNNER_TEMP=", dir),
      "URL=https://example.org/source"
    )
  ))
  list(
    status = attr(out, "status") %||% 0L,
    out = out,
    calls = if (file.exists(calls)) readLines(calls) else character()
  )
}

call_label <- function(calls, verb) {
  # "--resolve LABEL FILE" or "LABEL TITLE FILE": the label is the first word after the flag
  sel <- if (verb == "resolve") grep("^--resolve ", calls, value = TRUE) else grep("^--resolve ", calls, value = TRUE, invert = TRUE)
  vapply(strsplit(sub("^--resolve ", "", sel), " "), `[`, "", 1)
}

