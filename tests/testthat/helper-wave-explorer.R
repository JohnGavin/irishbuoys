# Fixtures of the "Explore the waves" page tests.

# Hourly readings at two buoys. M2 stops early; M3 has a gap of 5 hours in the
# waves, one suspected fault that was left out, and both types of record.
explorer_fixture <- function(days = 40) {
  end <- as.POSIXct("2024-06-30 12:00", tz = "UTC")
  time <- seq(end - days * 86400, end, by = "hour")
  one <- function(id, time) {
    i <- seq_along(time)
    data.frame(
      station_id = id, time = time,
      wave_height = round(3 + sin(i / 20), 2), hmax = round(1.7 * (3 + sin(i / 20)), 2),
      wave_period = 6 + (i %% 5) / 2, wind_speed = 15.25, gust = 21.5,
      wave_fault = FALSE, wave_stuck = FALSE
    )
  }
  m3 <- one("M3", time)
  gap <- nrow(m3) - 30:26
  m3$wave_height[gap] <- NA
  m3$hmax[gap] <- NA
  m3$hmax_raw <- m3$hmax
  m3$wave_height_raw <- m3$wave_height
  bad <- nrow(m3) - 10
  m3$hmax_raw[bad] <- 25
  m3$hmax[bad] <- NA
  m3$wave_fault[bad] <- TRUE
  m2 <- one("M2", time[seq_len(length(time) - 24 * 10)])
  m2$hmax_raw <- m2$hmax
  m2$wave_height_raw <- m2$wave_height
  rbind(m2, m3)
}

# The same with M4, a copy of M3 that has reported `late` seconds after the full
# hour in its last five days. M2 is silent; M3 and M4 are not.
explorer_fixture_late <- function(late = 25 * 60) {
  fix <- explorer_fixture()
  m4 <- fix[fix$station_id == "M3", ]
  m4$station_id <- "M4"
  recent <- m4$time > max(m4$time) - 5 * 86400
  m4$time[recent] <- m4$time[recent] + late
  rbind(fix, m4)
}

explorer_periods <- function() {
  data.frame(
    station_id = c("M2", "M3", "M3"),
    start = as.POSIXct(c("2020-01-01", "2020-01-01", "2024-06-10"), tz = "UTC"),
    end = as.POSIXct(c(NA, "2024-06-09 23:00", NA), tz = "UTC"),
    record_type = c("newer", "older", "newer")
  )
}

explorer_fixture_data <- function(...) {
  wave_explorer_data(explorer_fixture(...), explorer_periods(), get_station_reference())
}

# The whole page as the browser gets it, as text.
explorer_html <- function(data = explorer_fixture_data()) {
  page <- wave_explorer_page(data)
  paste(vapply(page, function(part) as.character(htmltools::tagList(part)), character(1)), collapse = "\n")
}

# The text of one <script> of the page.
explorer_script <- function(html, id) {
  open <- regexpr(paste0("<script[^>]*id=\"", id, "\"[^>]*>"), html)
  if (open < 0) cli::cli_abort("The page has no script {.val {id}}.")
  rest <- substring(html, open + attr(open, "match.length"))
  substring(rest, 1, regexpr("</script>", rest, fixed = TRUE) - 1L)
}

# A JavaScript engine that has run the page's own model code and holds the
# page's own data as `D`. V8 comes with pointblank in the Nix shell, so on CI its
# absence is a failure and not a skip.
explorer_engine <- function(html) {
  if (!requireNamespace("V8", quietly = TRUE)) {
    if (nzchar(Sys.getenv("CI"))) cli::cli_abort("V8 is missing: the page's JavaScript was not tested.")
    testthat::skip("V8 is not installed")
  }
  js <- V8::v8()
  js$eval(explorer_script(html, "wx-model"))
  js$eval(paste0("var D = JSON.parse(", jsonlite::toJSON(explorer_script(html, "wx-data"), auto_unbox = TRUE), ");"))
  js
}

# Runs the page's own scripts on a stand-in for the browser's document, with or
# without the chart library, then picks another buoy (`then`) and other dates.
# Returns the text and labels the reader would get.
run_explorer_app <- function(html, library = TRUE, then = "M2") {
  js <- explorer_engine(html)
  js$assign("IDS", unique(regmatches(html, gregexpr("(?<= id=\")wx-[a-z0-9-]+", html, perl = TRUE))[[1]]))
  js$assign("LIBRARY", library)
  js$eval(paste(readLines(testthat::test_path("fixtures", "fake_document.js"), warn = FALSE), collapse = "\n"))
  js$eval(explorer_script(html, "wx-app"))
  read <- function(what) as.list(js$get(paste0("fake.", what, "()")))
  out <- list(text = read("texts"), label = read("labels"), charts_made = js$get("fake.chartsMade"))
  js$eval(sprintf("fake.pick('%s'); fake.press('days');", then))
  out$after <- list(
    about = js$get("fake.texts()['wx-about']"), window = js$get("fake.texts()['wx-window']"),
    summary = js$get("fake.texts()['wx-summary']")
  )
  out
}
