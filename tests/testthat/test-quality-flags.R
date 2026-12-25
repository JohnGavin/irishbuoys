# Quality flags. The provider's definition: 0 = unknown (not checked),
# 1 = good, 9 = missing. The seed Parquet has flag 0 on EVERY row, so any
# filter on "== 1" returns nothing, and calling flag 0 "good" would be false.
# One helper says which rows are usable (0 or 1; not 9; not NA).

test_that("qc_is_usable: 0 and 1 are usable; 9, NA and unknown codes are not", {
  expect_identical(
    qc_is_usable(c(0L, 1L, 9L, NA, 2L, 4L)),
    c(TRUE, TRUE, FALSE, FALSE, FALSE, FALSE)
  )
  expect_identical(qc_is_usable(integer()), logical())
  expect_identical(qc_usable_flags, c(0L, 1L))
})

test_that("qc_status keeps good, not checked and missing apart", {
  s <- qc_status(c(1L, 0L, 9L, NA, 3L))
  expect_s3_class(s, "factor")
  expect_equal(
    as.character(s),
    c("good", "not checked", "missing", "no flag", "other")
  )
  # flag 0 is never called good
  expect_false(as.character(qc_status(0L)) == "good")
})

test_that("qc_filter_usable drops 9 and NA on a data frame", {
  df <- data.frame(id = 1:5, qc_flag = c(0L, 1L, 9L, NA, 0L))
  expect_equal(qc_filter_usable(df)$id, c(1L, 2L, 5L))
})

test_that("qc_filter_usable gives the same rows on a database table", {
  skip_if_not_installed("duckdb")
  con <- DBI::dbConnect(duckdb::duckdb())
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  df <- data.frame(id = 1:5, qc_flag = c(0L, 1L, 9L, NA, 0L))
  DBI::dbWriteTable(con, "t", df)
  got <- dplyr::tbl(con, "t") |> qc_filter_usable() |> dplyr::collect()
  expect_equal(sort(got$id), c(1L, 2L, 5L))
})

test_that("qc_summary reports good, not checked and missing separately", {
  all_zero <- data.frame(qc_flag = rep(0L, 10))
  s <- qc_summary(all_zero)
  expect_equal(s$status, c("good", "not checked", "missing", "other", "no flag"))
  expect_equal(s$n[s$status == "good"], 0L)
  expect_equal(s$n[s$status == "not checked"], 10L)
  expect_equal(s$share[s$status == "not checked"], 1)

  mixed <- data.frame(qc_flag = c(1L, 1L, 0L, 9L, NA))
  m <- qc_summary(mixed)
  expect_equal(m$n, c(2L, 1L, 1L, 0L, 1L))
  expect_equal(sum(m$share), 1)
  expect_equal(nrow(qc_summary(data.frame(qc_flag = integer()))), 5L)
})

test_that("query_buoy_data(qc_filter = TRUE) keeps not-checked rows and drops missing ones", {
  tmp_db <- file.path(withr::local_tempdir(), "qc.duckdb")
  con <- connect_duckdb(db_path = tmp_db, create_new = TRUE)
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  data <- data.frame(
    time = as.POSIXct(c("2024-01-01 00:00", "2024-01-01 01:00", "2024-01-01 02:00"), tz = "UTC"),
    station_id = "M2",
    wave_height = c(2.5, 3.0, 1.0),
    qc_flag = c(1L, 0L, 9L),
    stringsAsFactors = FALSE
  )
  load_to_duckdb(data, con, update_metadata = FALSE)
  expect_equal(nrow(query_buoy_data(con, qc_filter = TRUE)), 2L) # was 1: flag 0 was dropped
  expect_equal(nrow(query_buoy_data(con, qc_filter = FALSE)), 3L)
})

test_that("generate_api_latest and the weekly summary use the same rule", {
  skip_if_not_installed("duckdb")
  tmp_db <- file.path(withr::local_tempdir(), "qc2.duckdb")
  con <- connect_duckdb(db_path = tmp_db, create_new = TRUE)
  data <- data.frame(
    time = as.POSIXct(c("2024-01-01 00:00", "2024-01-01 01:00"), tz = "UTC"),
    station_id = c("M2", "M3"),
    wave_height = c(2.5, 3.0),
    qc_flag = c(0L, 9L),
    stringsAsFactors = FALSE
  )
  load_to_duckdb(data, con, update_metadata = FALSE)
  DBI::dbDisconnect(con, shutdown = TRUE)
  # dbplyr notes that ORDER BY inside a window subquery is ignored; the result is still right (next test)
  latest <- suppressWarnings(generate_api_latest(db_path = tmp_db, n = 1L))
  expect_equal(latest$station_id, "M2") # M3 has only a missing (9) observation
})

test_that("generate_api_latest returns the NEWEST usable row of each station", {
  tmp_db <- file.path(withr::local_tempdir(), "qc3.duckdb")
  con <- connect_duckdb(db_path = tmp_db, create_new = TRUE)
  data <- data.frame(
    time = as.POSIXct(
      c("2024-01-01 00:00", "2024-01-01 01:00", "2024-01-01 02:00", "2024-01-01 03:00"),
      tz = "UTC"
    ),
    station_id = c("M2", "M2", "M2", "M3"),
    wave_height = c(1, 2, 3, 4),
    qc_flag = c(0L, 0L, 9L, 0L), # M2's newest row is missing (9): the 01:00 row wins
    stringsAsFactors = FALSE
  )
  load_to_duckdb(data, con, update_metadata = FALSE)
  DBI::dbDisconnect(con, shutdown = TRUE)
  latest <- suppressWarnings(generate_api_latest(db_path = tmp_db, n = 1L))
  latest <- latest[order(latest$station_id), ]
  expect_equal(latest$station_id, c("M2", "M3"))
  expect_equal(latest$wave_height, c(2, 4))
})

# ---- Check the callers: no raw numeric flag comparison outside the helper ----

test_that("no pipeline or package code compares qc_flag with a bare number", {
  root <- project_root()
  skip_if(is.null(root), "_targets.R is not in this checkout")
  files <- c(
    list.files(file.path(root, "R"), pattern = "\\.R$", full.names = TRUE),
    list.files(file.path(root, "R", "tar_plans"), pattern = "\\.R$", full.names = TRUE)
  )
  files <- files[basename(files) != "quality_flags.R"]
  pattern <- "qc_flag\\s*(==|!=|%in%)\\s*(c\\(\\s*)?[0-9]"
  hits <- character()
  for (f in files) {
    code <- readLines(f, warn = FALSE)
    code <- code[!grepl("^\\s*#", code)]
    h <- grep(pattern, code, value = TRUE)
    if (length(h)) hits <- c(hits, paste0(basename(f), ": ", trimws(h)))
  }
  expect_equal(hits, character(0))
})
