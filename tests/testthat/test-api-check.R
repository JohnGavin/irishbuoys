# Pre-upload check of the public API files (check_api_outputs()).
#
# Before this check, a stale or missing latest.json and Parquet were uploaded
# to the site without a word: the job was green while the public data stayed at
# 2026-06-22. The check must FAIL on a stale or missing file, and must say
# "could not check" (not "pass") when it cannot compare with the database.

make_api_fixture <- function(dir,
                             db_times = c("2026-12-01 00:00", "2026-12-01 06:00"),
                             latest_time = NULL, parquet_time = NULL,
                             with_db = TRUE) {
  newest <- max(as.POSIXct(db_times, tz = "UTC"))
  latest_time <- latest_time %||% format(newest, "%Y-%m-%d %H:%M")
  parquet_time <- parquet_time %||% format(newest, "%Y-%m-%d %H:%M")

  api_dir <- file.path(dir, "docs", "api", "v1")
  dir.create(api_dir, recursive = TRUE)
  parquet <- file.path(dir, "docs", "vignettes", "data", "buoy_data.parquet")
  dir.create(dirname(parquet), recursive = TRUE)
  db <- file.path(dir, "inst", "extdata", "irish_buoys.duckdb")

  if (with_db) {
    dir.create(dirname(db), recursive = TRUE)
    con <- connect_duckdb(db_path = db, create_new = TRUE)
    load_to_duckdb(
      data.frame(
        time = as.POSIXct(db_times, tz = "UTC"),
        station_id = "M3", wave_height = 2, qc_flag = 0L,
        stringsAsFactors = FALSE
      ),
      con, update_metadata = FALSE
    )
    DBI::dbDisconnect(con, shutdown = TRUE)
  }

  write_json <- function(x, file) {
    writeLines(
      jsonlite::toJSON(x, pretty = TRUE, auto_unbox = TRUE, POSIXt = "ISO8601", na = "null"),
      file.path(api_dir, file)
    )
  }
  for (f in api_expected_files()) {
    write_json(list(`_meta` = list(endpoint = f), data = list()), f)
  }
  latest <- data.frame(
    station_id = "M3", wave_height = 2,
    time = as.POSIXct(latest_time, tz = "UTC")
  )
  write_json(
    list(`_meta` = list(endpoint = "latest"), data = list(n_stations = 1L, observations = latest)),
    "latest.json"
  )
  arrow::write_parquet(
    data.frame(station_id = "M3", time = as.POSIXct(parquet_time, tz = "UTC")),
    parquet
  )
  list(api_dir = api_dir, parquet = parquet, db = db)
}

run_check <- function(fx) {
  check_api_outputs(api_dir = fx$api_dir, parquet_path = fx$parquet, db_path = fx$db)
}

test_that("api_expected_files lists index.json and every endpoint of the index", {
  files <- api_expected_files()
  expect_true("index.json" %in% files)
  expect_true("latest.json" %in% files)
  expect_equal(length(files), length(generate_api_index()$endpoints) + 1L)
  expect_false(anyDuplicated(files) > 0)
})

test_that("a fresh, complete set passes", {
  fx <- make_api_fixture(withr::local_tempdir())
  res <- run_check(fx)
  expect_equal(res$status, "pass")
  expect_equal(res$problems, character())
  expect_equal(format(res$newest$latest_json, tz = "UTC"), format(res$newest$database, tz = "UTC"))
})

test_that("a latest.json older than the database's newest observation fails", {
  fx <- make_api_fixture(withr::local_tempdir(), latest_time = "2026-06-22 12:00")
  res <- run_check(fx)
  expect_equal(res$status, "fail")
  expect_match(paste(res$problems, collapse = "\n"), "latest.json is older")
})

test_that("a Parquet older than the database's newest observation fails", {
  fx <- make_api_fixture(withr::local_tempdir(), parquet_time = "2026-06-22 12:00")
  res <- run_check(fx)
  expect_equal(res$status, "fail")
  expect_match(paste(res$problems, collapse = "\n"), "Parquet is older")
})

test_that("a missing API file fails and is named", {
  fx <- make_api_fixture(withr::local_tempdir())
  unlink(file.path(fx$api_dir, "status.json"))
  res <- run_check(fx)
  expect_equal(res$status, "fail")
  expect_match(paste(res$problems, collapse = "\n"), "status.json is missing")
})

test_that("an empty or invalid API file fails", {
  fx <- make_api_fixture(withr::local_tempdir())
  writeLines("", file.path(fx$api_dir, "stats.json"))
  writeLines("{not json", file.path(fx$api_dir, "trends.json"))
  res <- run_check(fx)
  expect_equal(res$status, "fail")
  problems <- paste(res$problems, collapse = "\n")
  expect_match(problems, "stats.json is empty or not valid JSON")
  expect_match(problems, "trends.json is empty or not valid JSON")
})

test_that("a missing Parquet fails", {
  fx <- make_api_fixture(withr::local_tempdir())
  unlink(fx$parquet)
  res <- run_check(fx)
  expect_equal(res$status, "fail")
  expect_match(paste(res$problems, collapse = "\n"), "Parquet is missing")
})

test_that("without a database to compare with the answer is 'indeterminate', never 'pass'", {
  fx <- make_api_fixture(withr::local_tempdir(), with_db = FALSE)
  res <- run_check(fx)
  expect_equal(res$status, "indeterminate")
  expect_match(res$reason, "database")
  expect_false(file.exists(fx$db)) # and it did not create an empty one
})

test_that("a problem beats 'indeterminate': missing files still fail without a database", {
  fx <- make_api_fixture(withr::local_tempdir(), with_db = FALSE)
  unlink(file.path(fx$api_dir, "index.json"))
  expect_equal(run_check(fx)$status, "fail")
})

# ---- The script a workflow step runs: exit code 0 pass, 1 fail, 3 could not decide ----

run_script <- function(fx, root) {
  rscript <- file.path(R.home("bin"), "Rscript")
  suppressWarnings(system2(
    rscript,
    c(
      file.path(root, "scripts", "check_api_outputs.R"),
      "--api-dir", fx$api_dir, "--parquet", fx$parquet, "--db", fx$db
    ),
    stdout = FALSE, stderr = FALSE,
    env = paste0("IRISHBUOYS_ROOT=", root)
  ))
}

test_that("the script exits 0 on pass, 1 on a stale fixture, 3 when it cannot decide", {
  skip_on_cran()
  root <- project_root()
  skip_if(is.null(root), "scripts/ is not in this checkout")
  expect_true(file.exists(file.path(root, "scripts", "check_api_outputs.R")))

  fresh <- make_api_fixture(withr::local_tempdir())
  expect_equal(run_script(fresh, root), 0L)

  stale <- make_api_fixture(withr::local_tempdir(), latest_time = "2026-06-22 12:00")
  expect_equal(run_script(stale, root), 1L)

  no_db <- make_api_fixture(withr::local_tempdir(), with_db = FALSE)
  expect_equal(run_script(no_db, root), 3L)
})

# ---- save_api_files declares its outputs as files ----

test_that("save_api_files is a file target and a summary target describes the files", {
  skip_if_not_installed("targets")
  path <- testthat::test_path("..", "..", "R", "tar_plans", "plan_api.R")
  skip_if_not(file.exists(path), "plan files are not in this checkout")
  env <- new.env(parent = globalenv())
  sys.source(path, env)
  named <- function(n) Filter(function(t) identical(t$settings$name, n), env$plan_api)
  expect_length(named("save_api_files"), 1)
  expect_equal(named("save_api_files")[[1]]$settings$format, "file")
  expect_length(named("api_files_summary"), 1)
})

test_that("api_file_summary describes a set of files", {
  dir <- withr::local_tempdir()
  a <- file.path(dir, "a.json")
  writeLines(strrep("x", 2048), a)
  s <- api_file_summary(a)
  expect_equal(s$file, "a.json")
  expect_equal(s$path, a)
  expect_gt(s$size_bytes, 2000)
  expect_equal(s$size_kb, round(s$size_bytes / 1024, 1))
})
