# Every target that reads the database must depend on `data_version`.
# See helper-pipeline-deps.R for why, and for the analysis itself.

# Targets allowed to read the database without depending on data_version.
# Each entry states its reason.
exempt_from_data_version <- c(
  data_version = "it is the version: it depends on data_update, not on itself",
  data_update = "it WRITES the database; data_version depends on it, so the reverse would be a cycle",
  telemetry_predictions_stored = "it writes the predictions table from the local prediction log and reads no buoy observations"
)

test_that("the analysis flags a reader with no path from data_version (negative control)", {
  manifest <- data.frame(
    name = c("data_version", "reader_bad", "reader_ok", "downstream_of_ok", "no_db"),
    command = c(
      "compute_data_version()",
      "{ con <- connect_duckdb(); 1 }",
      "{ force(data_version); con <- connect_duckdb(); 1 }",
      "{ x <- reader_ok; buoy_tbl(con) }",
      "{ 1 + 1 }"
    ),
    stringsAsFactors = FALSE
  )
  edges <- data.frame(
    from = c("data_version", "reader_ok"),
    to = c("reader_ok", "downstream_of_ok"),
    stringsAsFactors = FALSE
  )
  got <- targets_missing_version(
    manifest, edges, db_functions = c("connect_duckdb", "buoy_tbl", "compute_data_version"),
    exempt = c(data_version = "test")
  )
  expect_equal(got, "reader_bad")
  # ... and nothing is flagged once the dependency exists
  edges2 <- rbind(edges, data.frame(from = "data_version", to = "reader_bad"))
  expect_equal(
    targets_missing_version(
      manifest, edges2, c("connect_duckdb", "buoy_tbl", "compute_data_version"),
      exempt = c(data_version = "test")
    ),
    character()
  )
})

test_that("code_symbols ignores the field name after $ (no false 'reads the database')", {
  expect_false("connect_duckdb" %in% code_symbols(quote(x$connect_duckdb)))
  expect_true("connect_duckdb" %in% code_symbols(quote(connect_duckdb())))
  expect_true("connect_duckdb" %in% code_symbols(quote(f <- function(a = connect_duckdb()) a)))
})

test_that("a target that only names the database file also counts as a reader", {
  expect_true(command_reads_db(
    'file.path("inst", "extdata", "irish_buoys.duckdb")', "connect_duckdb"
  ))
  expect_true(command_reads_db('file.info("inst/extdata/irish_buoys.duckdb")$size', character()))
  expect_false(command_reads_db("1 + 1", "connect_duckdb"))
})

test_that("db_function_names follows calls through helper functions", {
  syms <- list(
    connect_duckdb = c("dbConnect"),
    helper = c("connect_duckdb"),
    wrapper = c("helper", "paste"),
    unrelated = c("paste")
  )
  expect_setequal(
    db_function_names(syms, seeds = "connect_duckdb"),
    c("connect_duckdb", "helper", "wrapper")
  )
})

test_that("every target that reads the database depends on data_version", {
  skip_on_cran()
  skip_if_not_installed("targets")
  root <- project_root()
  skip_if(is.null(root), "_targets.R is not in this checkout")

  graph <- pipeline_graph(root)
  expect_true("data_version" %in% graph$manifest$name)

  db_functions <- db_function_names(function_symbols(asNamespace("irishbuoys")))
  # positive control: the analysis must actually see readers, or it checks nothing
  reads_db <- vapply(
    graph$manifest$command, command_reads_db, logical(1),
    db_functions = db_functions
  )
  expect_gt(sum(reads_db), 20)

  offenders <- targets_missing_version(
    graph$manifest, graph$edges, db_functions,
    exempt = exempt_from_data_version
  )
  expect_equal(offenders, character(0))
})

test_that("every exemption names a real target and states a reason", {
  skip_on_cran()
  skip_if_not_installed("targets")
  root <- project_root()
  skip_if(is.null(root), "_targets.R is not in this checkout")
  graph <- pipeline_graph(root)
  expect_true(all(names(exempt_from_data_version) %in% graph$manifest$name))
  expect_true(all(nzchar(exempt_from_data_version)))
})

# ---- Outside sources nobody reads keep targets' default cue ----

plan_target <- function(plan_file, plan_name, target) {
  path <- testthat::test_path("..", "..", "R", "tar_plans", plan_file)
  testthat::skip_if_not(file.exists(path), "plan files are not in this checkout")
  env <- new.env(parent = asNamespace("irishbuoys"))
  sys.source(path, env)
  found <- Filter(
    function(t) identical(t$settings$name, target),
    env[[plan_name]]
  )
  expect_length(found, 1L)
  found[[1]]
}

test_that("targets that no other target reads are not refreshed on every run", {
  skip_if_not_installed("targets")
  # Nothing depends on these three, so an extra ERDDAP call per run bought
  # nothing (checked with targets::tar_network(): no outgoing edge).
  for (target in c("latest_erddap_timestamp", "stations", "recent_data")) {
    t <- plan_target("plan_data_acquisition.R", "plan_data_acquisition", target)
    expect_equal(t$cue$mode, "thorough", info = target)
  }
})

test_that("the targets that must be refreshed on every run still are", {
  skip_if_not_installed("targets")
  expect_equal(
    plan_target("plan_data_acquisition.R", "plan_data_acquisition", "data_version")$cue$mode,
    "always"
  )
  expect_equal(
    plan_target("plan_api.R", "plan_api", "api_stations")$cue$mode,
    "always"
  )
})

test_that("nothing in the pipeline reads the three targets that were reverted", {
  skip_on_cran()
  skip_if_not_installed("targets")
  root <- project_root()
  skip_if(is.null(root), "_targets.R is not in this checkout")
  graph <- pipeline_graph(root)
  for (target in c("latest_erddap_timestamp", "stations", "recent_data")) {
    expect_true(target %in% graph$manifest$name, info = target)
    expect_equal(graph$edges$to[graph$edges$from == target], character(0), info = target)
  }
})
