# Runs the real commands of pipeline targets on a small database, without a
# targets store: a test then sees what the pipeline would publish, and fails
# when a step is taken out of the plan file.

# What one plan file defines: its plan, and the helper functions beside it.
plan_env <- function(plan_file) {
  path <- testthat::test_path("..", "..", "R", "tar_plans", plan_file)
  testthat::skip_if_not(file.exists(path), "source tree not available")
  env <- new.env(parent = asNamespace("irishbuoys"))
  sys.source(path, envir = env)
  env
}

# All targets of one plan file, by name.
plan_targets <- function(plan_file) {
  env <- plan_env(plan_file)
  plan <- env[[sub("\\.R$", "", plan_file)]]
  flat <- list()
  walk <- function(x) {
    if (inherits(x, "tar_target")) {
      flat[[x$settings$name]] <<- x
    } else {
      for (item in x) walk(item)
    }
  }
  walk(plan)
  flat
}

# Evaluates the named targets in the given order. `values` holds upstream
# values that are not built here; connect_duckdb() opens `db`.
run_targets <- function(names, plans, db, values = list()) {
  targets <- do.call(c, lapply(plans, plan_targets))
  env <- new.env(parent = asNamespace("irishbuoys"))
  for (plan in plans) {
    list2env(Filter(is.function, as.list(plan_env(plan))), envir = env)
  }
  env$connect_duckdb <- function(...) irishbuoys::connect_duckdb(db_path = db)
  list2env(values, envir = env)
  for (name in names) {
    if (is.null(targets[[name]])) {
      cli::cli_abort("No target {.val {name}} in {.file {plans}}.")
    }
    command <- targets[[name]]$command$expr
    # a function of its own, so that on.exit() in a command runs
    run <- eval(call("function", NULL, as.call(c(quote(`{`), as.list(command)))), env)
    env[[name]] <- suppressMessages(run())
  }
  mget(names, envir = env)
}
