# Run the real command of one pipeline target with stubbed upstream values, so
# a test checks what the target does and not how its code reads.

plan_dir <- function() testthat::test_path("..", "..", "R", "tar_plans")

# `stubs` is a named list: upstream targets, and any function to replace.
eval_target <- function(plan_file, plan_name, target, stubs) {
  testthat::skip_if_not_installed("targets")
  path <- file.path(plan_dir(), plan_file)
  testthat::skip_if_not(file.exists(path), "plan files are not in this checkout")
  env <- new.env(parent = globalenv())
  sys.source(path, env)
  tgt <- Filter(
    function(t) inherits(t, "tar_target") && identical(t$settings$name, target),
    unlist(list(env[[plan_name]]), recursive = TRUE, use.names = FALSE)
  )
  stopifnot(length(tgt) == 1L)
  expr <- tgt[[1]]$command$expr[[1]]
  # wrapped in a function: a command may call on.exit() or return()
  run <- eval(call("function", NULL, expr), list2env(stubs, parent = asNamespace("irishbuoys")))
  run()
}
