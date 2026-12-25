# Helpers that look at the targets pipeline DEFINITION (no target is built).
#
# Why this exists: a target whose body calls connect_duckdb() has no data
# dependency, so targets skips it forever once built. From June to December
# 2026 the public API and Parquet stayed frozen for exactly that reason.
# The rule these helpers enforce: every target that reads the database must
# depend, directly or through other targets, on the `data_version` target.

# Names used by an expression: function calls and variables. The field name on
# the right of `$` or `@` is not a symbol of its own (`x$latest` is not a use
# of an object called `latest`).
code_symbols <- function(x) {
  if (is.symbol(x)) {
    s <- as.character(x)
    return(if (nzchar(s)) s else character())
  }
  if (is.call(x)) {
    head <- x[[1]]
    if (is.symbol(head) && as.character(head) %in% c("$", "@") && length(x) >= 3) {
      return(unique(c(as.character(head), code_symbols(x[[2]]))))
    }
    return(unique(unlist(lapply(as.list(x), code_symbols))))
  }
  if (is.expression(x) || is.pairlist(x) || is.list(x)) {
    return(unique(unlist(lapply(as.list(x), code_symbols))))
  }
  character()
}

# String constants in an expression (a path such as "inst/extdata/x.duckdb").
code_strings <- function(x) {
  if (is.character(x)) {
    return(x)
  }
  if (is.call(x) || is.expression(x) || is.pairlist(x) || is.list(x)) {
    return(unique(unlist(lapply(as.list(x), code_strings))))
  }
  character()
}

# Does a target command (text) read the database? Either it calls a function
# that reaches the database, or it names the database file itself.
command_reads_db <- function(cmd, db_functions) {
  expr <- parse(text = cmd)
  any(code_symbols(expr) %in% db_functions) ||
    any(grepl("irish_buoys\\.duckdb", code_strings(expr)))
}

# Symbols used by each function of a namespace (body and argument defaults).
function_symbols <- function(ns) {
  fns <- Filter(is.function, mget(ls(ns, all.names = TRUE), envir = ns))
  lapply(fns, function(f) {
    unique(c(code_symbols(body(f)), code_symbols(formals(f))))
  })
}

# Functions that reach the database, directly or through other functions:
# the fixed point of "mentions a seed or mentions a function already found".
db_function_names <- function(fun_symbols, seeds = c("connect_duckdb", "buoy_tbl")) {
  found <- seeds
  repeat {
    hits <- names(fun_symbols)[vapply(
      fun_symbols, function(s) any(s %in% found), logical(1)
    )]
    new <- setdiff(hits, found)
    if (length(new) == 0L) break
    found <- c(found, new)
  }
  found
}

# All targets upstream of `target` (any depth). `edges` has columns from, to
# and means "`to` depends on `from`", as targets::tar_network() reports it.
upstream_targets <- function(edges, target) {
  seen <- character()
  frontier <- target
  repeat {
    parents <- unique(edges$from[edges$to %in% frontier])
    parents <- setdiff(parents, seen)
    if (length(parents) == 0L) break
    seen <- c(seen, parents)
    frontier <- parents
  }
  seen
}

# Targets that read the database but have no path from `version_target`.
# `manifest` has columns name and command (the command as text); `exempt` is a
# named character vector: name = target, value = the reason it is exempt.
targets_missing_version <- function(manifest, edges, db_functions,
                                    version_target = "data_version",
                                    exempt = character()) {
  reads_db <- vapply(
    manifest$command, command_reads_db, logical(1), db_functions = db_functions
  )
  readers <- setdiff(manifest$name[reads_db], names(exempt))
  missing <- vapply(readers, function(r) {
    !(version_target %in% upstream_targets(edges, r))
  }, logical(1))
  sort(readers[missing])
}

# The real pipeline, read in a fresh R process (the same analysis targets
# itself does): the manifest with command text, and the target-to-target
# edges. Cached per test run because each call starts R and loads the plans.
pipeline_graph <- local({
  cache <- NULL
  function(root) {
    if (!is.null(cache)) {
      return(cache)
    }
    old <- setwd(root)
    on.exit(setwd(old), add = TRUE)
    script <- file.path(root, "_targets.R")
    store <- tempfile("graph_store_")
    manifest <- targets::tar_manifest(
      fields = c("name", "command"),
      script = script
    )
    net <- targets::tar_network(
      targets_only = TRUE, outdated = FALSE, reporter = "silent",
      script = script, store = store
    )
    cache <<- list(manifest = manifest, edges = net$edges)
    cache
  }
})

project_root <- function() {
  root <- normalizePath(testthat::test_path("..", ".."), mustWork = FALSE)
  if (!file.exists(file.path(root, "_targets.R"))) {
    return(NULL)
  }
  root
}
