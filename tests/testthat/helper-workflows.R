# Helpers for tests that inspect .github/workflows/*.yml.
#
# The workflows are not part of the installed package (.Rbuildignore), so
# every test that uses these helpers skips when the file is absent.

workflow_file <- function(name) {
  testthat::test_path("..", "..", ".github", "workflows", name)
}

# Skip only when the whole workflows folder is absent (an installed package);
# a missing file inside a checkout is a failure, never a skip.
require_workflow <- function(name) {
  path <- workflow_file(name)
  testthat::skip_if_not(
    dir.exists(dirname(path)),
    ".github/workflows is not in this checkout"
  )
  if (!file.exists(path)) {
    stop("workflow file is missing: .github/workflows/", name, call. = FALSE)
  }
  path
}

# Raw text of one workflow (one string per line).
read_workflow_lines <- function(name) {
  readLines(require_workflow(name), warn = FALSE)
}

# Workflow lines without comments, so a comment that names a forbidden
# feature ("no magic-nix-cache") is not mistaken for using it.
workflow_code_lines <- function(name) {
  lines <- read_workflow_lines(name)
  lines <- lines[!grepl("^\\s*#", lines)]
  sub("\\s+#.*$", "", lines)
}

# Parsed workflow. YAML 1.1 reads the key `on` as TRUE, so the trigger block
# is reachable as `wf[["TRUE"]]`; `workflow_triggers()` hides that quirk.
read_workflow <- function(name) {
  path <- require_workflow(name)
  testthat::skip_if_not_installed("yaml")
  yaml::read_yaml(path)
}

workflow_triggers <- function(wf) {
  trig <- if (!is.null(wf[["TRUE"]])) wf[["TRUE"]] else wf[["on"]]
  if (is.character(trig)) {
    return(stats::setNames(vector("list", length(trig)), trig))
  }
  trig
}

# Every `uses:` reference in a workflow (for example "actions/checkout@v6").
workflow_uses <- function(lines) {
  hits <- regmatches(lines, regexpr("uses:\\s*\\S+", lines))
  sort(unique(sub("^uses:\\s*", "", hits)))
}

# Steps of one job as a list of lists (name, if, run, env, uses, with).
workflow_steps <- function(wf, job) {
  wf$jobs[[job]]$steps
}

# Text of a step that matters for secret checks: its `env`, `with` and `run`.
step_text <- function(step) {
  paste(
    c(
      unlist(step$env), unlist(step$with), unlist(step$run),
      names(step$env)
    ),
    collapse = "\n"
  )
}

# Steps (in any job) whose env / with / run mention `pattern`.
steps_mentioning <- function(wf, pattern) {
  out <- list()
  for (job in names(wf$jobs)) {
    for (step in wf$jobs[[job]]$steps) {
      if (grepl(pattern, step_text(step))) {
        out[[length(out) + 1L]] <- c(list(job = job), step)
      }
    }
  }
  out
}
