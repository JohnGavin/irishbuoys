# Structure tests for .github/workflows/data-update.yml.
#
# Rule being protected: a run that is not on main, or that asks for a dry run,
# must not publish anything. Every step that has a side effect on the outside
# world is therefore gated on ONE computed value, `needs.mode.outputs.dry_run`,
# and only ever enabled by `== 'false'`, so an empty or unknown value is a
# dry run (fail safe).

live_condition <- "needs.mode.outputs.dry_run == 'false'"

# TRUE when a condition (or any of several) enables the step only when the
# computed value is exactly 'false'.
is_live_gated <- function(...) {
  conds <- unlist(list(...))
  any(grepl(live_condition, conds, fixed = TRUE))
}

# Steps with an effect outside the runner: publishing, committing, pushing,
# deploying, opening issues, or sending mail.
side_effect_pattern <- paste(
  c(
    "weekly_email_record\\.sh record",
    "git (push|commit)", "actions/deploy-pages", "upload-pages-artifact",
    "configure-pages", "huggingface\\.co", "gh (issue|pr) ", "gh api",
    "smtp", "secrets\\.GMAIL", "email_alert\\.sh"
  ),
  collapse = "|"
)

side_effect_steps <- function(wf) {
  out <- list()
  for (job in names(wf$jobs)) {
    for (step in wf$jobs[[job]]$steps) {
      text <- paste(step_text(step), step$uses)
      if (grepl(side_effect_pattern, text)) {
        out[[length(out) + 1L]] <- list(
          job = job,
          name = step$name,
          gated = is_live_gated(wf$jobs[[job]][["if"]], step[["if"]])
        )
      }
    }
  }
  out
}

test_that("the gating helper can tell gated from ungated (negative control)", {
  expect_false(is_live_gated(NULL))
  expect_false(is_live_gated("success()"))
  # 'true'-style conditions are not fail safe: an empty value would skip them
  expect_false(is_live_gated("needs.mode.outputs.dry_run != 'true'"))
  expect_false(is_live_gated("needs.mode.outputs.dry_run != 'false'"))
  expect_true(is_live_gated("needs.mode.outputs.dry_run == 'false' && success()"))
})

test_that("workflow_dispatch has a boolean dry_run input that defaults to false", {
  wf <- read_workflow("data-update.yml")
  input <- workflow_triggers(wf)$workflow_dispatch$inputs$dry_run
  expect_false(is.null(input))
  expect_equal(input$type, "boolean")
  expect_false(isTRUE(input$default))
})

test_that("a mode job computes dry_run in one place", {
  wf <- read_workflow("data-update.yml")
  expect_true("mode" %in% names(wf$jobs))
  expect_true("dry_run" %in% names(wf$jobs$mode$outputs))
  steps <- workflow_steps(wf, "mode")
  ids <- vapply(steps, function(s) if (is.null(s$id)) "" else s$id, "")
  expect_true("mode" %in% ids)
})

# Run the real shell snippet of the mode step for one input combination.
run_mode_step <- function(ref, input) {
  wf <- read_workflow("data-update.yml")
  step <- Filter(function(s) identical(s$id, "mode"), workflow_steps(wf, "mode"))[[1]]
  out <- tempfile("gh_output_")
  on.exit(unlink(out), add = TRUE)
  res <- suppressWarnings(system2(
    "bash", c("-c", shQuote(step$run)),
    env = c(
      paste0("REF=", ref),
      paste0("DRY_RUN_INPUT=", input),
      paste0("GITHUB_OUTPUT=", out),
      paste0("GITHUB_STEP_SUMMARY=", tempfile())
    ),
    stdout = FALSE, stderr = FALSE
  ))
  lines <- if (file.exists(out)) readLines(out) else character()
  list(status = res, output = lines)
}

test_that("the mode step is a dry run unless on main AND not asked, fail safe", {
  skip_on_os("windows")
  main <- "refs/heads/main"
  cases <- list(
    list(ref = main, input = "", want = "false"), # scheduled run
    list(ref = main, input = "false", want = "false"),
    list(ref = main, input = "true", want = "true"),
    list(ref = "refs/heads/fix/x", input = "", want = "true"),
    list(ref = "refs/heads/fix/x", input = "false", want = "true"),
    list(ref = "refs/pull/1/merge", input = "false", want = "true"),
    list(ref = "", input = "false", want = "true"), # unknown ref
    list(ref = main, input = "banana", want = "true") # unknown value
  )
  for (case in cases) {
    got <- run_mode_step(case$ref, case$input)
    expect_equal(got$status, 0L, info = paste(case$ref, case$input))
    expect_equal(
      got$output, paste0("dry_run=", case$want),
      info = paste("ref =", case$ref, "input =", case$input)
    )
  }
})

test_that("every side-effecting step is gated on a live run", {
  wf <- read_workflow("data-update.yml")
  steps <- side_effect_steps(wf)
  expect_gt(length(steps), 0) # the finder found the commit, deploy and mail steps
  for (s in steps) {
    expect_true(s$gated, info = paste0(s$job, " / ", s$name))
  }
})

test_that("Gmail secrets are only read by live steps and never at job level", {
  wf <- read_workflow("data-update.yml")
  lines <- workflow_code_lines("data-update.yml")
  hits <- grep("secrets\\.GMAIL", lines)
  expect_gt(length(hits), 0) # a live run must still be able to send
  for (job in names(wf$jobs)) {
    expect_false(
      any(grepl("secrets\\.GMAIL", unlist(wf$jobs[[job]]$env))),
      info = paste("job-level env of", job)
    )
  }
  expect_false(any(grepl("secrets\\.GMAIL", unlist(wf$env))))
  for (step in steps_mentioning(wf, "secrets\\.GMAIL")) {
    expect_true(is_live_gated(step[["if"]]), info = step$name)
  }
})

test_that("dry-run pipeline step reads no secret and sets the dry-run flag", {
  wf <- read_workflow("data-update.yml")
  steps <- workflow_steps(wf, "update-data")
  dry <- Filter(
    function(s) grepl("dry_run != 'false'", s[["if"]] %||% "", fixed = TRUE) &&
      grepl("tar_make_pipeline", paste(s$run, collapse = ""), fixed = TRUE),
    steps
  )
  expect_length(dry, 1)
  expect_false(grepl("secrets\\.", step_text(dry[[1]])))
  expect_equal(dry[[1]]$env$IRISHBUOYS_DRY_RUN, "true")
})

test_that("the built site is still uploaded as an artifact in a dry run", {
  wf <- read_workflow("data-update.yml")
  steps <- workflow_steps(wf, "update-data")
  site <- Filter(
    function(s) identical(s$uses, "actions/upload-artifact@v4") &&
      identical(s$with$name, "site"),
    steps
  )
  expect_length(site, 1)
  expect_null(site[[1]][["if"]])
})

test_that("deploy-pages cannot run in a dry run", {
  wf <- read_workflow("data-update.yml")
  expect_true(is_live_gated(wf$jobs[["deploy-pages"]][["if"]]))
  expect_true("mode" %in% unlist(wf$jobs[["deploy-pages"]]$needs))
})

test_that("the API files are checked before the site artifact is uploaded", {
  wf <- read_workflow("data-update.yml")
  steps <- workflow_steps(wf, "update-data")
  idx_check <- which(vapply(
    steps, function(s) grepl("check_api_outputs.R", paste(s$run, collapse = ""), fixed = TRUE), logical(1)
  ))
  idx_upload <- which(vapply(
    steps, function(s) identical(s$uses, "actions/upload-artifact@v4") &&
      identical(s$with$name, "site"), logical(1)
  ))
  expect_length(idx_check, 1)
  expect_length(idx_upload, 1)
  expect_lt(idx_check, idx_upload)
  check <- steps[[idx_check]]
  # it runs in a dry run too, and a failure fails the job (no continue-on-error)
  expect_null(check[["if"]])
  expect_null(check[["continue-on-error"]])
  expect_true(file.exists(testthat::test_path("..", "..", "scripts", "check_api_outputs.R")))
})

test_that("the Parquet is a fixed seed: CI does not commit it, and the file stays in the repo", {
  wf <- read_workflow("data-update.yml")
  commit <- Filter(
    function(s) grepl("git commit", paste(s$run, collapse = ""), fixed = TRUE),
    workflow_steps(wf, "update-data")
  )
  expect_length(commit, 1)
  # nothing under docs/ is staged, and the Parquet is not named in the step
  expect_false(grepl("git add docs", commit[[1]]$run, fixed = TRUE))
  expect_false(grepl("buoy_data.parquet", commit[[1]]$run, fixed = TRUE))

  # the seed the CI database is built from is still in the checkout...
  seed <- testthat::test_path("..", "..", "docs", "vignettes", "data", "buoy_data.parquet")
  skip_if_not(dir.exists(dirname(seed)), "docs/ is not in this checkout")
  expect_true(file.exists(seed))
  # ...and the workflow says it is refreshed by hand
  lines <- read_workflow_lines("data-update.yml")
  expect_true(any(grepl("refreshed by hand", lines, fixed = TRUE)))
})

# ---- Hugging Face copy: its own job, loud on failure ----

test_that("the Hugging Face push is its own job, not a step of update-data", {
  wf <- read_workflow("data-update.yml")
  expect_true("push-huggingface" %in% names(wf$jobs))
  for (step in workflow_steps(wf, "update-data")) {
    expect_false(grepl("huggingface", step_text(step), ignore.case = TRUE), info = step$name)
  }
  hf <- wf$jobs[["push-huggingface"]]
  expect_true(all(c("update-data", "mode") %in% unlist(hf$needs)))
  expect_true(is_live_gated(hf[["if"]]))
  # deploy-pages does not wait for it: a Hugging Face outage cannot block the site
  expect_false("push-huggingface" %in% unlist(wf$jobs[["deploy-pages"]]$needs))
})

test_that("the Hugging Face job fails loudly: no swallowed error, token never printed", {
  wf <- read_workflow("data-update.yml")
  hf <- wf$jobs[["push-huggingface"]]
  for (step in hf$steps) {
    expect_null(step[["continue-on-error"]], info = step$name)
    run <- paste(step$run, collapse = "\n")
    expect_false(grepl("exit 0", run, fixed = TRUE), info = step$name)
    expect_false(grepl("\\|\\|\\s*(true|echo)", run), info = step$name)
    expect_false(grepl("set -[a-z]*x", run), info = step$name)
    # no echo/printf of the token (the add-mask line is the one allowed mention)
    lines <- strsplit(run, "\n")[[1]]
    shown <- lines[grepl("(echo|printf|cat)[^|]*\\$\\{?HF_TOKEN", lines)]
    expect_equal(shown[!grepl("::add-mask::", shown, fixed = TRUE)], character(0), info = step$name)
  }
  # the old step skipped silently (`if: env.HF_TOKEN != ''`, then a warning and
  # exit 0 when the clone failed); the job now checks the token itself and fails
  expect_false(any(grepl("if:.*env\\.HF_TOKEN", workflow_code_lines("data-update.yml"))))
  run <- paste(unlist(lapply(hf$steps, function(s) s$run)), collapse = "\n")
  expect_match(run, "HF_TOKEN is not set", fixed = TRUE)
})

test_that("the Hugging Face job downloads the site into its own folder, not over the checkout", {
  wf <- read_workflow("data-update.yml")
  hf <- wf$jobs[["push-huggingface"]]
  dl <- Filter(function(s) grepl("download-artifact", s$uses %||% ""), hf$steps)
  expect_length(dl, 1L)
  # the checkout has a tracked docs/ (the seed Parquet); the download must not land on it
  expect_false(identical(dl[[1]]$with$path, "docs"))
  expect_false(grepl("^docs", dl[[1]]$with$path))
  run <- paste(unlist(lapply(hf$steps, function(s) s$run)), collapse = "\n")
  parquet_line <- grep('^\\s*PARQUET=', strsplit(run, "\n")[[1]], value = TRUE)
  expect_length(parquet_line, 1L)
  expect_match(parquet_line, dl[[1]]$with$path, fixed = TRUE)
  expect_false(grepl("PARQUET=\"docs/", parquet_line, fixed = TRUE))
})

test_that("the comments do not claim the old Hugging Face step never ran", {
  # The 23 Dec 2026 log shows it ran: the clone failed because the access token
  # was expired, and the error was reduced to a warning ("HF clone failed")
  lines <- read_workflow_lines("data-update.yml")
  expect_false(any(grepl("may never have run|never ran|cannot see", lines)))
  expect_true(any(grepl("expired", lines)))
})

test_that("a failed Hugging Face push opens or updates an issue under its own label", {
  wf <- read_workflow("data-update.yml")
  hf <- wf$jobs[["push-huggingface"]]
  expect_equal(hf$permissions$issues, "write")
  alert <- Filter(
    function(s) grepl("gh_issue_for_label.sh", paste(s$run, collapse = ""), fixed = TRUE),
    hf$steps
  )
  expect_length(alert, 1)
  expect_match(alert[[1]][["if"]], "failure()", fixed = TRUE)
  expect_match(paste(alert[[1]]$run, collapse = ""), "hf-sync", fixed = TRUE)
})

# ---- least privilege: each job holds only the permissions it uses ----

job_perms <- function(wf) lapply(wf$jobs, function(j) j$permissions)

test_that("every job declares its own permissions and the workflow default is read-only", {
  wf <- read_workflow("data-update.yml")
  expect_equal(wf$permissions, list(contents = "read"))
  for (job in names(wf$jobs)) {
    # `{}` is an empty list in YAML: no permission at all
    expect_true("permissions" %in% names(wf$jobs[[job]]), info = job)
  }
})

test_that("write permissions sit only on the jobs that need them", {
  wf <- read_workflow("data-update.yml")
  perms <- job_perms(wf)
  holders <- function(scope, value = "write") {
    sort(names(Filter(function(p) identical(p[[scope]], value), perms)))
  }
  # the commit step is in update-data; nothing else may write to the repository
  expect_equal(holders("contents"), "update-data")
  expect_equal(holders("pages"), "deploy-pages")
  expect_equal(holders("id-token"), "deploy-pages")
  expect_equal(holders("issues"), c("email-alert", "push-huggingface", "update-skipped"))
  # mode and the probe never write anything
  for (job in c("mode", "probe-erddap")) {
    expect_false(any(unlist(perms[[job]]) == "write"), info = job)
  }
  # deploy-pages writes pages and the token for it, and reads no repository content
  expect_null(perms[["deploy-pages"]]$contents)
})

test_that("the job with contents: write is the one that commits, and a dry run still holds it", {
  wf <- read_workflow("data-update.yml")
  committers <- names(Filter(function(j) {
    any(vapply(j$steps, function(s) grepl("git (commit|push)", paste(s$run, collapse = "\n")), logical(1)))
  }, wf$jobs))
  expect_equal(committers, "update-data")
  # The commit step is gated, but the job-level token is not: it exists in a dry
  # run too. The workflow says so, so nobody assumes otherwise.
  lines <- read_workflow_lines("data-update.yml")
  expect_true(any(grepl("dry run still holds", lines, ignore.case = TRUE)))
})

# ---- the ERDDAP probe says why it failed, and a skipped update is not a quiet success ----

test_that("the probe runs the probe script and publishes the reason", {
  wf <- read_workflow("data-update.yml")
  probe <- wf$jobs[["probe-erddap"]]
  runs <- paste(unlist(lapply(probe$steps, function(s) s$run)), collapse = "\n")
  expect_match(runs, "scripts/erddap_probe.sh", fixed = TRUE)
  expect_true(all(c("erddap_up", "reason", "probe_report") %in% names(probe$outputs)))
  uses <- vapply(probe$steps, function(s) s$uses %||% "", "")
  expect_true(any(grepl("actions/checkout", uses))) # the script comes from the checkout
})

test_that("a skipped update opens or updates an issue under its own label, never in a dry run", {
  wf <- read_workflow("data-update.yml")
  skipped <- wf$jobs[["update-skipped"]]
  expect_false(is.null(skipped))
  expect_true(is_live_gated(skipped[["if"]])) # a dry run raises nothing
  expect_match(skipped[["if"]], "always()", fixed = TRUE) # it must run when update-data was skipped
  expect_true(all(c("mode", "probe-erddap") %in% unlist(skipped$needs)))
  runs <- paste(unlist(lapply(skipped$steps, function(s) s$run)), collapse = "\n")
  expect_match(runs, "gh_issue_for_label.sh", fixed = TRUE)
  expect_match(runs, "update-skipped", fixed = TRUE)
  # it raises when the probe was down, and resolves when the update ran
  conds <- unlist(lapply(skipped$steps, function(s) s[["if"]]))
  expect_true(any(grepl("erddap_up == 'false'", conds, fixed = TRUE)))
  expect_true(any(grepl("deploy-pages.result == 'success'", conds, fixed = TRUE)))
})

test_that("the site keeps its previous content: the skipped job never deploys or needs a deploy", {
  wf <- read_workflow("data-update.yml")
  # deploy-pages does not depend on the report job, so a failing issue call cannot block it
  expect_false("update-skipped" %in% unlist(wf$jobs[["deploy-pages"]]$needs))
  runs <- paste(unlist(lapply(wf$jobs[["update-skipped"]]$steps, function(s) s$run)), collapse = "\n")
  expect_false(grepl("git (push|commit)|deploy-pages|upload-pages|configure-pages", runs))
  # and update-data is still skipped, not failed, when the probe is down
  expect_match(wf$jobs[["update-data"]][["if"]], "erddap_up == 'true'", fixed = TRUE)
})
