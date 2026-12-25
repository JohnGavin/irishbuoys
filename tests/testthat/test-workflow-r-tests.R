# The R test suite must run on every pull request (nothing ran it before).
# These tests inspect the workflow file, so they fail while it is missing.

test_that("r-tests.yml exists and runs on pull_request", {
  lines <- workflow_code_lines("r-tests.yml")
  wf <- read_workflow("r-tests.yml")
  trig <- workflow_triggers(wf)
  expect_true("pull_request" %in% names(trig))
  expect_false("pull_request_target" %in% names(trig))
  expect_false(any(grepl("pull_request_target", lines)))
})

test_that("r-tests.yml has read-only permissions and no secrets", {
  lines <- workflow_code_lines("r-tests.yml")
  wf <- read_workflow("r-tests.yml")
  expect_equal(wf$permissions, list(contents = "read"))
  # Not even the automatic GITHUB_TOKEN: nothing in the file may read a secret.
  expect_false(any(grepl("secrets\\.", lines)))
  # Binary cache is read-only (no authToken) and magic-nix-cache is not used.
  expect_false(any(grepl("magic-nix-cache", lines)))
  expect_false(any(grepl("authToken", lines)))
})

test_that("r-tests.yml pins actions exactly as the existing workflows do", {
  used <- workflow_uses(workflow_code_lines("r-tests.yml"))
  known <- workflow_uses(workflow_code_lines("data-update.yml"))
  expect_gt(length(used), 0)
  expect_equal(setdiff(used, known), character(0))
})

test_that("r-tests.yml runs devtools::test() inside the project nix shell", {
  wf <- read_workflow("r-tests.yml")
  runs <- unlist(lapply(workflow_steps(wf, "r-tests"), function(s) s$run))
  expect_true(any(grepl("nix-shell default.nix -A shell", runs, fixed = TRUE) &
    grepl("devtools::test", runs, fixed = TRUE)))
})
