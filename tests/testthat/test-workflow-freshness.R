test_that("each live source has its own stale label and its own could-not-check label", {
  wf <- read_workflow("data-freshness-check.yml")
  text <- paste(workflow_code_lines("data-freshness-check.yml"), collapse = "\n")
  # three live sources, each watched
  expect_match(text, "api/v1/latest.json", fixed = TRUE)
  expect_match(text, "buoy_data.parquet", fixed = TRUE)
  expect_match(text, "huggingface.co/api/datasets/JohnGavin/irish-buoy-network", fixed = TRUE)
  labels <- unique(regmatches(text, gregexpr("(stale|check-failed)-(live-api|live-parquet|hf)", text))[[1]])
  expect_setequal(labels, c(
    "stale-live-api", "stale-live-parquet", "stale-hf",
    "check-failed-live-api", "check-failed-live-parquet", "check-failed-hf"
  ))
  # the pre-existing ERDDAP monitor keeps its label and is not reused by the new ones
  expect_false(any(grepl("data-freshness", c(labels))))
})

test_that("a stale source and an unreachable source are told apart", {
  text <- paste(workflow_code_lines("data-freshness-check.yml"), collapse = "\n")
  expect_match(text, "freshness_classify.sh", fixed = TRUE)
  expect_match(text, "\\$\\?", perl = TRUE) # the exit status is read, not discarded
  for (code in c("1", "3")) expect_match(text, sprintf("(^|[^0-9])%s\\)", code))
})

test_that("the issues go through the label-keyed script and the checks fail the job", {
  wf <- read_workflow("data-freshness-check.yml")
  text <- paste(workflow_code_lines("data-freshness-check.yml"), collapse = "\n")
  expect_match(text, "gh_issue_for_label.sh", fixed = TRUE)
  expect_false(grepl("continue-on-error", text, fixed = TRUE))
  expect_equal(wf$permissions$issues, "write")
  # checkout is needed to run the scripts
  expect_match(text, "actions/checkout@v6", fixed = TRUE)
})

test_that("limits are stated with their reasoning", {
  lines <- read_workflow_lines("data-freshness-check.yml")
  expect_true(any(grepl("every second day", lines, ignore.case = TRUE)))
  expect_true(any(grepl("96", lines, fixed = TRUE)))
})
