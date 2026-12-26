# One definition of a rogue wave, rogue_wave_rule(), used everywhere.

test_that("is_rogue_wave applies ratio, sea state and fault mark", {
  # ratio exactly 2 is not above 2; Hs of exactly 2 m is high enough
  expect_equal(
    is_rogue_wave(hmax = c(8, 8.01, 4.01, 4.5, NA, 9), wave_height = c(4, 4, 2, 1.99, 4, NA)),
    c(FALSE, TRUE, TRUE, FALSE, FALSE, FALSE)
  )
  expect_equal(is_rogue_wave(c(9, 9), c(4, 4), c(TRUE, FALSE)), c(FALSE, TRUE))
  expect_equal(is_rogue_wave(numeric(), numeric()), logical())
})

test_that("the rule in words and every user of it follow the one home", {
  changed <- .rogue_wave_rule
  changed$ratio <- 2.5
  changed$min_hs <- 3
  local_mocked_bindings(.rogue_wave_rule = changed, .package = "irishbuoys")
  expect_match(rogue_wave_rule_text(), "Hmax above 2.5 times Hs, Hs at least 3 m", fixed = TRUE)
  d <- data.frame(
    time = as.POSIXct("2024-01-01", tz = "UTC") + 36000 * 1:4, station_id = "M3",
    wave_height = c(4, 4, 2.5, 4), hmax = c(9, 10.1, 7, 5), wave_period = 6:9,
    wind_speed = 20, gust = 24
  )
  # only row 2 has a ratio above 2.5 in a sea of 3 m
  expect_equal(add_wave_metrics(d)$is_rogue, c(FALSE, TRUE, FALSE, FALSE))
  cmp <- compare_rogue_wave_gust(d)
  expect_equal(cmp$n_events[1], 1L)
  expect_equal(cmp$n_eligible[1], 3L)
  expect_match(cmp$definition[1], "2.5 times", fixed = TRUE)
  expect_equal(unname(irishbuoys:::ib_rogue_ratio_thresholds()[["rogue"]]), 2.5)
  expect_match(generate_api_methods()$data$rogue_wave_detection$criterion, "2.5 times", fixed = TRUE)
  expect_match(get_variable_docs("Hmax")$rogue_wave_threshold, "2.5 times", fixed = TRUE)
  con <- connect_duckdb(db_path = make_obs_db(d))
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  expect_equal(nrow(suppressMessages(detect_rogue_waves(con))), 1L)
  expect_equal(suppressMessages(analyze_rogue_statistics(con))$overall$rogue_count, 1L)
})

test_that("the gust-against-wave plot shows no rogue wave in a small sea", {
  d <- data.frame(
    time = as.POSIXct("2024-01-01", tz = "UTC") + 3600 * 1:3, station_id = "M3",
    wave_height = c(4, 1, 1), hmax = c(9, 2.5, 1.5), wind_speed = 10, gust = c(12, 12, 18)
  )
  b <- plotly::plotly_build(create_plot_gusts_vs_waves(d))$x
  shown <- sort(unlist(lapply(b$data, function(tr) tr$x)))
  expect_equal(as.numeric(shown), c(1.5, 2.25))
})

test_that("validate_rogue_events warns about an event in a sea below the limit", {
  ok <- data.frame(station_id = "M3", time = Sys.time(), wave_height = 4, hmax = 9, rogue_ratio = 2.25)
  expect_no_warning(validate_rogue_events(ok))
  small <- transform(ok, wave_height = 1.5, hmax = 3.6, rogue_ratio = 2.4)
  expect_warning(validate_rogue_events(small), "issues")
})

# No page or plan may carry its own rogue-wave comparison. The files named here
# belong to the weekly email and telemetry work and still have one.
own_rule <- "(hmax|wave_ratio|rogue_ratio|Signif Wave|\\bHs\\b)[^\\n]{0,30}>\\s*\\*{0,2}2(\\.0)?(?![0-9.])|>\\s*2(\\.0)?\\s*(x|\\*|×)"
elsewhere <- c("plan_quality_control.R", "plan_telemetry.R", "email_summary.R", "telemetry.qmd")

test_that("no second copy of the ratio in code or pages", {
  root <- test_path("..", "..")
  skip_if_not(dir.exists(file.path(root, "vignettes")), "source tree not available")
  files <- c(
    list.files(file.path(root, "R"), "\\.R$", full.names = TRUE),
    list.files(file.path(root, "R", "tar_plans"), "\\.R$", full.names = TRUE),
    list.files(file.path(root, "vignettes"), "\\.qmd$", full.names = TRUE)
  )
  files <- files[!basename(files) %in% elsewhere]
  hits <- unlist(lapply(files, function(f) {
    l <- readLines(f, warn = FALSE)
    # comments are not code; the README query is text for users (tested below)
    # and wave_science.R explains the general literature
    if (basename(f) %in% c("plan_doc_examples.R", "wave_science.R")) return(character())
    at <- setdiff(grep(own_rule, l, perl = TRUE), grep("^\\s*#", l))
    if (length(at)) paste0(basename(f), ":", at, ": ", trimws(l[at]))
  }))
  expect_equal(as.character(hits), character())
  # positive controls: the lines this test was written for
  expect_true(grepl(own_rule, "dplyr::filter(.data$ratio > 2.0)  # rogue_ratio > 2.0", perl = TRUE))
  expect_true(grepl(own_rule, "Max Wave / Signif Wave > 2.0", perl = TRUE))
  expect_true(grepl(own_rule, "hmax > 2 * wave_height", perl = TRUE))
})

# ---- the README queries ------------------------------------------------------

test_that("the README query finds rogue waves in data whose qc_flag is 0", {
  root <- test_path("..", "..")
  skip_if_not(file.exists(file.path(root, "README.qmd")), "source tree not available")
  t0 <- as.POSIXct("2024-01-01", tz = "UTC")
  d <- data.frame(
    time = t0 + 36000 * 1:4, station_id = "M3", wave_height = c(4, 5, 1, 4),
    hmax = c(9, 11, 2.5, 9.5), wave_period = 6:9, qc_flag = c(0L, 0L, 0L, 9L)
  )
  con <- connect_duckdb(db_path = make_obs_db(d))
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  for (f in c("README.qmd", "README.md")) {
    txt <- paste(readLines(file.path(root, f), warn = FALSE), collapse = "\n")
    sql <- regmatches(txt, regexpr("SELECT station_id, time, wave_height, hmax[^\"]*", txt))
    expect_length(sql, 1L)
    expect_equal(DBI::dbGetQuery(con, sql)$hmax, c(11, 9), label = f)
    # the dplyr form gives the same rows
    verbs <- regmatches(txt, regexpr("tbl\\(con, \"buoy_data\"\\) \\|>\\n  filter\\([\\s\\S]*?collect\\(\\)", txt, perl = TRUE))
    env <- new.env(parent = asNamespace("dplyr"))
    env$con <- con
    expect_equal(eval(parse(text = verbs), env)$hmax, c(11, 9), label = paste(f, "dplyr"))
  }
  # and the pipeline copy of the query is the README's
  example <- plan_targets("plan_doc_examples.R")$code_readme_sql_rogue$command$expr
  code <- paste(eval(as.call(c(quote(`{`), as.list(example)[-(1:2)]))), collapse = "\n")
  qmd <- paste(readLines(file.path(root, "README.qmd"), warn = FALSE), collapse = "\n")
  expect_true(grepl(code, qmd, fixed = TRUE))
})
