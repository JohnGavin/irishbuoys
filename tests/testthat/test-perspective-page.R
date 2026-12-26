# dashboard_perspective.qmd reads the published Parquet, which keeps the sensor
# faults as recorded and marks them. The page must leave the marked ones out.

# Runs the data chunk of the page on `rows`, saved where the page looks for them.
run_perspective_chunk <- function(rows) {
  path <- test_path("..", "..", "vignettes", "dashboard_perspective.qmd")
  skip_if_not(file.exists(path), "source tree not available")
  lines <- readLines(path, warn = FALSE)
  from <- grep("^```\\{r load-data\\}", lines)
  to <- grep("^```$", lines)
  code <- lines[(from + 1):(to[to > from][1] - 1)]
  root <- withr::local_tempdir()
  dir.create(file.path(root, "docs", "vignettes", "data"), recursive = TRUE)
  dir.create(file.path(root, "vignettes"))
  arrow::write_parquet(rows, file.path(root, "docs", "vignettes", "data", "buoy_data.parquet"))
  env <- new.env(parent = globalenv())
  said <- withr::with_dir(file.path(root, "vignettes"), {
    utils::capture.output(suppressWarnings(eval(parse(text = code), env)))
  })
  list(daily = env$buoy_daily, said = paste(said, collapse = "\n"))
}

fault_rows <- function() {
  m2 <- read_m2_fault_fixture()
  fill_obs_columns(m2)
}

test_that("the page leaves out the readings that the Parquet marks", {
  marked <- flag_wave_faults(fault_rows())
  shown <- run_perspective_chunk(marked)
  masked <- mask_wave_faults(fault_rows())
  expect_equal(max(fault_rows()$hmax), 21.719)
  expect_equal(max(shown$daily$max_hmax, na.rm = TRUE), round(max(masked$hmax, na.rm = TRUE), 2))
  # Hs of a repeated record too
  day <- as.Date(masked$time)
  expect_equal(shown$daily$mean_wave_height,
               unname(vapply(split(masked$wave_height, factor(day, unique(day))), function(x) {
                 if (all(is.na(x))) NaN else round(mean(x, na.rm = TRUE), 2)
               }, numeric(1))))
  n <- sum(marked$wave_fault & !is.na(marked$hmax))
  expect_match(shown$said, paste(n, "Hmax readings left out"), fixed = TRUE)
})

test_that("a file without marks still works, and the page says so", {
  shown <- run_perspective_chunk(fault_rows())
  expect_equal(max(shown$daily$max_hmax, na.rm = TRUE), 21.72)
  expect_match(shown$said, "no sensor-fault marks", fixed = TRUE)
})
