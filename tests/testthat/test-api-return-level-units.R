# The return-level table of the API page: every row has its unit. The names of
# the variables come from the real target that computes the return levels, so a
# renamed variable cannot leave the column empty again.

test_that("every row of the return-level table has the right unit", {
  skip_if_not_installed("DT")
  skip_if_not_installed("tarchetypes")
  fits <- list(M3 = list(medium = list()))
  levels <- suppressMessages(eval_target(
    "plan_wave_analysis.R", "plan_wave_analysis", "return_levels_per_station",
    list(
      gpd_wave_per_station = fits, gpd_hmax_per_station = fits,
      gpd_wind_per_station = fits, gpd_gust_per_station = fits,
      calculate_gpd_return_levels = function(...) {
        data.frame(return_period = c(1, 5, 10), return_level = c(8, 10, 11))
      }
    )
  ))
  api <- eval_target("plan_api.R", "plan_api", "api_return_levels", list(
    return_levels_per_station = levels,
    ci_comparison_per_station = cbind(levels, method = "delta"),
    wave_record_cautions = list(return_levels_api = "")
  ))
  shown <- eval_target("plan_api.R", "plan_api", "api_vignette_return_levels_dt", list(
    api_return_levels = api
  ))$x$data

  expect_equal(nrow(shown), 4L)
  # the label of each variable ends in its unit: "Avg Wind (kn)"
  labels <- unique(levels[, c("variable", "variable_label")])
  unit <- sub(".*\\((.*)\\)$", "\\1", labels$variable_label)
  expect_equal(shown$unit, unit[match(shown$variable, labels$variable)])
  expect_setequal(shown$unit, c("m", "kn"))
})
