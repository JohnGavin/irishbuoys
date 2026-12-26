# A missing interval comparison must not empty the return-level endpoint: a
# return(NULL) inside the target used to end the whole command.

rl_levels <- data.frame(
  station = rep(c("M3", "M6"), each = 3), variable = "avg_wave",
  return_period = rep(c(1, 5, 10), 2), return_level = c(8.123, 10, 11, 14, 15, 16)
)

rl_target <- function(ci, levels = rl_levels) {
  eval_target("plan_api.R", "plan_api", "api_return_levels", list(
    return_levels_per_station = levels, ci_comparison_per_station = ci,
    wave_record_cautions = list(return_levels_api = "two types of wave record")
  ))
}

test_that("return levels are published when the interval comparison is empty or absent", {
  for (ci in list(NULL, cbind(rl_levels, method = "delta")[0, ],
                  transform(rl_levels, method = "delta", return_level = NA_real_))) {
    res <- rl_target(ci)
    expect_false(is.null(res))
    expect_equal(res$data$by_station$M3$avg_wave, list(`1yr` = 8.12, `5yr` = 10, `10yr` = 11))
    expect_equal(names(res$data$by_station), c("M3", "M6"))
    expect_length(res$data$ci_methods, 0L)
    expect_equal(res$data$caution, "two types of wave record")
  }
})

test_that("the comparison is nested by station, variable, method and period", {
  ci <- rbind(cbind(rl_levels, method = "delta"),
              transform(rl_levels, method = "profile", return_level = return_level + 1))
  m <- rl_target(ci)$data$ci_methods
  expect_equal(names(m), c("M3", "M6"))
  expect_equal(names(m$M6$avg_wave), c("delta", "profile"))
  expect_equal(m$M6$avg_wave$profile, list(`1yr` = 15, `5yr` = 16, `10yr` = 17))
})

test_that("a broken comparison stops the target instead of vanishing", {
  expect_error(rl_target(data.frame(oops = 1)))
})
