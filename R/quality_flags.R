#' Quality-Control Flags
#'
#' @description
#' The provider (Marine Institute ERDDAP) defines the quality flag as
#' `0` = unknown (the observation has not been quality checked), `1` = good,
#' `9` = missing. This file is the one home for that definition and for the
#' choice of which rows are "usable"; no other code compares `qc_flag` with a
#' bare number.
#'
#' Why a choice is needed: the data arrive with flag `0` on every row (the
#' provider does not run its check before the data are published), so a filter
#' for "good only" (`qc_flag == 1`) returns nothing. The pipeline therefore
#' treats a row as **usable** when its flag is `0` or `1`, and not usable when
#' it is `9` (missing), `NA`, or a code the provider has not defined. A row
#' with flag `0` is usable but is never called good: reports show the three
#' groups separately ([qc_summary()]).
#'
#' @format `qc_usable_flags` is the integer vector `c(0L, 1L)`.
#' @name quality_flags
#' @seealso [qc_is_usable()], [qc_filter_usable()], [qc_status()], [qc_summary()]
NULL

#' @rdname quality_flags
#' @export
qc_not_checked_flag <- 0L

#' @rdname quality_flags
#' @export
qc_good_flag <- 1L

#' @rdname quality_flags
#' @export
qc_missing_flag <- 9L

#' @rdname quality_flags
#' @export
qc_usable_flags <- c(qc_not_checked_flag, qc_good_flag)

#' Is an observation usable?
#'
#' @param x Integer vector of `qc_flag` values.
#' @return Logical vector: `TRUE` for flag 0 (not checked) or 1 (good);
#'   `FALSE` for 9 (missing), `NA` and any other code.
#' @family quality_flags
#' @export
#' @examples
#' qc_is_usable(c(0L, 1L, 9L, NA))
qc_is_usable <- function(x) {
  !is.na(x) & x %in% qc_usable_flags
}

#' Keep the usable rows of a table
#'
#' Works on a data frame and on a lazy database table (it is translated to
#' SQL), so every filter in the pipeline can use it.
#'
#' @param data A data frame or lazy `dplyr` table with a `qc_flag` column.
#' @return `data` restricted to rows where [qc_is_usable()] holds.
#' @family quality_flags
#' @export
#' @examples
#' qc_filter_usable(data.frame(qc_flag = c(0L, 1L, 9L, NA)))
qc_filter_usable <- function(data) {
  usable <- qc_usable_flags
  dplyr::filter(data, .data$qc_flag %in% !!usable)
}

#' Name the quality-flag groups
#'
#' @param x Integer vector of `qc_flag` values.
#' @return A factor with levels `good` (1), `not checked` (0), `missing` (9),
#'   `other` (any other code) and `no flag` (`NA`), always in that order.
#' @family quality_flags
#' @export
#' @examples
#' qc_status(c(1L, 0L, 9L, NA, 3L))
qc_status <- function(x) {
  levels <- c("good", "not checked", "missing", "other", "no flag")
  label <- rep("other", length(x))
  label[!is.na(x) & x == qc_good_flag] <- "good"
  label[!is.na(x) & x == qc_not_checked_flag] <- "not checked"
  label[!is.na(x) & x == qc_missing_flag] <- "missing"
  label[is.na(x)] <- "no flag"
  factor(label, levels = levels)
}

#' Count good, not checked and missing observations separately
#'
#' @param data A data frame or lazy `dplyr` table with a `qc_flag` column.
#' @return A data frame with one row per group of [qc_status()] (always all
#'   five), and columns `status`, `n` (integer) and `share` (of all rows;
#'   `NA` when there are no rows).
#' @family quality_flags
#' @export
#' @examples
#' qc_summary(data.frame(qc_flag = c(0L, 0L, 1L, 9L)))
qc_summary <- function(data) {
  counts <- data |>
    dplyr::count(.data$qc_flag) |>
    dplyr::collect()
  status <- qc_status(counts$qc_flag)
  n <- as.integer(tapply(counts$n, status, sum, default = 0L))
  n[is.na(n)] <- 0L
  total <- sum(n)
  data.frame(
    status = levels(status),
    n = n,
    share = if (total > 0L) n / total else rep(NA_real_, length(n)),
    stringsAsFactors = FALSE
  )
}
