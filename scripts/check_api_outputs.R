# Pre-upload check of the public API files (data-update.yml).
#
# Usage: Rscript scripts/check_api_outputs.R [--api-dir D] [--parquet P] [--db F]
#
# Exit status: 0 = pass, 1 = fail (a file is missing/empty/invalid, or
# latest.json / the Parquet is older than the database), 3 = could not decide
# (the database could not be read, and nothing else is wrong). The workflow
# treats any non-zero status as a failed step, so "could not decide" never
# passes silently.

args <- commandArgs(trailingOnly = TRUE)
opt <- function(flag, default) {
  i <- match(flag, args)
  if (is.na(i) || i == length(args)) default else args[[i + 1L]]
}

root <- Sys.getenv("IRISHBUOYS_ROOT", unset = ".")
suppressMessages(pkgload::load_all(root, quiet = TRUE))

res <- check_api_outputs(
  api_dir = opt("--api-dir", "docs/api/v1"),
  parquet_path = opt("--parquet", "docs/vignettes/data/buoy_data.parquet"),
  db_path = opt("--db", "inst/extdata/irish_buoys.duckdb")
)

fmt <- function(t) if (is.na(t)) "n/a" else format(t, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
cat(sprintf(
  "Newest observation: database %s | latest.json %s | Parquet %s\n",
  fmt(res$newest$database), fmt(res$newest$latest_json), fmt(res$newest$parquet)
))

if (res$status == "pass") {
  cat("API output check: PASS\n")
  quit(status = 0L)
}
if (res$status == "fail") {
  for (p in res$problems) cat(sprintf("::error title=API output check::%s\n", p))
  cat("API output check: FAIL\n")
  quit(status = 1L)
}
cat(sprintf("::error title=API output check::could not decide: %s\n", res$reason))
cat("API output check: INDETERMINATE\n")
quit(status = 3L)
