# Was the weekly email sent? (data-update.yml, step `email`)
#
# Usage: Rscript scripts/email_status.R [--store S]
#
# Writes `status=` and `reason=` (see email_delivery_status()) to
# $GITHUB_OUTPUT. The email-alert job turns anything other than "sent" into an
# error and an issue. A status that cannot be read is "unknown", which is
# reported too. The exit status is 0 in every case, so the site still deploys.

args <- commandArgs(trailingOnly = TRUE)
root <- Sys.getenv("IRISHBUOYS_ROOT", unset = ".")
suppressMessages(pkgload::load_all(root, quiet = TRUE))
store <- if ("--store" %in% args) args[[match("--store", args) + 1L]] else targets::tar_config_get("store")

result <- tryCatch(
  targets::tar_read_raw("email_sent", store = store),
  error = function(e) {
    cat("email_sent could not be read:", conditionMessage(e), "\n")
    NULL
  }
)
out <- email_delivery_status(result)
lines <- paste0(c("status=", "reason="), c(out$status, out$reason))
cat(lines, sep = "\n")
github_output <- Sys.getenv("GITHUB_OUTPUT")
if (nzchar(github_output)) {
  cat(lines, file = github_output, sep = "\n", append = TRUE)
}
