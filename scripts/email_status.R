# What happened to the weekly email? (data-update.yml, step `email`)
#
# Usage: Rscript scripts/email_status.R [--store S]
#
# Writes `status=`, `reason=` and `sent_on=` (see email_delivery_status()) to
# $GITHUB_OUTPUT. The next step records the day of a "sent" email. The
# email-alert job turns anything other than "sent" and "not_due" into an error
# and an issue. A status that cannot be read is "unknown", which is reported too.
# The exit status is 0 in every case, so the site still deploys.
# Reads WEEKLY_EMAIL_LAST_SENT (see R/weekly_email_rule.R).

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
lines <- paste0(c("status=", "reason=", "sent_on="), c(out$status, out$reason, out$sent_on))
cat(lines, sep = "\n")
github_output <- Sys.getenv("GITHUB_OUTPUT")
if (nzchar(github_output)) {
  cat(lines, file = github_output, sep = "\n", append = TRUE)
}
