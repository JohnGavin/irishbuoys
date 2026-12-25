# Is the data behind the weekly email fresh? (data-update.yml)
#
# Usage: Rscript scripts/check_email_freshness.R [--store S]
#
# Prints the verdict of email_freshness(), the rule that also decides whether
# the email is sent. A warning annotation appears only when the email would be
# refused: one silent station is an outage of that station (the email names it),
# not stale data. Never stops the run: the site still deploys.

args <- commandArgs(trailingOnly = TRUE)
root <- Sys.getenv("IRISHBUOYS_ROOT", unset = ".")
suppressMessages(pkgload::load_all(root, quiet = TRUE))
store <- if ("--store" %in% args) args[[match("--store", args) + 1L]] else targets::tar_config_get("store")

summary <- targets::tar_read_raw("email_summary_data", store = store)
fresh <- email_freshness(summary$ingestion_stats)
if (fresh$refused) {
  cat("::warning title=Weekly email data is stale::", fresh$text, "\n", sep = "")
}
cat("Email data: ", fresh$verdict, " - ", fresh$text, "\n", sep = "")
