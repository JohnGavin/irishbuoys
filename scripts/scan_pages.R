# Scan of the rendered pages before the deploy (data-update.yml).
#
# Usage: Rscript scripts/scan_pages.R [--site DIR] [--report FILE]
#
# Exit status: 0 = pass, 1 = fail (at least one fault), 2 = usage error,
# 3 = could not decide. In GitHub Actions it also sets three step outputs:
#   status   pass, fail or undecided
#   deploy   yes or no; "no" only when a page that carries the data is broken
#   report   the faults, one per line
# See ?scan_pages for the rules and for what stops a deploy.

args <- commandArgs(trailingOnly = TRUE)
usage <- function(...) {
  message(...)
  message("usage: scan_pages.R [--site DIR] [--report FILE]")
  quit(status = 2L)
}
known <- c("--site", "--report")
if (length(args) %% 2L != 0L || !all(args[c(TRUE, FALSE)] %in% known)) usage("unknown or incomplete argument")
opt <- function(flag, default) {
  i <- match(flag, args)
  if (is.na(i)) default else args[[i + 1L]]
}
site <- opt("--site", "docs")
if (!dir.exists(site)) usage("no such folder: ", site)

root <- Sys.getenv("IRISHBUOYS_ROOT", unset = ".")
suppressMessages(pkgload::load_all(root, quiet = TRUE))

# A scan that stops is "could not decide", with the reason; never a pass.
res <- tryCatch(scan_pages(site), error = function(e) {
  list(
    status = "undecided", deploy = TRUE, findings = data.frame(),
    undecided = paste("the scan stopped:", gsub("\\s+", " ", conditionMessage(e))), pages = character()
  )
})
lines <- page_scan_lines(res)

cat(sprintf("Scanned %d pages in %s\n", length(res$pages), site))
if (length(lines) > 0L) cat(lines, sep = "\n")
cat(sprintf("Page scan: %s | deploy: %s\n", toupper(res$status), if (res$deploy) "yes" else "no"))

report <- opt("--report", "")
if (nzchar(report)) writeLines(lines, report)
out <- Sys.getenv("GITHUB_OUTPUT")
if (nzchar(out)) {
  # a delimiter that no page can contain by accident
  end <- paste0("SCAN_", paste(sample(c(LETTERS, 0:9), 24L, replace = TRUE), collapse = ""))
  cat(
    paste0("status=", res$status), paste0("deploy=", if (res$deploy) "yes" else "no"),
    paste0("report<<", end), lines, end,
    file = out, sep = "\n", append = TRUE
  )
}
quit(status = c(pass = 0L, fail = 1L, undecided = 3L)[[res$status]])
