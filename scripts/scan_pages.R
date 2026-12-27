# Scan of the rendered pages before the deploy (data-update.yml).
#
# Usage: Rscript scripts/scan_pages.R [--site DIR] [--live URL] [--report FILE]
#                                     [--outputs FILE]
#
# With --live (the address of the published site), a page that carries the data
# and is broken is replaced in DIR by its last good copy from there, with a note
# about its age (R/page_restore.R). DIR also gets page_versions.json, which says
# which pages are good; the next run needs it to find that copy.
#
# Exit status: 0 = pass, 1 = fail (at least one fault, or an older copy of a page
# had to be used), 2 = usage error, 3 = could not decide. With --outputs it also
# writes the answer to FILE, in the form of GitHub Actions step outputs:
#   status   pass, fail or undecided
#   deploy   yes or no; "no" only when a page that carries the data is broken and
#            has no good copy
#   older    the pages shown in an older version and when they were built, or ""
#   unchecked  yes when something could not be checked, whatever the status
#   report   the faults, one per line; cut off after 40, so decide nothing from it
# FILE is written before a download starts (deploy=no) and replaced at the end,
# each time as a whole: a scan that is killed never leaves half an answer, and
# never lets a page through that it already knows to be broken.
# See ?scan_pages for the rules and for what stops a deploy.

args <- commandArgs(trailingOnly = TRUE)
usage <- function(...) {
  message(...)
  message("usage: scan_pages.R [--site DIR] [--live URL] [--report FILE] [--outputs FILE]")
  quit(status = 2L)
}
known <- c("--site", "--live", "--report", "--outputs")
if (length(args) %% 2L != 0L || !all(args[c(TRUE, FALSE)] %in% known)) usage("unknown or incomplete argument")
opt <- function(flag, default) {
  i <- match(flag, args)
  if (is.na(i)) default else args[[i + 1L]]
}
site <- opt("--site", "docs")
if (!dir.exists(site)) usage("no such folder: ", site)

root <- Sys.getenv("IRISHBUOYS_ROOT", unset = ".")
suppressMessages(pkgload::load_all(root, quiet = TRUE))

set_outputs <- function(res) {
  out <- opt("--outputs", "")
  if (!nzchar(out)) {
    return(invisible())
  }
  older <- if (NROW(res$older) > 0L) paste0(res$older$page, " (built ", res$older$built, ")", collapse = ", ")
  # a delimiter that no page can contain by accident
  end <- paste0("SCAN_", paste(sample(c(LETTERS, 0:9), 24L, replace = TRUE), collapse = ""))
  part <- paste0(out, ".part")
  writeLines(c(
    paste0("status=", res$status), paste0("deploy=", if (res$deploy) "yes" else "no"),
    paste0("older=", older %||% ""), paste0("unchecked=", if (length(res$undecided) > 0L) "yes" else "no"),
    paste0("report<<", end), page_scan_lines(res), end
  ), part)
  if (!file.rename(part, out)) cli::cli_abort("The result could not be written to {.file {out}}.")
}

# A scan that stops is "could not decide", with the reason; never a pass. What it
# already knew to be broken stays held back.
first_result <- NULL
res <- tryCatch(
  scan_and_keep_good(site, opt("--live", ""), on_first = function(first) {
    first_result <<- first
    set_outputs(first)
  }),
  error = function(e) {
    why <- paste("the scan stopped:", gsub("\\s+", " ", conditionMessage(e)))
    if (!is.null(first_result)) {
      first_result$undecided <- c(first_result$undecided, why)
      return(first_result)
    }
    list(
      status = "undecided", deploy = TRUE, findings = data.frame(), undecided = why, pages = character()
    )
  }
)
lines <- page_scan_lines(res)

cat(sprintf("Scanned %d pages in %s\n", length(res$pages), site))
if (length(lines) > 0L) cat(lines, sep = "\n")
cat(sprintf("Page scan: %s | deploy: %s\n", toupper(res$status), if (res$deploy) "yes" else "no"))

report <- opt("--report", "")
if (nzchar(report)) writeLines(lines, report)
set_outputs(res)
quit(status = c(pass = 0L, fail = 1L, undecided = 3L)[[res$status]])
