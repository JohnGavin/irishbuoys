# When a page that carries the buoy data is broken, the last good copy of it is
# published in its place, so that the new data files do not have to wait.
#
# Where the good copy comes from: the published site itself. It is the only copy
# that is always there (the artifacts of a run are kept for one day, a cache can
# be evicted, and no HTML is committed). Every deploy writes page_versions.json
# into the site: for each core page without a blocking fault, when it was built,
# and the MD5 checksum (a fingerprint of the content) of each file it needs. A
# site without that file has no copy that is known to be good.
#
# The pages load no data files: their tables and charts are inside the page, and
# their scripts and styles are in the folder <page>_files next to it, which is
# taken along. So an older page works beside newer data files.

.page_versions_name <- "page_versions.json"
.older_note_id <- "older-version-of-this-page"

# Folder with the scripts and styles of a page
.page_own_dir <- function(page) sub("\\.html$", "_files", page)

.utc_stamp <- function(time) format(time, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")

#' Record which pages of a site are good, and when they were built
#'
#' @param site_dir Folder of the built site.
#' @param pages Core pages without a blocking fault.
#' @param older Data frame with `page` and `built` of the pages that are older
#'   copies; they keep the time they were built.
#' @param now Time of this build.
#' @return The path of the file, invisibly.
#' @noRd
write_page_versions <- function(site_dir, pages, older = NULL, now = Sys.time()) {
  versions <- lapply(stats::setNames(pages, pages), function(page) {
    own <- .page_own_dir(page)
    files <- c(page, sprintf("%s/%s", own, list.files(file.path(site_dir, own), recursive = TRUE)))
    built <- older$built[older$page == page]
    list(
      built = if (length(built) == 1L) built else .utc_stamp(now),
      files = stats::setNames(as.list(unname(tools::md5sum(file.path(site_dir, files)))), files)
    )
  })
  path <- file.path(site_dir, .page_versions_name)
  jsonlite::write_json(versions, path, auto_unbox = TRUE, pretty = TRUE)
  invisible(path)
}

# Download `files` below `live_url` into `dir`; TRUE per file whose checksum fits.
# A file that does not fit is asked for again: right after a deploy the site can
# serve old and new files side by side for some minutes.
.fetch_files <- function(files, md5, live_url, dir, tries = 3L, wait = 20) {
  to <- file.path(dir, files)
  for (d in unique(dirname(to))) dir.create(d, recursive = TRUE, showWarnings = FALSE)
  from <- paste0(live_url, "/", vapply(files, utils::URLencode, ""))
  ok <- rep(FALSE, length(files))
  for (try in seq_len(tries)) {
    if (try > 1L) Sys.sleep(wait)
    for (i in which(!ok)) {
      # a failed download is seen in the checksum
      tryCatch(
        utils::download.file(from[i], to[i], mode = "wb", quiet = TRUE),
        error = function(e) cli::cli_alert_warning("{files[i]}: {conditionMessage(e)}"),
        warning = function(w) cli::cli_alert_warning("{files[i]}: {conditionMessage(w)}")
      )
      ok[i] <- identical(unname(tools::md5sum(to[i])), md5[[i]])
    }
    if (all(ok)) break
  }
  ok
}

# Put a note at the top of the page that says how old it is. A page that is
# published as an older version for the second time already has it.
.add_older_note <- function(path, built) {
  raw <- readBin(path, "raw", file.size(path))
  html <- rawToChar(raw)
  if (grepl(.older_note_id, html, fixed = TRUE, useBytes = TRUE)) {
    return(TRUE)
  }
  body <- regexpr("</head>\\s*<body[^>]*>", html, perl = TRUE, useBytes = TRUE)
  if (body < 0L) {
    return(FALSE)
  }
  end <- body + attr(body, "match.length") - 1L
  day <- as.POSIXct(built, format = "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
  # both colours are set here, so the note can be read in light and in dark mode
  note <- sprintf(
    paste0(
      "\n<div id=\"%s\" role=\"note\" style=\"background-color:#ffe69c;color:#332701;",
      "padding:0.75rem 7rem 0.75rem 1rem;font-weight:600;flex:none;\">",
      "This is an older version of this page, built on %s UTC. ",
      "The newest version had a fault and is not shown.</div>\n"
    ),
    .older_note_id, format(day, "%Y-%m-%d %H:%M", tz = "UTC")
  )
  writeBin(c(raw[seq_len(end)], charToRaw(note), raw[-seq_len(end)]), path)
  TRUE
}

#' Put the last good copy of one page into a built site
#'
#' Nothing in `site_dir` changes unless the copy is complete, unchanged since it
#' was published, and passes the scan itself.
#'
#' @param site_dir Folder of the built site.
#' @param page Path of the page in the site.
#' @param live_url Address of the published site.
#' @param allow Allow-list, see `read_page_scan_allow()`.
#' @param ... Passed to `.fetch_files()`.
#' @return A list: `ok`, and either `built` (text, UTC) or `reason`.
#' @noRd
restore_page <- function(site_dir, page, live_url, allow, ...) {
  no <- function(...) list(ok = FALSE, reason = paste0(page, ": ", ...))
  tmp <- tempfile("good_copy_")
  dir.create(tmp)
  old <- options(timeout = 120) # seconds per file
  on.exit({
    options(old)
    unlink(tmp, recursive = TRUE)
  })

  versions <- file.path(tmp, .page_versions_name)
  .fetch_files(.page_versions_name, NA_character_, live_url, tmp, tries = 1L)
  text <- if (file.exists(versions)) paste(readLines(versions, warn = FALSE), collapse = "\n") else ""
  if (!nzchar(text) || !jsonlite::validate(text)) {
    return(no("the published site has no record of good pages"))
  }
  entry <- jsonlite::fromJSON(text, simplifyVector = FALSE)[[page]]
  files <- names(entry$files)
  inside <- files == page | startsWith(files, paste0(.page_own_dir(page), "/"))
  dated <- grepl("^\\d{4}-\\d{2}-\\d{2}T\\d{2}:\\d{2}:\\d{2}Z$", entry$built %||% "")
  if (!page %in% files || !dated || !all(inside) || any(grepl("..", files, fixed = TRUE))) {
    return(no("the published site has no record of a good copy"))
  }
  ok <- .fetch_files(files, entry$files, live_url, tmp, ...)
  if (!all(ok)) {
    return(no(sum(!ok), " of ", length(ok), " files of the published copy could not be fetched unchanged"))
  }

  rule <- page_scan_pages()
  rule <- rule[rule$page == page, ]
  copy <- file.path(tmp, page)
  # its period is older than the newest observation: that is known, and the note says it
  one <- .scan_page(copy, rule$content, FALSE, as.POSIXct(NA), rule$data_script)
  found <- one$found[!.is_allowed(page, one$found, allow), , drop = FALSE]
  if (any(found$rule %in% with(page_scan_rules(), rule[blocks])) || length(one$undecided) > 0L) {
    return(no("the published copy does not pass the scan either"))
  }
  if (!.add_older_note(copy, entry$built)) {
    return(no("the note about its age could not be put on the published copy"))
  }

  own <- file.path(site_dir, .page_own_dir(page))
  unlink(own, recursive = TRUE)
  to <- file.path(site_dir, files)
  for (d in unique(dirname(to))) dir.create(d, recursive = TRUE, showWarnings = FALSE)
  if (!all(file.copy(file.path(tmp, files), to, overwrite = TRUE))) {
    return(no("the published copy could not be put into the new site"))
  }
  list(ok = TRUE, built = entry$built)
}

#' Scan a site, and replace broken core pages by their last good copy
#'
#' @param site_dir,allow_path See [scan_pages()].
#' @param live_url Address of the published site; "" means: do not replace.
#' @param on_first Called with the first result before anything is fetched, so a
#'   run that is stopped during the download leaves the right answer behind.
#' @param now,... Time of this build; passed to `restore_page()`.
#' @return The result of [scan_pages()] for the site as it is now, with `older`
#'   (data frame `page`, `built`), `replaced` (the faults of the pages that were
#'   replaced) and `no_copy` (why a page could not be replaced). With an older
#'   page the status is `"fail"`.
#' @noRd
scan_and_keep_good <- function(site_dir, live_url = "",
                               allow_path = system.file("page_scan", "allow.tsv", package = "irishbuoys"),
                               on_first = function(res) NULL, now = Sys.time(), ...) {
  res <- scan_pages(site_dir, allow_path)
  older <- data.frame(page = character(), built = character())
  no_copy <- character()
  why <- res$findings[res$findings$blocks, , drop = FALSE]
  if (!res$deploy && nzchar(live_url)) {
    on_first(res)
    allow <- read_page_scan_allow(allow_path)
    for (page in unique(why$page)) {
      cli::cli_alert_info("{page} is broken; looking for its last good copy")
      one <- tryCatch(
        restore_page(site_dir, page, sub("/+$", "", live_url), allow, ...),
        error = function(e) list(ok = FALSE, reason = paste0(page, ": ", conditionMessage(e)))
      )
      if (one$ok) {
        older <- rbind(older, data.frame(page = page, built = one$built))
      } else {
        no_copy <- c(no_copy, one$reason)
      }
    }
    if (nrow(older) > 0L) res <- scan_pages(site_dir, allow_path)
  }
  if (res$deploy) {
    core <- with(page_scan_pages(), page[core])
    write_page_versions(site_dir, core, older, now)
  }
  if (nrow(older) > 0L) res$status <- "fail"
  res$older <- older
  res$replaced <- why[why$page %in% older$page, , drop = FALSE]
  res$no_copy <- no_copy
  res
}
