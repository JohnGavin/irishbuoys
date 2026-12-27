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
#' @param kept Earlier records, by page, that are written unchanged.
#' @return The path of the file, invisibly.
#' @noRd
write_page_versions <- function(site_dir, pages, older = NULL, now = Sys.time(), kept = NULL) {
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
  jsonlite::write_json(c(versions, kept), path, auto_unbox = TRUE, pretty = TRUE)
  invisible(path)
}

# Download one file before `deadline`; "" or why it failed
.fetch <- function(from, to, deadline) {
  left <- as.numeric(difftime(deadline, Sys.time(), units = "secs"))
  if (left <= 0) {
    return("no time left")
  }
  old <- options(timeout = as.integer(ceiling(min(left, 120)))) # seconds per file
  on.exit(options(old))
  why <- function(cond) .one_line(conditionMessage(cond), 1000L)
  tryCatch(
    {
      utils::download.file(from, to, mode = "wb", quiet = TRUE)
      ""
    },
    error = why, warning = why
  )
}

# Download `files` below `live_url` into `dir`; TRUE per file whose checksum fits.
# A file that does not fit is asked for again: right after a deploy the site can
# serve old and new files side by side for some minutes. Stops at `deadline`.
.fetch_files <- function(files, md5, live_url, dir, tries = 3L, wait = 20, deadline = Sys.time() + 300) {
  to <- file.path(dir, files)
  for (d in unique(dirname(to))) dir.create(d, recursive = TRUE, showWarnings = FALSE)
  from <- paste0(live_url, "/", vapply(files, utils::URLencode, ""))
  ok <- rep(FALSE, length(files))
  for (try in seq_len(tries)) {
    if (try > 1L) Sys.sleep(max(0, min(wait, as.numeric(difftime(deadline, Sys.time(), units = "secs")))))
    for (i in which(!ok)) {
      if (Sys.time() >= deadline) break
      # a failed download is seen in the checksum
      why <- .fetch(from[i], to[i], deadline)
      if (nzchar(why)) cli::cli_alert_warning("{files[i]}: {why}")
      ok[i] <- identical(unname(tools::md5sum(to[i])), md5[[i]])
    }
    if (all(ok) || Sys.time() >= deadline) break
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

# The records of good pages of the published site: a list `versions` by page, or
# `reason` when there is none or the site could not be read.
.live_versions <- function(live_url, deadline) {
  path <- tempfile("page_versions_")
  on.exit(unlink(path))
  why <- .fetch(paste0(live_url, "/", .page_versions_name), path, deadline)
  text <- if (file.exists(path)) paste(readLines(path, warn = FALSE), collapse = "\n") else ""
  if (nzchar(text) && jsonlite::validate(text)) {
    versions <- jsonlite::fromJSON(text, simplifyVector = FALSE)
    if (is.list(versions)) {
      return(list(versions = versions))
    }
  }
  # not there is an answer; anything else that went wrong is not
  if (nzchar(why) && !grepl("404 Not Found|No such file", why)) {
    return(list(reason = paste("the published site could not be read:", why)))
  }
  list(reason = "the published site has no record of good pages")
}

# The record of one page, or `reason` when it cannot be used
.good_record <- function(versions, page, now) {
  entry <- versions[[page, exact = TRUE]]
  files <- if (is.list(entry) && is.list(entry$files)) names(entry$files)
  inside <- files == page | startsWith(as.character(files), paste0(.page_own_dir(page), "/"))
  if (!page %in% files || !all(inside) || any(grepl("..", files, fixed = TRUE))) {
    return(list(reason = "the published site has no record of a good copy"))
  }
  # a real moment, not after this build
  built <- if (is.character(entry$built)) entry$built else ""
  day <- as.POSIXct(built, format = "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
  if (is.na(day) || !identical(.utc_stamp(day), built) || day > now) {
    return(list(reason = "the record of its good copy has no usable date"))
  }
  list(entry = entry)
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
#' @param now Time of this build.
#' @param deadline Time at which fetching stops.
#' @param ... Passed to `.fetch_files()`.
#' @return A list: `ok`, and either `built` (text, UTC) or `reason`.
#' @noRd
restore_page <- function(site_dir, page, live_url, allow, now, deadline, ...) {
  no <- function(...) list(ok = FALSE, reason = paste0(page, ": ", ...))
  tmp <- tempfile("good_copy_")
  dir.create(tmp)
  on.exit(unlink(tmp, recursive = TRUE))
  late <- "fetching the good copy took longer than the time allowed"

  live <- .live_versions(live_url, deadline)
  if (is.null(live$versions)) {
    return(no(if (Sys.time() >= deadline) late else live$reason))
  }
  record <- .good_record(live$versions, page, now)
  if (is.null(record$entry)) {
    return(no(record$reason))
  }
  entry <- record$entry
  files <- names(entry$files)
  ok <- .fetch_files(files, entry$files, live_url, tmp, deadline = deadline, ...)
  if (!all(ok)) {
    if (Sys.time() >= deadline) {
      return(no(late))
    }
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
#' @param budget Seconds that all fetching together may take. When they are over, a
#'   page that is still broken counts as a page without a good copy.
#' @param now,... Time of this build; passed to `restore_page()`.
#' @return The result of [scan_pages()] for the site as it is now, with `older`
#'   (data frame `page`, `built`), `replaced` (the faults of the pages that were
#'   replaced) and `no_copy` (why a page could not be replaced). With an older
#'   page the status is `"fail"`.
#' @noRd
scan_and_keep_good <- function(site_dir, live_url = "",
                               allow_path = system.file("page_scan", "allow.tsv", package = "irishbuoys"),
                               on_first = function(res) NULL, now = Sys.time(), budget = 300, ...) {
  force(now)
  live_url <- sub("/+$", "", live_url)
  res <- scan_pages(site_dir, allow_path)
  deadline <- Sys.time() + budget
  older <- data.frame(page = character(), built = character())
  no_copy <- character()
  why <- res$findings[res$findings$blocks, , drop = FALSE]
  if (!res$deploy && nzchar(live_url)) {
    on_first(res)
    allow <- read_page_scan_allow(allow_path)
    for (page in unique(why$page)) {
      cli::cli_alert_info("{page} is broken; looking for its last good copy")
      one <- tryCatch(
        restore_page(site_dir, page, live_url, allow, now, deadline, ...),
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
    # a page that could not be checked is not known to be good (an older copy was
    # checked when it was put in): its earlier record stays, if there is one
    unchecked <- setdiff(intersect(core, names(res$undecided)), older$page)
    kept <- NULL
    if (length(unchecked) > 0L && nzchar(live_url)) {
      if (nrow(older) == 0L) on_first(res)
      live <- .live_versions(live_url, deadline)
      records <- lapply(stats::setNames(unchecked, unchecked), function(page) {
        if (!is.null(live$versions)) .good_record(live$versions, page, now)$entry
      })
      kept <- Filter(Negate(is.null), records)
    }
    write_page_versions(site_dir, setdiff(core, unchecked), older, now, kept)
  }
  if (nrow(older) > 0L) res$status <- "fail"
  res$older <- older
  res$replaced <- why[why$page %in% older$page, , drop = FALSE]
  res$no_copy <- no_copy
  res
}
