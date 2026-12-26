# Scan of the rendered pages, run before they are deployed.
#
# The scan reads what a visitor can see: the text of the page, and the tables
# and charts, whose content is not in the page text but in JSON (a text format
# for data) that a script draws in the browser ("htmlwidgets").
#
# Three outcomes, never mixed: "pass", "fail" (at least one fault) and
# "undecided" (something could not be checked, and nothing else is wrong).
# Apart from the outcome, `deploy` says whether the site may be published; see
# page_scan_rules() for which fault stops it, and why.

# ---- what is scanned ----

#' Pages the site must have
#'
#' `core` pages carry the buoy data to visitors. Only a fault on a core page can
#' stop a deploy. `content` pages must hold at least one chart or table with
#' data. `dated` pages state the period of the data ("2019-01-21 to 2026-12-26").
#' Other pages found in `articles/` are scanned too, as non-core pages.
#'
#' @return A data frame with `page`, `core`, `content` and `dated`.
#' @noRd
page_scan_pages <- function() {
  data.frame(
    page = c(
      "index.html", "articles/dashboard_static.html", "articles/wave_analysis.html",
      "articles/telemetry.html", "articles/api-usage.html",
      "articles/validation_analysis_data.html", "articles/validation_rogue_events.html"
    ),
    core = c(TRUE, TRUE, TRUE, FALSE, FALSE, FALSE, FALSE),
    content = c(FALSE, TRUE, TRUE, TRUE, TRUE, FALSE, FALSE),
    dated = c(FALSE, TRUE, TRUE, TRUE, TRUE, FALSE, FALSE)
  )
}

#' Rules of the page scan
#'
#' A fault of a rule with `blocks = TRUE` stops the deploy when it is on a core
#' page: the page is broken, and the published one is better. Every other fault
#' is published and reported in an issue, because holding back the whole site
#' for it would also hold back new data.
#'
#' @return A data frame with `rule`, `blocks` and `meaning`.
#' @noRd
page_scan_rules <- function() {
  rules <- list(
    list("missing_page", TRUE, "the page is missing, empty or cut off"),
    list("error_text", TRUE, "the page shows an error, or a note that a result was not built"),
    list("no_content", TRUE, "the page has no chart and no table with data"),
    list("missing_script", TRUE, "a script the page needs is missing, so charts or tables stay blank"),
    list("degraded_text", FALSE, "the page says that an outside source could not be read"),
    list("missing_value", FALSE, "NA, NaN, NULL, Inf or N/A stands where a value belongs"),
    list("empty_content", FALSE, "a table, a table column or a chart has no data"),
    list("raw_output", FALSE, "raw R output is shown"),
    list("data_date", FALSE, "the period on the page does not fit the newest observation"),
    list("caption_colour", FALSE, "a table caption has a fixed colour, so it can vanish on the page background"),
    list("missing_file", FALSE, "an image, frame or style file is missing")
  )
  data.frame(
    rule = vapply(rules, `[[`, "", 1L),
    blocks = vapply(rules, `[[`, NA, 2L),
    meaning = vapply(rules, `[[`, "", 3L)
  )
}

# Text that only a fault can put on a page.
.page_error_patterns <- c(
  "has not been built", "not found in targets", "Data Not Available",
  "\\bnot built\\b", "not yet (computed|available)",
  "Run (`?targets::)?tar_make\\(\\)", "GitHub API error", "Invalid GitHub PAT",
  "(?m)^\\s*Error( in\\b|:)", "Error in [^\\n]*\\([^\\n]*\\)\\s*:",
  "object '[^']+' not found", "could not find function", "Execution halted",
  "(?m)^\\s*(\\w+ ){0,4}(data|grid|analysis|levels|parameters|model|example) not available\\b"
)

# The sentence of a page that had to do without an outside source.
.page_degraded_patterns <- "could not be (fetched|read) when this page was built"

.missing_token <- "(?:NaN|NA|NULL|N/A|-?Inf)"
.page_missing_patterns <- c(
  # the whole cell or line
  paste0("(?m)^\\s*(?:", .missing_token, "|undefined|character\\(0\\))\\s*%?\\s*$"),
  # with a unit
  paste0(
    "(?<![\\w./-])", .missing_token,
    "\\s?(?:%|(?:seconds?|secs?|min(?:utes)?|hours?|days?|years?|s|h|m|km|kn|knots|hPa|",
    "[KMG]B|records?|observations?|events?|waves?)\\b)"
  ),
  # after a label, or in a period
  "(?::|=|\\bto)\\s*(?:NaN|NA|N/A|-?Inf)(?![\\w./-])",
  "(?<![\\w./-])(?:NaN|NA|N/A|-?Inf) to\\b"
)

.page_raw_patterns <- c("(?m)^\\s*#>", "(?m)^\\s*(##\\s*)?\\[1\\]\\s")

.iso_date <- "\\d{4}-\\d{2}-\\d{2}"

# ---- small helpers ----

.page_finding <- function(rule = character(), where = character(), text = character()) {
  data.frame(rule = rule, where = where, text = text)
}

# TRUE per element when any of the (Perl) patterns matches
.match_any <- function(x, patterns) {
  Reduce(`|`, lapply(patterns, grepl, x = x, perl = TRUE), logical(length(x)))
}

# Text a visitor sees of a piece of HTML held in JSON
.strip_html <- function(x) {
  x <- gsub("<br\\s*/?>|</(p|div|tr|td|th|li)>", "\n", x, perl = TRUE)
  x <- gsub("<[^>]*>", "", x, perl = TRUE)
  for (e in list(c("&lt;", "<"), c("&gt;", ">"), c("&quot;", "\""), c("&#39;", "'"),
                 c("&nbsp;", " "), c("&amp;", "&"))) {
    x <- gsub(e[1], e[2], x, fixed = TRUE)
  }
  x
}

.one_line <- function(x, width = 160L) {
  x <- trimws(gsub("\\s+", " ", x))
  ifelse(nchar(x) > width, paste0(substr(x, 1L, width - 3L), "..."), x)
}

# Faults in a set of texts
.scan_texts <- function(text, where) {
  where <- rep_len(where, length(text))
  sets <- list(
    error_text = .page_error_patterns, degraded_text = .page_degraded_patterns,
    missing_value = .page_missing_patterns, raw_output = .page_raw_patterns
  )
  do.call(rbind, lapply(names(sets), function(rule) {
    hit <- .match_any(text, sets[[rule]])
    .page_finding(rep(rule, sum(hit)), where[hit], text[hit])
  }))
}

# ---- reading a page ----

# Splits a page into its scripts and the rest. Done on the raw text because the
# data pages are about 40 MB, nearly all of it JSON inside script elements,
# which an HTML parser refuses or reads very slowly.
.split_scripts <- function(html) {
  from <- as.integer(gregexpr("<script\\b", html, perl = TRUE, useBytes = TRUE)[[1]])
  to <- as.integer(gregexpr("</script>", html, fixed = TRUE, useBytes = TRUE)[[1]])
  raw <- charToRaw(html)
  take <- function(a, b) {
    out <- if (b < a) "" else rawToChar(raw[a:b])
    Encoding(out) <- "UTF-8"
    out
  }
  markup <- attrs <- body <- character()
  pos <- 1L
  for (start in from[from > 0L]) {
    if (start < pos) next # inside the script before
    end <- to[to > start][1]
    if (is.na(end)) break
    markup <- c(markup, take(pos, start - 1L))
    whole <- take(start, end - 1L)
    gt <- regexpr(">", whole, fixed = TRUE)
    attrs <- c(attrs, substr(whole, 8L, gt - 1L))
    # not substring(): it stops after a million characters, and charts are longer
    body <- c(body, substr(whole, gt + 1L, nchar(whole)))
    pos <- end + 9L
  }
  markup <- c(markup, take(pos, length(raw)))
  list(markup = paste(markup, collapse = ""), scripts = data.frame(attrs = attrs, body = body))
}

.block_tags <- c(
  "p", "li", "td", "th", "caption", "figcaption", "pre", "div", "section", "h1", "h2", "h3",
  "h4", "h5", "h6", "dt", "dd", "blockquote", "button", "summary", "option", "title", "body"
)

# Visible text of the page, one row per block of text (paragraph, cell, ...).
# `where` is the table row for a cell, else "page text". Listings of source code
# are left out: an example may well contain NA or "#>".
.page_text <- function(doc) {
  unseen <- paste0(
    "//*[self::pre or self::code][contains(concat(' ', normalize-space(@class), ' '), ' sourceCode ')]",
    " | //style | //script | //noscript | //template"
  )
  xml2::xml_remove(xml2::xml_find_all(doc, unseen))
  nodes <- xml2::xml_find_all(doc, "//text()")
  if (length(nodes) == 0L) {
    return(data.frame(text = character(), where = character()))
  }
  block <- paste0("ancestor::*[", paste0("self::", .block_tags, collapse = " or "), "][1]")
  home <- xml2::xml_path(xml2::xml_find_first(nodes, block))
  home[is.na(home)] <- "" # line breaks between the head and the body
  run <- cumsum(c(TRUE, home[-1] != home[-length(home)]))
  text <- unname(vapply(split(xml2::xml_text(nodes), run), paste, "", collapse = ""))
  row <- .one_line(xml2::xml_text(xml2::xml_find_first(nodes[!duplicated(run)], "ancestor::tr[1]")), 60L)
  out <- data.frame(text = text, where = ifelse(is.na(row), "page text", paste("table row:", row)))
  out[nzchar(trimws(text)), , drop = FALSE]
}

# ---- tables and charts ----

.is_blank_vector <- function(x) {
  length(x) == 0L || all(vapply(x, function(v) length(v) == 0L || all(is.na(v)), NA))
}

# Kind, name, texts and emptiness of one widget
.read_widget <- function(json, index) {
  # jsonlite can read the text "NA" as a missing value; the visitor sees the letters
  json <- gsub("\"NA\"", "\" NA\"", json, fixed = TRUE)
  x <- jsonlite::fromJSON(json, simplifyDataFrame = FALSE, simplifyMatrix = FALSE)$x
  strings <- function(v) {
    unique(as.character(unlist(
      rapply(as.list(v), as.character, classes = "character", how = "unlist"),
      use.names = FALSE
    )))
  }

  if (!is.null(x$container)) { # DT table
    caption <- .one_line(.strip_html(paste(x$caption, collapse = " ")), 80L)
    cols <- as.list(x$data)
    empty <- length(cols) == 0L || all(lengths(cols) == 0L)
    blank <- if (empty) integer() else which(vapply(cols, .is_blank_vector, NA))
    head <- regmatches(x$container, gregexpr("(?s)<th[^>]*>.*?</th>", x$container, perl = TRUE))[[1]]
    head <- .one_line(.strip_html(head))
    return(list(
      kind = "table", where = paste0("table '", if (nzchar(caption)) caption else index, "'"),
      text = .strip_html(c(x$caption, strings(cols))), caption = paste(x$caption, collapse = " "),
      empty = empty,
      blank = ifelse(blank <= length(head), head[blank], paste("number", blank))
    ))
  }
  out <- function(kind, title, text, empty) {
    title <- .one_line(.strip_html(paste(title, collapse = " ")), 80L)
    list(
      kind = kind, where = paste0(kind, " ", index, if (nzchar(title)) paste0(" '", title, "'")),
      text = .strip_html(text), caption = "", empty = empty, blank = character()
    )
  }
  if (!is.null(x$layout) && "data" %in% names(x)) { # plotly
    title <- if (is.list(x$layout$title)) x$layout$title$text else x$layout$title
    drawn <- vapply(x$data, function(t) {
      series <- t[intersect(names(t), c("x", "y", "z", "lat", "lon", "values"))]
      any(!vapply(series, .is_blank_vector, NA))
    }, NA)
    text <- strings(c(
      lapply(x$data, function(t) t[intersect(names(t), c("text", "hovertext", "name"))]),
      list(x$layout[intersect(names(x$layout), c("title", "annotations"))])
    ))
    return(out("chart", title, text, !any(drawn)))
  }
  if (!is.null(x$attrs) && "data" %in% names(x)) { # dygraph: the first series is time
    series <- x$data[-1]
    return(out(
      "chart", x$attrs$title, strings(x$attrs[c("title", "labels")]),
      length(series) == 0L || all(vapply(series, .is_blank_vector, NA))
    ))
  }
  out("widget", "", strings(x), FALSE)
}

.scan_widgets <- function(scripts) {
  is_widget <- grepl("application/json", scripts$attrs, fixed = TRUE) &
    grepl("data-for", scripts$attrs, fixed = TRUE)
  json <- scripts$body[is_widget]
  found <- .page_finding()
  undecided <- character()
  filled <- 0L
  for (i in seq_along(json)) {
    w <- tryCatch(.read_widget(json[[i]], i), error = function(e) conditionMessage(e))
    if (is.character(w)) {
      undecided <- c(undecided, sprintf("chart or table %d cannot be read: %s", i, .one_line(w)))
      next
    }
    found <- rbind(found, .scan_texts(w$text, w$where))
    if (w$empty) found <- rbind(found, .page_finding("empty_content", w$where, "no data"))
    if (length(w$blank) > 0L) {
      cols <- paste0("empty column: ", paste(w$blank, collapse = ", "))
      found <- rbind(found, .page_finding("empty_content", w$where, cols))
    }
    if (.fixed_caption_colour(w$caption)) {
      found <- rbind(found, .page_finding("caption_colour", w$where, "fixed colour in the caption"))
    }
    if (w$kind != "widget" && !w$empty) filled <- filled + 1L
  }
  list(found = found, undecided = undecided, filled = filled)
}

# ---- captions ----

# A colour that does not follow the page: anything but inherit or a variable
.fixed_colour <- function(style) {
  grepl(
    "(?<![\\w-])color\\s*:\\s*(?!\\s|inherit|currentcolor|var\\()", style,
    perl = TRUE, ignore.case = TRUE
  )
}

.fixed_caption_colour <- function(html) {
  tags <- regmatches(html, gregexpr("<caption\\b[^>]*>", html, perl = TRUE))[[1]]
  any(.fixed_colour(tags))
}

# Selectors of style rules that give every table caption one fixed colour. A
# rule for one theme only (for example `body.dark-mode caption`) is fine: it
# sets the colour together with the background.
caption_colour_rules <- function(css) {
  css <- gsub("(?s)/\\*.*?\\*/", " ", paste(css, collapse = "\n"), perl = TRUE)
  rules <- regmatches(css, gregexpr("[^{}]+\\{[^{}]*\\}", css, perl = TRUE))[[1]]
  selector <- trimws(sub("(?s)\\{.*$", "", rules, perl = TRUE))
  body <- sub("(?s)^[^{]*\\{", "", rules, perl = TRUE)
  for_caption <- vapply(strsplit(selector, ",", fixed = TRUE), function(s) {
    any(grepl("(^|[\\s>+~])caption\\s*$", s, perl = TRUE) & !grepl("dark|light|theme", s))
  }, NA)
  .one_line(selector[for_caption & .fixed_colour(body)])
}

# ---- files the page needs ----

.missing_files <- function(doc, scripts, dir) {
  attr_of <- function(xpath) xml2::xml_text(xml2::xml_find_all(doc, xpath))
  script <- regmatches(scripts$attrs, regexpr("(?<=src=\")[^\"]+", scripts$attrs, perl = TRUE))
  other <- c(attr_of("//img/@src"), attr_of("//iframe/@src"), attr_of("//link[@rel='stylesheet']/@href"))
  gone <- function(ref) {
    ref <- unique(ref[!grepl("^([a-z][a-z0-9+.-]*:|//|#|/)", ref, ignore.case = TRUE) & nzchar(ref)])
    path <- vapply(sub("[?#].*$", "", ref), utils::URLdecode, "", USE.NAMES = FALSE)
    size <- file.size(file.path(rep_len(dir, length(path)), path))
    ref[is.na(size) | size == 0]
  }
  s <- gone(script)
  o <- gone(other)
  rbind(
    .page_finding(rep("missing_script", length(s)), rep("page files", length(s)), s),
    .page_finding(rep("missing_file", length(o)), rep("page files", length(o)), o)
  )
}

# ---- the period a page states ----

.scan_data_date <- function(text, newest) {
  # at the start of a line, so the range of an event list in a sentence is not taken for it
  pattern <- paste0("(?im)^\\s*(?:data coverage:\\s*|date range:\\s*)?", .iso_date, " to ", .iso_date)
  said <- unlist(regmatches(text, gregexpr(pattern, text, perl = TRUE)))
  to <- as.Date(sub("^.* to ", "", gsub("\\s+", " ", said)))
  if (length(to) == 0L) {
    return(list(undecided = "no period (\"date to date\") was found on the page"))
  }
  if (is.na(newest)) {
    return(list(undecided = "the period could not be compared: api/v1/latest.json gives no newest observation"))
  }
  off <- unique(to[abs(as.numeric(to - as.Date(newest))) > 1])
  list(found = .page_finding(
    rep("data_date", length(off)), rep("page text", length(off)),
    sprintf("the page says data to %s, the newest observation is of %s", off, as.Date(newest))
  ))
}

# Newest observation the site publishes, NA when it cannot be read. The pipeline
# has already compared this file with the database (check_api_outputs()).
.site_newest <- function(site_dir) {
  none <- as.POSIXct(NA, tz = "UTC")
  path <- file.path(site_dir, "api", "v1", "latest.json")
  text <- if (file.exists(path)) paste(readLines(path, warn = FALSE), collapse = "\n") else ""
  if (!nzchar(text) || !isTRUE(jsonlite::validate(text))) {
    return(none)
  }
  obs <- jsonlite::fromJSON(text)$data$observations
  time <- if (is.data.frame(obs) && !is.null(obs$time)) .parse_api_time(obs$time) else none
  if (all(is.na(time))) none else max(time, na.rm = TRUE)
}

# ---- one page ----

# Faults (`found`) and open questions (`undecided`) of one page
.scan_page <- function(path, content, dated, newest) {
  size <- if (file.exists(path)) file.size(path) else 0
  if (size == 0) {
    return(list(found = .page_finding("missing_page", "page", "the file is missing or empty")))
  }
  html <- readChar(path, size, useBytes = TRUE)
  Encoding(html) <- "UTF-8"
  if (!validUTF8(html)) html <- iconv(html, "UTF-8", "UTF-8", sub = "?")
  if (!grepl("</html>\\s*$", html, useBytes = TRUE)) {
    return(list(found = .page_finding("missing_page", "page", "the file is cut off: no closing </html>")))
  }

  parts <- .split_scripts(html)
  doc <- xml2::read_html(parts$markup, options = c("RECOVER", "NOERROR", "NOWARNING", "HUGE"))
  # read the styles and files first: .page_text() takes them out of `doc`
  colour <- caption_colour_rules(xml2::xml_text(xml2::xml_find_all(doc, "//style")))
  in_caption <- .fixed_colour(paste0("<caption ", xml2::xml_text(xml2::xml_find_all(doc, "//caption/@style"))))
  files <- .missing_files(doc, parts$scripts, dirname(path))
  bare <- sum(vapply(xml2::xml_find_all(doc, "//table"), function(t) {
    length(xml2::xml_find_all(t, ".//td[normalize-space()]")) == 0L
  }, NA))
  text <- .page_text(doc)
  widgets <- .scan_widgets(parts$scripts)

  found <- rbind(
    files, .scan_texts(text$text, text$where), widgets$found,
    .page_finding(rep("empty_content", bare), rep("page", bare), rep("a table has no cells", bare)),
    .page_finding(rep("caption_colour", length(colour)), rep("page style", length(colour)), colour),
    if (any(in_caption)) .page_finding("caption_colour", "page", "fixed colour in a caption"),
    if (content && widgets$filled == 0L) .page_finding("no_content", "page", "no chart or table with data")
  )
  undecided <- widgets$undecided
  if (dated) {
    date <- .scan_data_date(text$text, newest)
    found <- rbind(found, date$found)
    undecided <- c(undecided, date$undecided)
  }
  list(found = found, undecided = undecided)
}

# ---- the allow-list ----

#' Read the allow-list of the page scan
#'
#' One row per text that looks like a fault and is not one. `page` and `rule`
#' must match exactly, `where` and `text` are pieces of text ("*" is any). A row
#' without a reason, or that would excuse a whole page or rule, is refused.
#'
#' @param path Tab-separated file with `page`, `rule`, `where`, `text`, `reason`.
#' @return A data frame with these columns.
#' @noRd
read_page_scan_allow <- function(path) {
  want <- c("page", "rule", "where", "text", "reason")
  allow <- utils::read.delim(
    path, colClasses = "character", quote = "", comment.char = "#", na.strings = character()
  )
  if (!identical(names(allow), want)) {
    cli::cli_abort("{.file {path}} must have the columns {.field {want}}.")
  }
  bad <- which(
    nchar(trimws(allow$reason)) < 15L | allow$page == "*" | !allow$rule %in% page_scan_rules()$rule |
      !nzchar(allow$where) | !nzchar(allow$text) | (allow$where == "*" & allow$text == "*")
  )
  if (length(bad) > 0L) {
    cli::cli_abort(c(
      "Not usable in {.file {path}}: row {bad}.",
      "i" = "Each row names one page and one rule, says where or which text, and gives a reason."
    ))
  }
  allow
}

.is_allowed <- function(page, found, allow) {
  fits <- function(piece, x) piece == "*" | grepl(piece, x, fixed = TRUE)
  out <- logical(nrow(found))
  for (i in which(allow$page == page)) {
    out <- out | (found$rule == allow$rule[i] & fits(allow$where[i], found$where) &
                    fits(allow$text[i], found$text))
  }
  out
}

# ---- the scan ----

#' Scan the rendered pages before they are deployed
#'
#' @description
#' Reads the built pages as a visitor sees them, including the text and data
#' inside interactive tables and charts, and looks for error messages, results
#' that were not built, missing values, empty tables and charts, missing pages
#' and files, captions with a fixed colour, and a stated data period that does
#' not fit the newest observation in `api/v1/latest.json`.
#'
#' The outcome (`status`) is one of
#' * `"pass"`: no fault;
#' * `"fail"`: at least one fault;
#' * `"undecided"`: no fault, but something could not be checked.
#'
#' `deploy` is a separate answer. It is `FALSE` only when a page that carries the
#' buoy data (the landing page, the dashboard, the wave analysis) is missing,
#' shows an error, or has no data to show: such a page must not replace a
#' working one. Any other fault, and an undecided scan, is published and
#' reported, because holding the site back would also hold back new data.
#'
#' What it cannot see: a picture that is drawn but wrong or blank, faults that
#' only appear when a script runs in the browser, and colours set in style files
#' outside the page.
#'
#' @param site_dir Folder of the built site (it holds `index.html`).
#' @param allow_path Allow-list, see the file for its columns.
#'
#' @return A list with `status`, `deploy`, `findings` (a data frame with `page`,
#'   `rule`, `where`, `text`, `n` and `blocks`), `undecided` (texts) and `pages`
#'   (the pages scanned).
#' @export
#' @examples
#' \dontrun{
#' scan_pages("docs")
#' }
scan_pages <- function(site_dir = "docs",
                       allow_path = system.file("page_scan", "allow.tsv", package = "irishbuoys")) {
  rlang::check_installed("xml2", "to read the rendered pages.")
  if (!dir.exists(site_dir)) {
    cli::cli_abort("The site folder {.path {site_dir}} does not exist.")
  }
  allow <- read_page_scan_allow(allow_path)
  pages <- page_scan_pages()
  extra <- setdiff(
    file.path("articles", list.files(file.path(site_dir, "articles"), "\\.html$")), pages$page
  )
  if (length(extra) > 0L) {
    pages <- rbind(pages, data.frame(page = extra, core = FALSE, content = FALSE, dated = FALSE))
  }
  newest <- .site_newest(site_dir)
  stops <- with(page_scan_rules(), rule[blocks])

  findings <- cbind(.page_finding(), data.frame(n = integer(), page = character(), blocks = logical()))
  undecided <- character()
  for (i in seq_len(nrow(pages))) {
    page <- pages$page[i]
    one <- tryCatch(
      .scan_page(file.path(site_dir, page), pages$content[i], pages$dated[i], newest),
      error = function(e) {
        list(
          found = .page_finding(),
          undecided = paste("the scan of this page stopped:", .one_line(conditionMessage(e)))
        )
      }
    )
    if (length(one$undecided) > 0L) undecided <- c(undecided, paste0(page, ": ", one$undecided))
    f <- one$found[!.is_allowed(page, one$found, allow), , drop = FALSE]
    if (nrow(f) == 0L) next
    # One line per rule and place, with an example and a count. A page text is a
    # place of its own; the captions of one page are one line together.
    place <- ifelse(f$rule == "caption_colour", "", f$where)
    key <- paste(f$rule, place, ifelse(f$where %in% c("page text", "page"), f$text, ""))
    f$n <- as.integer(table(key)[key])
    f <- f[!duplicated(key), , drop = FALSE]
    f$page <- page
    f$blocks <- pages$core[i] & f$rule %in% stops
    findings <- rbind(findings, f)
  }
  findings$text <- .one_line(findings$text)
  worst_first <- order(!findings$blocks, match(findings$rule, page_scan_rules()$rule))
  findings <- findings[worst_first, c("page", "rule", "where", "text", "n", "blocks")]
  rownames(findings) <- NULL
  list(
    status = if (nrow(findings) > 0L) "fail" else if (length(undecided) > 0L) "undecided" else "pass",
    deploy = !any(findings$blocks), findings = findings, undecided = undecided, pages = pages$page
  )
}

#' Words for the result of a page scan
#'
#' @param res Result of [scan_pages()].
#' @param max_lines Most faults to list; the rest are counted.
#' @return Character vector, one line each. Backticks are replaced, so a page
#'   text cannot end the code block it is put in.
#' @noRd
page_scan_lines <- function(res, max_lines = 40L) {
  f <- res$findings
  rules <- page_scan_rules()
  lines <- if (nrow(f) > 0L) {
    sprintf(
      "%s | %s | %s | %s%s | %s",
      ifelse(f$blocks, "STOPS THE DEPLOY", "report only"), f$page,
      rules$meaning[match(f$rule, rules$rule)], f$where,
      ifelse(f$n > 1L, sprintf(" (%d times)", f$n), ""), f$text
    )
  }
  lines <- c(lines, if (length(res$undecided) > 0L) paste("NOT CHECKED |", res$undecided))
  if (length(lines) > max_lines) {
    lines <- c(lines[seq_len(max_lines)], sprintf("... and %d more", length(lines) - max_lines))
  }
  gsub("`", "'", lines, fixed = TRUE)
}
