# Finds figures typed into a page. A result must come from the pipeline; a
# number that is a definition, a setting or part of a name may stay, when the
# allow-list (typed-figure-allowlist.tsv) says so and why.

page_path <- function(page) testthat::test_path("..", "..", "vignettes", page)

read_typed_allowlist <- function() {
  utils::read.delim(
    testthat::test_path("typed-figure-allowlist.tsv"),
    quote = "", comment.char = "", stringsAsFactors = FALSE,
    colClasses = "character", encoding = "UTF-8"
  )
}

# The text a reader sees, one element per source line: prose outside code
# chunks, and the sentences inside string literals of code chunks (captions,
# labels, notes). Returns a data frame with `line` and `text`.
visible_text <- function(lines) {
  if (length(lines) > 1L && lines[1] == "---") {
    header_end <- which(lines == "---")[2]
    lines[seq_len(header_end)] <- ""
  }
  fence <- grepl("^\\s*```", lines)
  in_code <- cumsum(fence) %% 2 == 1 | fence
  # a chunk is run ("```{r"); any other fenced block is shown to the reader as
  # an example and holds no result
  opener <- ifelse(fence & cumsum(fence) %% 2 == 1, lines, NA)
  current <- opener[!is.na(opener)][pmax(cumsum(!is.na(opener)), 1L)]
  is_run <- in_code & grepl("\\{(r|shinylive-r)", current)

  prose <- lines
  prose[in_code] <- ""
  prose <- gsub("`[^`]*`", "", prose)               # inline code and code words
  prose <- gsub("\\]\\([^)]*\\)", "]", prose)       # link targets
  prose <- gsub("\\{[^}]*\\}", "", prose)           # attributes
  prose <- gsub("https?://[^ )>]*", "", prose)

  literals <- regmatches(lines, gregexpr("\"(\\\\.|[^\"\\\\])*\"|'(\\\\.|[^'\\\\])*'", lines, perl = TRUE))
  code <- vapply(seq_along(lines), function(i) {
    if (!is_run[i] || fence[i] || grepl("^\\s*#", lines[i])) return("")
    s <- gsub("^.|.$", "", literals[[i]])
    # sentences and labels only: a word of letters, a digit, and none of the
    # marks of CSS, colours, formats, URLs, ids or time zones
    s <- s[grepl("[0-9]", s) & grepl("[A-Za-z]{2,}", s) & grepl(" |~", s) &
             !grepl("https?://|rgba?\\(|[a-z-]+: ?[^ ]+;|^%|^#", s)]
    paste(s, collapse = " | ")
  }, character(1))

  out <- data.frame(line = seq_along(lines), text = trimws(paste(prose, code)))
  # not figures: station names, dates written as formats, CSS classes
  out$text <- gsub("\\b(M[1-6]|FS1)\\b", "", out$text)
  out[grepl("[0-9]", out$text), ]
}

# Lines of a page that still hold a digit after the allowed fragments are
# taken out. `used` says which allow-list rows were needed.
unexplained_figures <- function(lines, allowed) {
  shown <- visible_text(lines)
  used <- rep(FALSE, length(allowed))
  left <- shown$text
  # longest first, so that "2.0" does not break up "2.0 and 2.2"
  for (i in order(-nchar(allowed))) {
    hit <- grepl(allowed[i], left, fixed = TRUE)
    used[i] <- any(hit)
    left <- gsub(allowed[i], " ", left, fixed = TRUE)
  }
  bad <- grepl("[0-9]", left)
  list(
    figures = paste0(shown$line[bad], ": ", shown$text[bad], recycle0 = TRUE),
    used = used
  )
}
