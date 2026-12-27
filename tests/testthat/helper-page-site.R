# A small complete site for the tests of scan_pages() and of the older copies.

# A widget as htmlwidgets writes it: a place in the page, and its data in a script
widget_ids <- new.env()
widget_ids$n <- 0L
widget_place <- function(id) sprintf('<div id="%s" class="dygraphs html-widget html-fill-item"></div>', id)
widget_data <- function(id, json) {
  sprintf('<script type="application/json" data-for="%s">%s</script>', id, json)
}
widget <- function(x, json = NULL) {
  widget_ids$n <- widget_ids$n + 1L
  id <- paste0("w", widget_ids$n)
  json <- json %||% jsonlite::toJSON(list(x = x), auto_unbox = TRUE, null = "null", na = "null")
  paste0(widget_place(id), widget_data(id, json))
}
dt <- function(data = list(I(c("M2", "M3")), I(c(1.5, 2))), caption = "<caption>Heights</caption>") {
  widget(list(
    caption = caption, data = data,
    container = "<table><thead><tr><th>Station</th><th>Height</th></tr></thead></table>"
  ))
}
plotly <- function(y = 1:3, text = "Hs: 2 m", title = "Waves") {
  widget(list(
    data = list(list(x = I(seq_along(y)), y = I(y), text = I(text))),
    layout = list(title = list(text = title))
  ))
}
dygraph <- function(y = 1:3, title = "Hourly", last = "2026-12-20") {
  time <- paste0(c("2019-01-21", "2020-01-01", last), "T00:00:00.000Z")
  widget(list(attrs = list(title = title), data = list(I(time), I(y))))
}

page <- function(body = "", head = "", date = "2026-12-20") {
  c(
    "<!DOCTYPE html><html><head><title>T</title>", head, "</head><body>",
    paste0("<p>2019-01-21 to ", date, "</p>"), body, "</body></html>"
  )
}

# A small complete site; `change` replaces pages by name (NULL removes one)
site <- function(change = list(), newest = "2026-12-20T12:00:00", env = parent.frame()) {
  dir <- withr::local_tempdir(.local_envir = env)
  dir.create(file.path(dir, "articles"))
  dir.create(file.path(dir, "api", "v1"), recursive = TRUE)
  listed <- page_scan_pages()
  pages <- listed$page
  content <- stats::setNames(rep(list(page(c(dt(), plotly(), dygraph()))), length(pages)), pages)
  for (i in which(nzchar(listed$data_script))) {
    data <- sprintf('<script type="application/json" id="%s">{"a":1}</script>', listed$data_script[i])
    content[[pages[i]]] <- page(c(dt(), data))
  }
  content[names(change)] <- change
  for (name in names(content)) {
    if (!is.null(content[[name]])) writeLines(content[[name]], file.path(dir, name))
  }
  if (!is.null(newest)) {
    jsonlite::write_json(
      list(data = list(observations = data.frame(time = newest))),
      file.path(dir, "api", "v1", "latest.json"), auto_unbox = TRUE
    )
  }
  dir
}
no_allow <- function(env = parent.frame()) {
  f <- withr::local_tempfile(fileext = ".tsv", .local_envir = env)
  writeLines("page\trule\twhere\ttext\treason", f)
  f
}
core <- "articles/wave_analysis.html"
other <- "articles/telemetry.html"
scan_with <- function(..., at = core) {
  scan_pages(site(stats::setNames(list(page(...)), at)), no_allow())
}
