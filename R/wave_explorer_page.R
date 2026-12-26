# Markup of the page "Explore the waves" (vignettes/explore_waves.qmd). The
# numbers come from wave_explorer_data(); the behaviour from inst/explorer/.

.wave_explorer_files <- c("model.js", "explorer.js", "explorer.css")

wave_explorer_file <- function(name) {
  system.file("explorer", name, package = "irishbuoys")
}

#' Build the Parts of the Page
#'
#' @param data Output of `wave_explorer_data()`.
#' @param files Named paths of the script and style files.
#' @return Named list of htmltools tags: `calculator`, `limits`, `buoys`, `check` and
#'   `scripts` (styles, data and scripts; it goes last).
#' @noRd
wave_explorer_page <- function(data, files = vapply(.wave_explorer_files, wave_explorer_file, "")) {
  rlang::check_installed(c("htmltools", "dygraphs", "maps"), reason = "to build the page.")
  names(files) <- basename(files)
  gone <- setdiff(.wave_explorer_files, names(files)[file.exists(files)])
  if (length(gone) > 0L) {
    cli::cli_abort(c("x" = "File{?s} of the page not found: {.file {gone}}."))
  }
  text <- function(name) paste(readLines(files[[name]], warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  h <- htmltools::tags
  # "</" would end the script element inside the data
  json <- gsub("</", "<\\/", jsonlite::toJSON(data, auto_unbox = TRUE, na = "null", digits = NA), fixed = TRUE)
  # htmltools puts a line break after every tag, which shows as a space between a
  # link and the full stop after it; the texts themselves hold no line breaks
  flat <- function(tag) {
    htmltools::HTML(gsub("\n", "", htmltools::doRenderTags(tag, indent = FALSE), fixed = TRUE))
  }
  list(
    calculator = flat(.page_calculator(data)),
    limits = flat(.page_limits(data)),
    buoys = flat(.page_buoys(data)),
    check = flat(.page_check(data)),
    scripts = htmltools::tagList(
      htmltools::htmlDependency(
        "dygraphs", "1.1.1", src = "htmlwidgets/lib/dygraphs",
        package = "dygraphs", script = "dygraph-combined.js", all_files = FALSE
      ),
      h$style(htmltools::HTML(paste0(.page_colours(), "\n", text("explorer.css")))),
      h$script(id = "wx-data", type = "application/json", htmltools::HTML(json)),
      h$script(id = "wx-model", htmltools::HTML(text("model.js"))),
      h$script(id = "wx-app", htmltools::HTML(text("explorer.js")))
    )
  )
}

# Colours of both modes as CSS variables, all from the palette home. The light
# mode takes the darker half of the palette: thin lines need contrast 3 to 1.
.page_colours <- function(palette = ib_palette("okabe_ito")) {
  s <- palette$semantic
  block <- function(selector, x) {
    paste0(selector, " {", paste0("--wx-", names(x), ": ", x, collapse = "; "), "}")
  }
  light <- c(
    one = s$ref_wave, two = s$threshold, ink = s$ink, paper = s$text_strong, muted = s$neutral,
    line = ib_alpha(s$neutral, 0.45), land = ib_alpha(s$neutral, 0.3), gap = ib_alpha(s$neutral, 0.2)
  )
  dark <- c(
    one = s$primary, two = s$secondary, ink = s$text_strong, paper = s$dark_bg, muted = s$dark_text,
    line = ib_alpha(s$dark_text, 0.4), land = ib_alpha(s$dark_text, 0.35), gap = ib_alpha(s$dark_text, 0.25)
  )
  paste(block(":root", light), block("body.dark-mode", dark), sep = "\n")
}

.page_time <- function(t) {
  paste0(.long_date(t), ", ", format(t, "%H:%M", tz = "UTC"), " UTC")
}

.page_slider <- function(id, label, hint, min, max, step, value) {
  h <- htmltools::tags
  h$div(
    class = "wx-slider",
    h$label(`for` = id, label), h$output(id = paste0(id, "-out"), `for` = id),
    h$input(
      type = "range", id = id, min = min, max = max, step = step, value = value,
      `aria-describedby` = paste0(id, "-hint")
    ),
    h$p(class = "wx-hint", id = paste0(id, "-hint"), hint)
  )
}

.page_figure <- function(id, alt, caption, class = NULL) {
  h <- htmltools::tags
  h$figure(
    h$div(id = id, class = class, role = "img", `aria-label` = alt),
    h$figcaption(caption)
  )
}

# Quarto rebuilds the HTML tables of a page and drops the ids of their captions,
# which the script writes to; the attribute tells it to leave the table alone.
.page_table <- function(...) {
  h <- htmltools::tags
  h$div(class = "wx-scroll", h$table(
    class = "wx-table", `data-quarto-disable-processing` = "true", ...
  ))
}

# ---- 1. the calculator -------------------------------------------------------

.page_minutes <- function(seconds) paste(seconds / 60, "minutes")
.page_percent <- function(pct) ifelse(is.na(pct), "not known", sprintf("%.0f%%", pct))
.page_link <- function(href, text) htmltools::tags$a(href = href, text)

# Stands directly under the result: what it must not be used for, and which way
# the buoys differ from it. The second part is said only when the data show it.
.page_safety <- function(data) {
  h <- htmltools::tags
  newer <- data$check[data$check$station_id == "All" & data$check$record_type == "newer", ]
  expected <- 100 * (1 - data$settings$coverage) / 2
  higher <- nrow(newer) == 1L && isTRUE(newer$above_pct > expected)
  h$p(
    class = "wx-safety",
    h$strong("Not for safety decisions."), " For warnings use ",
    .page_link("https://www.met.ie/warnings", "Met \u00c9ireann"), ".",
    if (higher) {
      paste0(
        " Real waves can be higher than this: in the newer type of buoy record the highest wave was above ",
        "the calculator's middle range in ", .page_percent(newer$above_pct), " of the hours (",
        .page_percent(expected), " expected)."
      )
    }
  )
}

.page_calculator <- function(data) {
  h <- htmltools::tags
  s <- data$sliders
  slider <- function(id, label, hint, x) .page_slider(id, label, hint, x$min, x$max, x$step, x$value)
  h$div(
    class = "wx",
    h$div(
      class = "wx-sliders",
      slider("wx-hs", "Significant wave height, Hs",
             "The average height of the highest third of the waves.", s$hs),
      slider("wx-tz", "Mean wave period",
             "The average time from one wave to the next.", s$tz),
      .page_slider("wx-dur", "Time spent in that sea",
                   paste0("The shortest choice, ", .page_minutes(data$model$record_s),
                          ", is the assumed length of one buoy record."),
                   0, length(data$durations_s) - 1L, 1, data$default_duration),
      slider("wx-h", "A height you choose",
             "How likely is at least one wave higher than this?", s$height)
    ),
    h$p(id = "wx-sentence", class = "wx-sentence", `aria-live` = "polite"),
    .page_safety(data),
    h$p(id = "wx-sea-note", class = "wx-hint"),
    .page_figure(
      "wx-curve", "Curve of the chance that at least one wave is higher than a given height. It is drawn by the page's script.",
      paste0(
        "The chance that at least one wave is higher than each height, for the sea set above. ",
        "The curve starts at 100%, because some wave is always higher than a low mark, and falls ",
        "towards 0% as the mark goes up."
      ),
      class = "wx-curve"
    ),
    .page_table(
      h$caption(paste0(
        "One buoy record in this sea, assumed to last ", .page_minutes(data$model$record_s),
        ". The middle value of the ",
        "highest wave: half of the records are higher, half are lower."
      )),
      h$thead(h$tr(h$th(scope = "col", "Source"), h$th(scope = "col", "Middle value of the highest wave"))),
      h$tbody(
        h$tr(h$th(scope = "row", "The model"), h$td(id = "wx-mid-model")),
        h$tr(h$th(scope = "row", "Buoys, older type of record"), h$td(id = "wx-mid-older")),
        h$tr(h$th(scope = "row", "Buoys, newer type of record"), h$td(id = "wx-mid-newer"))
      )
    )
  )
}

.page_limits <- function(data) {
  h <- htmltools::tags
  m <- data$model
  ratio <- function(x) if (is.na(x)) "not known" else sprintf("%.2f", x)
  link <- .page_link
  h$div(
    class = "wx wx-limits",
    h$p("What the calculator leaves out:"),
    h$ul(
      h$li(h$strong("A steady sea."), " The wave height and period are taken as unchanged for the ",
           "whole time. In a storm that is still growing the highest wave can be higher."),
      h$li(h$strong("A statistical model."), " It uses the wave-height distribution that ",
           link("https://doi.org/10.1029/JC083iC05p02353", "Forristall (1978)"),
           " fitted to storm waves in the Gulf of Mexico, and treats each wave as independent of the one ",
           "before. It knows nothing of currents, shallow water or crossing seas."),
      h$li(h$strong("Two types of wave record."), " The buoys changed the way they measure or process ",
           "waves, and the two types give different highest waves for the same sea. The middle value of ",
           "the highest wave divided by Hs is ", ratio(data$ratios$older), " in the older type and ",
           ratio(data$ratios$newer), " in the newer (readings with Hs of at least ", m$rogue_min_hs,
           " m). Which is closer to the real sea is not known. ",
           link(paste0("wave_analysis.html#", .wave_record_anchor), "More about the two types"), "."),
      h$li(h$strong("The length of a buoy record."), " The data provider ",
           link("https://erddap.marine.ie/erddap/info/IWBNetwork/index.html", "states"), " ",
           .page_minutes(m$record_s), " for the wave height and period. It states no length for the highest ",
           "wave, and none for each type of record: we assume the same there. ",
           link("#check", "What a longer record would change"), "."),
      h$li(h$strong("Rogue waves in a low sea."), " The counts on this site include a rogue wave only when ",
           "Hs is at least ", m$rogue_min_hs, " m. The calculator gives the chance for any Hs.")
    )
  )
}

# ---- 2. map and series -------------------------------------------------------

# Land around the buoys: the "world" map of the maps package, which is made from
# Natural Earth data. Returns SVG path data in the coordinates of `project`.
.explorer_land <- function(box, project) {
  m <- maps::map("world", xlim = box$lon, ylim = box$lat, fill = TRUE, plot = FALSE)
  part <- cumsum(is.na(m$x))
  keep <- !is.na(m$x)
  paste(vapply(split(which(keep), part[keep]), function(i) {
    p <- project(m$x[i], m$y[i])
    paste0("M", paste(sprintf("%.1f,%.1f", p$x, p$y), collapse = "L"), "Z")
  }, character(1)), collapse = "")
}

.explorer_map <- function(stations, width = 360) {
  h <- htmltools::tags
  pad <- 1.4
  box <- list(lon = range(stations$lon) + c(-pad, pad), lat = range(stations$lat) + c(-pad, pad) / 1.5)
  # one degree of longitude is shorter than one of latitude by cos(latitude)
  scale_x <- width / diff(box$lon)
  scale_y <- scale_x / cos(mean(box$lat) * pi / 180)
  height <- diff(box$lat) * scale_y
  project <- function(lon, lat) {
    list(x = (lon - box$lon[1]) * scale_x, y = (box$lat[2] - lat) * scale_y)
  }
  at <- project(stations$lon, stations$lat)
  marks <- lapply(seq_len(nrow(stations)), function(i) {
    h$g(
      class = "wx-buoy", `data-station` = stations$id[i],
      transform = sprintf("translate(%.1f,%.1f)", at$x[i], at$y[i]),
      htmltools::tag("title", list(paste0(stations$id[i], ", ", stations$area[i]))),
      h$circle(r = 24, class = "wx-touch"), h$circle(r = 8, class = "wx-dot"),
      htmltools::tag("text", list(y = -13, `text-anchor` = "middle", stations$id[i]))
    )
  })
  h$svg(
    id = "wx-map", role = "img", viewBox = sprintf("0 0 %d %.0f", width, height),
    `aria-label` = paste0(
      "Map of Ireland with the buoys: ",
      paste0(stations$id, " ", tolower(substr(stations$area, 1, 1)), substring(stations$area, 2), collapse = "; "), "."
    ),
    htmltools::tag("path", list(class = "wx-land", d = .explorer_land(box, project))), marks
  )
}

.page_buoys <- function(data) {
  h <- htmltools::tags
  st <- data$stations
  first <- st$id[which.max(ifelse(is.na(st$last), -Inf, st$last))]
  choice <- function(id) {
    input <- paste0("wx-pick-", tolower(id))
    h$span(
      class = "wx-choice",
      h$input(type = "radio", name = "wx-station", id = input, value = id, checked = if (id == first) NA),
      h$label(`for` = input, id)
    )
  }
  key <- function(class, name, text) {
    h$li(h$span(class = paste("wx-key", class), `aria-hidden` = "true"), h$strong(name), ": ", text)
  }
  button <- function(text, ...) h$button(type = "button", class = "wx-button", ..., text)
  h$div(
    class = "wx",
    h$p(h$strong(paste0("Data to ", .page_time(as.POSIXct(data$data_to, tz = "UTC")), "."))),
    h$div(
      class = "wx-where",
      h$figure(
        .explorer_map(st),
        h$figcaption("The buoys at their published positions. Coastline: Natural Earth.")
      ),
      h$div(
        h$fieldset(h$legend("Choose a buoy, here or on the map"), lapply(st$id, choice)),
        h$p(id = "wx-about", `aria-live` = "polite")
      )
    ),
    h$div(
      class = "wx-buttons", role = "group", `aria-label` = "Dates shown",
      button("Last week", `data-days` = 7), button("Last month", `data-months` = 1),
      button(paste("Last", data$settings$default_months, "months"), `data-months` = data$settings$default_months),
      button("Whole year", `data-days` = data$settings$history_days),
      button("Earlier", `data-shift` = -0.5), button("Later", `data-shift` = 0.5),
      button("This buoy's last readings", id = "wx-last", hidden = NA)
    ),
    h$p(id = "wx-window", class = "wx-hint", `aria-live` = "polite"),
    h$ul(
      class = "wx-keys",
      key("wx-one", "Significant wave height, Hs (m)", "average height of the highest third of the waves"),
      key("wx-two", "Highest wave (m)", "the tallest single wave of the record")
    ),
    .page_figure("wx-waves", "Line chart of wave heights at the chosen buoy.", h$span(id = "wx-waves-caption"), "wx-chart"),
    h$ul(
      class = "wx-keys",
      key("wx-one", "Wind (kn)", "average wind speed over ten minutes, in knots (one knot is about half a metre per second)"),
      key("wx-two", "Gust (kn)", "the strongest short burst of wind")
    ),
    .page_figure("wx-winds", "Line chart of wind speeds at the chosen buoy.", h$span(id = "wx-winds-caption"), "wx-chart wx-chart-slider"),
    .page_table(
      h$caption(id = "wx-summary-caption"),
      h$thead(h$tr(lapply(
        c("Measure", "Last reading", "Highest", "Hours with a reading"), function(x) h$th(scope = "col", x)
      ))),
      h$tbody(id = "wx-summary")
    )
  )
}

# ---- 3. the model against the buoys ------------------------------------------

.page_check <- function(data) {
  h <- htmltools::tags
  st <- data$stations
  share <- function(x) sprintf("%.0f%%", 100 * x)
  inside <- data$settings$coverage
  h$div(
    class = "wx",
    h$p(
      "For every hour the calculator above gives a middle range: the highest wave should fall inside it ",
      h$strong(paste(share(inside), "of the time")), ", below it ", share((1 - inside) / 2),
      " and above it ", share((1 - inside) / 2), ". The bars show what was measured over the whole record."
    ),
    h$p(h$label(`for` = "wx-check-station", "Buoy "), h$select(
      id = "wx-check-station", lapply(st$id, function(id) h$option(value = id, id)),
      h$option(value = "All", "All buoys together")
    )),
    h$ul(
      class = "wx-keys",
      key_box("wx-one", "Lower than the range"), key_box("wx-mid", "Inside the range"),
      key_box("wx-two", "Higher than the range")
    ),
    .page_figure(
      "wx-check", "Bars comparing the measured highest wave with the model.",
      paste0(
        "Hours in which the measured highest wave was lower than, inside or higher than the model's middle ",
        "range, by type of wave record. Used: hours with Hs of at least ", data$model$rogue_min_hs,
        " m; suspected sensor faults and hours of an unclear type are left out. The model is given each hour's own ",
        "Hs and mean period and a record assumed to last ", .page_minutes(data$model$record_s), "."
      )
    ),
    h$p(id = "wx-check-text", `aria-live` = "polite"),
    .page_lengths(data$check_lengths, inside)
  )
}

# The same comparison for longer records, all buoys together.
.page_lengths <- function(x, inside) {
  h <- htmltools::tags
  lengths <- unique(x$record_s)
  cell <- function(s, type) {
    r <- x[x$record_s == s & x$record_type == type, ]
    h$td(if (is.na(r$within_pct)) "not known" else {
      paste(.page_percent(c(r$below_pct, r$within_pct, r$above_pct)), collapse = " / ")
    })
  }
  tail <- 100 * (1 - inside) / 2
  .page_table(
    h$caption(paste0(
      "If a buoy record were longer than the assumed ", .page_minutes(lengths[1]), ": share of hours in which the ",
      "highest wave was lower than / inside / higher than the range, all buoys. Expected: ",
      paste(.page_percent(c(tail, 100 * inside, tail)), collapse = " / "),
      ". In a longer record the model expects higher waves, so the measured ones move to the lower side."
    )),
    h$thead(h$tr(lapply(
      c("Length of a record", "Older type", "Newer type"), function(t) h$th(scope = "col", t)
    ))),
    h$tbody(lapply(lengths, function(s) {
      h$tr(h$th(scope = "row", paste0(.page_minutes(s), if (s == lengths[1]) " (assumed)")), cell(s, "older"), cell(s, "newer"))
    }))
  )
}

key_box <- function(class, text) {
  h <- htmltools::tags
  h$li(h$span(class = paste("wx-key wx-box", class), `aria-hidden` = "true"), text)
}
