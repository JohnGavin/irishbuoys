#' Telemetry Targets Plan
#'
#' @description
#' All computations for the telemetry vignette as targets.
#' The vignette only uses tar_load() to display pre-computed results.
#'
#' Pattern:
#' - telemetry_* : data/metrics targets
#' - table_telemetry_* : formatted tables for display
#' - plot_telemetry_* : pre-rendered plots
#' - code_telemetry_* : code examples as text
#'
#' Not here: the metrics of the pipeline itself. targets does not let a target
#' read the metadata of the pipeline it runs in, so the page asks for them after
#' the run, with `pipeline_run_metrics()` (R/telemetry_helpers.R).
#'
#' @details
#' This follows the "all code as targets" pattern where vignettes
#' do NO computation - they only load and display target outputs.

# ============================================================================
# HELPER FUNCTIONS
# ============================================================================

#' One call to the GitHub API, with the token of the build passed on unread
#'
#' `gh::gh()` 1.5.0 compares the token with a fixed pattern (a prefix and at most
#' 251 characters) and stops with "Invalid GitHub PAT format" when it does not
#' fit. The tokens GitHub gives to its own Actions became longer in 2026, so in
#' CI every call failed before anything was sent. GitHub asks clients not to
#' check the form of a token. Here it goes into the request header as it is;
#' gh 1.6.0 no longer stops, and then this function can go.
#'
#' gh keeps replies in a cache on disk, and the request, with the token in its
#' header, goes in with them. So that cache is off here.
#'
#' @param endpoint,... Passed to `gh_call`.
#' @param gh_call Function with the signature of `gh::gh()`.
#' @param token Token; when empty, gh looks for one itself.
#' @noRd
github_get <- function(endpoint, ..., gh_call = gh::gh, token = Sys.getenv("GITHUB_PAT")) {
  old <- options(gh_cache = FALSE)
  on.exit(options(old))
  if (!nzchar(token)) {
    return(gh_call(endpoint, ...))
  }
  gh_call(
    endpoint, ...,
    .token = "", .send_headers = c(Authorization = paste("Bearer", token))
  )
}

#' Issue, pull-request and workflow-run activity of one GitHub repository
#'
#' Counts come from the search API's `total_count`. The old code asked for one
#' item per page and took `length()` of the reply, so every count was 0 or 1.
#' Issues and pull requests are searched separately (the issues endpoint lists
#' pull requests too).
#'
#' An error does not stop the pipeline (telemetry must not block a data
#' update), but it is never passed off as a result: `ok` is `FALSE`, the counts
#' are `NA`, `error` holds the message, and a warning is raised so the CI log
#' shows it. The target that calls this has `cue = always`, so the next run
#' tries again.
#'
#' @param owner,repo Repository.
#' @param gh_fun Function with the signature of `gh::gh()` (replaceable in tests).
#' @return A list: `ok`, the four counts, `recent_workflows`, `fetched_at`, and
#'   `error` when `ok` is `FALSE`.
#' @noRd
fetch_github_activity <- function(owner, repo, gh_fun = github_get) {
  accept <- "application/vnd.github.v3+json"

  count_items <- function(kind, state) {
    reply <- gh_fun(
      "GET /search/issues",
      q = sprintf("repo:%s/%s is:%s is:%s", owner, repo, kind, state),
      per_page = 1, .accept = accept
    )
    total <- reply$total_count
    if (is.null(total) || length(total) != 1L || !is.numeric(total)) {
      cli::cli_abort("The GitHub search reply has no {.field total_count}.")
    }
    as.integer(total)
  }

  tryCatch(
    {
      counts <- list(
        issues_open = count_items("issue", "open"),
        issues_closed = count_items("issue", "closed"),
        prs_open = count_items("pr", "open"),
        prs_closed = count_items("pr", "closed")
      )
      runs <- gh_fun(
        "GET /repos/{owner}/{repo}/actions/runs",
        owner = owner, repo = repo, per_page = 5, .accept = accept
      )
      workflow_runs <- if (length(runs$workflow_runs) > 0) {
        dplyr::bind_rows(lapply(runs$workflow_runs, function(r) {
          tibble::tibble(
            name = r$name %||% "unknown",
            status = r$conclusion %||% r$status %||% "unknown",
            created = r$created_at %||% NA_character_
          )
        }))
      } else {
        tibble::tibble(name = character(), status = character(), created = character())
      }
      c(
        list(ok = TRUE), counts,
        list(recent_workflows = workflow_runs, fetched_at = Sys.time())
      )
    },
    error = function(e) {
      cli::cli_warn(c(
        "!" = "GitHub activity could not be fetched: {conditionMessage(e)}",
        "i" = "The counts are NA; the next run asks again."
      ))
      list(
        ok = FALSE,
        issues_open = NA_integer_, issues_closed = NA_integer_,
        prs_open = NA_integer_, prs_closed = NA_integer_,
        recent_workflows = tibble::tibble(
          name = character(), status = character(), created = character()
        ),
        fetched_at = Sys.time(),
        error = conditionMessage(e)
      )
    }
  )
}

#' Sentence for the page when GitHub could not be asked
#'
#' The reason goes to the build log (a warning of [fetch_github_activity()]), not
#' to the page. The page scan knows "could not be fetched when this page was
#' built" and reports it, so a lasting failure is noticed.
#' @noRd
github_unavailable_note <- function(what, activity) {
  htmltools::p(paste0(
    what, " could not be fetched when this page was built (",
    format(activity$fetched_at, "%Y-%m-%d %H:%M UTC", tz = "UTC"),
    "), because GitHub did not answer or refused the request. The next update tries again."
  ))
}

# ============================================================================
# TELEMETRY TARGETS PLAN
# ============================================================================

plan_telemetry <- list(

  # ==========================================================================
  # DATA ACQUISITION METRICS
  # ==========================================================================

  # Track ERDDAP download statistics
  targets::tar_target(
    telemetry_download_stats,
    {
      force(data_version) # rebuild when the database content changes
      # Get database connection
      con <- connect_duckdb()
      on.exit(DBI::dbDisconnect(con), add = TRUE)

      # Query download metadata if tracking table exists (dplyr/dbplyr pattern)
      if (DBI::dbExistsTable(con, "download_log")) {
        stats <- dplyr::tbl(con, "download_log") |>
          dplyr::mutate(date = as.Date(download_time)) |>
          dplyr::group_by(date) |>
          dplyr::summarise(
            n_downloads = dplyr::n(),
            total_rows = sum(rows_downloaded, na.rm = TRUE),
            avg_duration_sec = mean(duration_seconds, na.rm = TRUE),
            successful = sum(dplyr::if_else(success, 1L, 0L), na.rm = TRUE),
            failed = sum(dplyr::if_else(!success, 1L, 0L), na.rm = TRUE),
            .groups = "drop"
          ) |>
          dplyr::arrange(dplyr::desc(date)) |>
          dplyr::collect()
      } else {
        # Return empty tibble with expected structure
        tibble::tibble(
          date = as.Date(character()),
          n_downloads = integer(),
          total_rows = integer(),
          avg_duration_sec = numeric(),
          successful = integer(),
          failed = integer()
        )
      }
    }
  ),

  # ==========================================================================
  # DATABASE STATISTICS
  # ==========================================================================

  # Current database size and table info
  targets::tar_target(
    telemetry_db_info,
    {
      force(data_version) # rebuild when the database content changes
      con <- connect_duckdb()
      on.exit(DBI::dbDisconnect(con), add = TRUE)

      # Get table sizes
      tables <- DBI::dbListTables(con)

      # Use dplyr::tbl() for tidyverse-style queries
      table_info <- lapply(tables, function(tbl) {
        tbl_ref <- dplyr::tbl(con, tbl)
        n_rows <- tbl_ref |> dplyr::count() |> dplyr::collect() |> dplyr::pull(n)
        n_cols <- ncol(tbl_ref |> head(0) |> dplyr::collect())

        tibble::tibble(
          table_name = tbl,
          n_rows = n_rows,
          n_columns = n_cols
        )
      })

      dplyr::bind_rows(table_info)
    }
  ),

  # Database file size
  targets::tar_target(
    telemetry_db_file_size,
    {
      force(data_version) # rebuild when the database content changes
      db_path <- "inst/extdata/irish_buoys.duckdb"
      if (file.exists(db_path)) {
        size_bytes <- file.info(db_path)$size
        tibble::tibble(
          path = db_path,
          size_bytes = size_bytes,
          size_mb = round(size_bytes / 1024^2, 2),
          last_modified = file.info(db_path)$mtime
        )
      } else {
        tibble::tibble(
          path = db_path,
          size_bytes = NA_real_,
          size_mb = NA_real_,
          last_modified = as.POSIXct(NA)
        )
      }
    }
  ),

  # ==========================================================================
  # DATA COVERAGE METRICS
  # ==========================================================================

  # Station coverage summary
  targets::tar_target(
    telemetry_station_coverage,
    {
      force(data_version) # rebuild when the database content changes
      con <- connect_duckdb()
      on.exit(DBI::dbDisconnect(con), add = TRUE)

      if (DBI::dbExistsTable(con, "buoy_data")) {
        # Use dplyr/dbplyr for tidyverse-style aggregation
        coverage <- dplyr::tbl(con, "buoy_data") |>
          dplyr::group_by(station_id) |>
          dplyr::summarise(
            earliest_observation = min(time, na.rm = TRUE),
            latest_observation = max(time, na.rm = TRUE),
            total_observations = dplyr::n(),
            days_with_data = dplyr::n_distinct(as.Date(time)),
            # good (1), not checked (0) and missing (9), reported separately
            pct_qc_good = round(100.0 * sum(dplyr::if_else(qc_flag == !!qc_good_flag, 1L, 0L), na.rm = TRUE) / dplyr::n(), 1),
            pct_qc_not_checked = round(100.0 * sum(dplyr::if_else(qc_flag == !!qc_not_checked_flag, 1L, 0L), na.rm = TRUE) / dplyr::n(), 1),
            pct_qc_missing = round(100.0 * sum(dplyr::if_else(qc_flag == !!qc_missing_flag, 1L, 0L), na.rm = TRUE) / dplyr::n(), 1),
            .groups = "drop"
          ) |>
          dplyr::arrange(station_id) |>
          dplyr::collect()
      } else {
        tibble::tibble(
          station_id = character(),
          earliest_observation = as.POSIXct(character()),
          latest_observation = as.POSIXct(character()),
          total_observations = integer(),
          days_with_data = integer(),
          pct_qc_good = numeric(),
          pct_qc_not_checked = numeric(),
          pct_qc_missing = numeric()
        )
      }
    }
  ),

  # Data freshness - how recent is the latest data?
  targets::tar_target(
    telemetry_data_freshness,
    {
      force(data_version) # rebuild when the database content changes
      con <- connect_duckdb()
      on.exit(DBI::dbDisconnect(con), add = TRUE)

      if (DBI::dbExistsTable(con, "buoy_data")) {
        # Use dplyr/dbplyr - compute hours_since_update in R after collect
        freshness <- dplyr::tbl(con, "buoy_data") |>
          dplyr::group_by(station_id) |>
          dplyr::summarise(
            latest_observation = max(time, na.rm = TRUE),
            .groups = "drop"
          ) |>
          dplyr::collect() |>
          dplyr::mutate(
            hours_since_update = round(as.numeric(difftime(Sys.time(), latest_observation, units = "hours")), 1)
          ) |>
          dplyr::arrange(hours_since_update)
      } else {
        tibble::tibble(
          station_id = character(),
          latest_observation = as.POSIXct(character()),
          hours_since_update = numeric()
        )
      }
    }
  ),

  # ==========================================================================
  # QUALITY METRICS
  # ==========================================================================

  # QC flag distribution over time (with seasonal coloring)
  targets::tar_target(
    telemetry_qc_trends,
    {
      force(data_version) # rebuild when the database content changes
      con <- connect_duckdb()
      on.exit(DBI::dbDisconnect(con), add = TRUE)

      if (DBI::dbExistsTable(con, "buoy_data")) {
        # Use dplyr/dbplyr - truncate to month in R after collect for portability
        # Add season column for seasonal coloring in plots
        trends <- dplyr::tbl(con, "buoy_data") |>
          dplyr::collect() |>
          dplyr::mutate(
            month = lubridate::floor_date(time, "month"),
            season = dplyr::case_when(
              lubridate::month(time) %in% c(12L, 1L, 2L) ~ "Winter",
              lubridate::month(time) %in% c(3L, 4L, 5L) ~ "Spring",
              lubridate::month(time) %in% c(6L, 7L, 8L) ~ "Summer",
              TRUE ~ "Autumn"
            )
          ) |>
          dplyr::group_by(month, season, qc_flag) |>
          dplyr::summarise(
            n_observations = dplyr::n(),
            .groups = "drop"
          ) |>
          dplyr::arrange(month, qc_flag)
      } else {
        tibble::tibble(
          month = as.Date(character()),
          season = character(),
          qc_flag = integer(),
          n_observations = integer()
        )
      }
    }
  ),

  # Rogue wave event frequency
  targets::tar_target(
    telemetry_rogue_frequency,
    {
      force(data_version) # rebuild when the database content changes
      con <- connect_duckdb()
      on.exit(DBI::dbDisconnect(con), add = TRUE)

      if (DBI::dbExistsTable(con, "buoy_data")) {
        # Use dplyr/dbplyr - filter and collect, then aggregate in R
        rogue <- dplyr::tbl(con, "buoy_data") |>
          qc_filter_usable() |>
          dplyr::collect() |>
          mask_wave_faults() |>  # suspected sensor faults left out
          dplyr::mutate(
            month = lubridate::floor_date(time, "month"),
            is_rogue = is_rogue_wave(hmax, wave_height, wave_fault)
          ) |>
          dplyr::group_by(month, station_id) |>
          dplyr::summarise(
            total_observations = dplyr::n(),
            rogue_events = sum(is_rogue),
            rogue_pct = round(100.0 * sum(is_rogue) / dplyr::n(), 2),
            .groups = "drop"
          ) |>
          dplyr::arrange(month, station_id)
      } else {
        tibble::tibble(
          month = as.Date(character()),
          station_id = character(),
          total_observations = integer(),
          rogue_events = integer(),
          rogue_pct = numeric()
        )
      }
    }
  ),

  # ==========================================================================
  # GIT/GITHUB METRICS
  # ==========================================================================

  # Recent commits
  targets::tar_target(
    telemetry_git_commits,
    {
      commits <- tryCatch(
        {
          log <- gert::git_log(max = 50)
          log |>
            dplyr::transmute(
              sha = substr(commit, 1, 7),
              author = author,
              date = time,
              message = substr(message, 1, 80)
            )
        },
        error = function(e) {
          tibble::tibble(
            sha = character(),
            author = character(),
            date = as.POSIXct(character()),
            message = character()
          )
        }
      )
      commits
    }
  ),

  # Commits per day (last 30 days)
  targets::tar_target(
    telemetry_commit_frequency,
    {
      commits <- tryCatch(
        gert::git_log(max = 500),
        error = function(e) NULL
      )

      if (!is.null(commits) && nrow(commits) > 0) {
        freq <- commits |>
          dplyr::mutate(date = as.Date(time)) |>
          dplyr::filter(date >= Sys.Date() - 30) |>
          dplyr::count(date, name = "n_commits") |>
          dplyr::arrange(date)
        freq
      } else {
        tibble::tibble(date = as.Date(character()), n_commits = integer())
      }
    }
  ),

  # ==========================================================================
  # PROJECT STRUCTURE
  # ==========================================================================

  # File type counts
  targets::tar_target(
    telemetry_file_types,
    {
      # Get all files excluding common ignore patterns
      all_files <- list.files(
        ".",
        recursive = TRUE,
        full.names = TRUE,
        include.dirs = FALSE
      )

      # Filter out ignored directories
      ignore_patterns <- c("_targets", ".git", "renv", "node_modules", "docs/")
      for (pattern in ignore_patterns) {
        all_files <- all_files[!grepl(pattern, all_files, fixed = TRUE)]
      }

      # Get extensions
      extensions <- tools::file_ext(all_files)
      extensions[extensions == ""] <- "(no extension)"

      # Count by extension
      counts <- tibble::tibble(extension = extensions) |>
        dplyr::count(extension, name = "n_files") |>
        dplyr::arrange(dplyr::desc(n_files))

      counts
    }
  ),

  # ==========================================================================
  # FORMATTED TABLES FOR DISPLAY
  # ==========================================================================

  targets::tar_target(
    table_telemetry_station_coverage,
    create_telemetry_dt(
      telemetry_station_coverage,
      caption = "Station Data Coverage — observation count, date range, and completeness per station. Source: DuckDB buoy_data table."
    )
  ),

  targets::tar_target(
    table_telemetry_db_info,
    create_telemetry_dt(
      telemetry_db_info,
      caption = "DuckDB Tables — row counts and schema for buoy_data, stations, and update_log tables."
    )
  ),

  targets::tar_target(
    table_telemetry_freshness,
    create_telemetry_dt(
      telemetry_data_freshness,
      caption = "Data Freshness — latest observation timestamp per station. Staleness (hours) since most recent record. Alert if >18h."
    )
  ),

  targets::tar_target(
    table_telemetry_commits,
    create_telemetry_dt(
      telemetry_git_commits,
      caption = "Recent Git Commits — author, message, and timestamp. Source: gert::git_log().",
      pageLength = 15
    )
  ),

  targets::tar_target(
    table_telemetry_file_types,
    create_telemetry_dt(
      telemetry_file_types,
      caption = "Project File Types — count and total lines of code by file extension (R, qmd, yml, etc.)."
    )
  ),

  # ==========================================================================
  # PLOTS
  # ==========================================================================

  # QC trends plot (with seasonal coloring)
  targets::tar_target(
    plot_telemetry_qc_trends,
    {
      data <- telemetry_qc_trends
      if (nrow(data) == 0) return(NULL)

      # Aggregate by month and QC flag for main plot
      data_agg <- data |>
        dplyr::group_by(month, season, qc_flag) |>
        dplyr::summarise(n_observations = sum(n_observations), .groups = "drop") |>
        dplyr::mutate(
          qc_label = as.character(qc_status(qc_flag)),
          # Ensure season is ordered correctly
          season = factor(season, levels = c("Winter", "Spring", "Summer", "Autumn"))
        )

      data_agg |>
        ggplot2::ggplot(ggplot2::aes(x = month, y = n_observations, fill = qc_label)) +
        ggplot2::geom_col() +
        ggplot2::scale_fill_manual(
          values = c("good" = "#2ecc71", "not checked" = "#f39c12", "missing" = "#e74c3c")
        ) +
        ggplot2::facet_wrap(~season, ncol = 2, scales = "free_x") +
        ggplot2::labs(
          title = "QC Flag Distribution Over Time (2019-Present)",
          subtitle = "Monthly observation counts by quality flag, faceted by season",
          x = "Month",
          y = "Observations",
          fill = "QC Status"
        ) +
        ggplot2::theme_minimal() +
        ggplot2::theme(
          axis.text.x = ggplot2::element_text(angle = 45, hjust = 1, size = 7)
        )
    }
  ),

  # Commit frequency plot
  targets::tar_target(
    plot_telemetry_commit_frequency,
    {
      data <- telemetry_commit_frequency
      if (nrow(data) == 0) return(NULL)

      data |>
        ggplot2::ggplot(ggplot2::aes(x = date, y = n_commits)) +
        ggplot2::geom_col(fill = "#3498db") +
        ggplot2::labs(
          title = "Git Commit Frequency",
          subtitle = "Last 30 days",
          x = "Date",
          y = "Commits"
        ) +
        ggplot2::theme_minimal()
    }
  ),

  # Rogue wave frequency plot
  targets::tar_target(
    plot_telemetry_rogue_frequency,
    {
      data <- telemetry_rogue_frequency
      if (nrow(data) == 0) return(NULL)

      data |>
        ggplot2::ggplot(ggplot2::aes(x = month, y = rogue_pct, color = station_id)) +
        ggplot2::geom_line(linewidth = 1) +
        ggplot2::geom_point(size = 2) +
        ggplot2::labs(
          title = "Rogue Wave Event Frequency",
          subtitle = paste0(
            format(sum(data$rogue_events), big.mark = ","),
            " events, as a percentage of all hourly records\n",
            rogue_wave_rule_text()
          ),
          x = "Month",
          y = "Rogue Events (%)",
          color = "Station"
        ) +
        ggplot2::theme_minimal() +
        ggplot2::scale_y_continuous(limits = c(0, NA))
    }
  ),

  # ==========================================================================
  # SUMMARY TARGET
  # ==========================================================================

  targets::tar_target(
    telemetry_summary,
    {
      list(
        generated_at = Sys.time(),
        db_size_mb = telemetry_db_file_size$size_mb,
        total_observations = sum(telemetry_station_coverage$total_observations, na.rm = TRUE),
        stations_active = nrow(telemetry_station_coverage),
        data_from = min(telemetry_station_coverage$earliest_observation),
        data_to = max(telemetry_station_coverage$latest_observation),
        n_commits_30d = sum(telemetry_commit_frequency$n_commits, na.rm = TRUE)
      )
    }
  ),

  # ==========================================================================
  # VIGNETTE TITLES (for consistency between .qmd and _pkgdown.yml)
  # ==========================================================================

  # Canonical vignette titles - derived from filesystem + YAML front matter
  # Scans vignettes/ for .qmd files and extracts title from YAML header
  # Automatically updates when vignettes are added/removed/renamed
  targets::tar_target(
    vignette_titles,
    {
      qmd_files <- list.files("vignettes", pattern = "\\.qmd$", full.names = TRUE)
      titles <- lapply(qmd_files, function(f) {
        lines <- readLines(f, n = 20, warn = FALSE)
        # Find YAML delimiters
        yaml_markers <- which(lines == "---")
        if (length(yaml_markers) < 2) {
          return(tibble::tibble(
            file = basename(f), title = basename(f),
            navbar_text = tools::file_path_sans_ext(basename(f)),
            section = "Other"
          ))
        }
        yaml_block <- lines[(yaml_markers[1] + 1):(yaml_markers[2] - 1)]
        title_line <- grep("^title:", yaml_block, value = TRUE)
        title <- if (length(title_line) > 0) {
          gsub('^title:\\s*["\']?|["\']?\\s*$', "", title_line[1])
        } else {
          tools::file_path_sans_ext(basename(f))
        }
        tibble::tibble(
          file = basename(f),
          title = title,
          navbar_text = sub("^(\\S+\\s*\\S*).*", "\\1", title),
          section = "Auto-detected"
        )
      })
      dplyr::bind_rows(titles)
    }
  ),

  # ==========================================================================
  # LLM USAGE & COSTS (project-specific Claude Code usage)
  # ==========================================================================

  # Read Claude Code session files for this project
  targets::tar_target(
    telemetry_llm_sessions,
    {
      # Project-specific session directory
      project_dir <- path.expand("~/.claude/projects/-Users-johngavin-docs-gh-proj-data-weather-irish-buoy-network")

      if (!dir.exists(project_dir)) {
        return(tibble::tibble(
          session_id = character(),
          timestamp = as.POSIXct(character()),
          model = character(),
          input_tokens = integer(),
          output_tokens = integer(),
          cache_creation = integer(),
          cache_read = integer()
        ))
      }

      # Find all session JSONL files
      session_files <- list.files(project_dir, pattern = "\\.jsonl$", full.names = TRUE)
      session_files <- session_files[!grepl("^agent-", basename(session_files))]

      if (length(session_files) == 0) {
        return(tibble::tibble(
          session_id = character(),
          timestamp = as.POSIXct(character()),
          model = character(),
          input_tokens = integer(),
          output_tokens = integer(),
          cache_creation = integer(),
          cache_read = integer()
        ))
      }

      # Extract usage data from each session file
      usage_list <- lapply(session_files, function(f) {
        tryCatch({
          lines <- readLines(f, warn = FALSE)
          session_id <- tools::file_path_sans_ext(basename(f))

          # Parse each line and extract assistant messages with usage
          parsed <- lapply(lines, function(line) {
            tryCatch({
              obj <- jsonlite::fromJSON(line)
              if (!is.null(obj$type) && obj$type == "assistant" && !is.null(obj$message$usage)) {
                tibble::tibble(
                  session_id = session_id,
                  message_id = obj$message$id %||% obj$uuid %||% NA_character_,
                  timestamp = as.POSIXct(obj$timestamp, format = "%Y-%m-%dT%H:%M:%OS", tz = "UTC"),
                  model = obj$message$model %||% "unknown",
                  input_tokens = as.integer(obj$message$usage$input_tokens %||% 0L),
                  output_tokens = as.integer(obj$message$usage$output_tokens %||% 0L),
                  cache_creation = as.integer(obj$message$usage$cache_creation_input_tokens %||% 0L),
                  cache_read = as.integer(obj$message$usage$cache_read_input_tokens %||% 0L)
                )
              } else {
                NULL
              }
            }, error = function(e) NULL)
          })

          dplyr::bind_rows(parsed) |>
            # Deduplicate by message_id (streaming can create duplicate entries)
            dplyr::distinct(message_id, .keep_all = TRUE)
        }, error = function(e) NULL)
      })

      dplyr::bind_rows(usage_list) |>
        dplyr::filter(!is.na(timestamp)) |>
        # Final deduplication across all sessions by message_id
        dplyr::distinct(message_id, .keep_all = TRUE) |>
        dplyr::arrange(timestamp)
    }
  ),

  # Daily aggregated usage
  targets::tar_target(
    telemetry_llm_daily,
    {
      if (nrow(telemetry_llm_sessions) == 0) {
        return(tibble::tibble(
          date = as.Date(character()),
          model = character(),
          n_requests = integer(),
          total_input = integer(),
          total_output = integer(),
          total_cache_creation = integer(),
          total_cache_read = integer(),
          total_tokens = integer(),
          estimated_cost_usd = numeric()
        ))
      }

      telemetry_llm_sessions |>
        dplyr::mutate(date = as.Date(timestamp)) |>
        dplyr::group_by(date, model) |>
        dplyr::summarise(
          n_requests = dplyr::n(),
          total_input = sum(input_tokens, na.rm = TRUE),
          total_output = sum(output_tokens, na.rm = TRUE),
          total_cache_creation = sum(cache_creation, na.rm = TRUE),
          total_cache_read = sum(cache_read, na.rm = TRUE),
          total_tokens = sum(input_tokens + output_tokens + cache_creation + cache_read, na.rm = TRUE),
          # Estimate cost (approximate rates as of 2025)
          # Opus: ~$15/M input, ~$75/M output, cache creation ~$18.75/M, cache read ~$1.875/M
          # Sonnet: ~$3/M input, ~$15/M output, cache creation ~$3.75/M, cache read ~$0.375/M
          estimated_cost_usd = dplyr::case_when(
            grepl("opus", model, ignore.case = TRUE) ~
              (total_input * 15 + total_output * 75 + total_cache_creation * 18.75 + total_cache_read * 1.875) / 1e6,
            grepl("sonnet", model, ignore.case = TRUE) ~
              (total_input * 3 + total_output * 15 + total_cache_creation * 3.75 + total_cache_read * 0.375) / 1e6,
            TRUE ~ (total_input * 3 + total_output * 15) / 1e6  # Default to sonnet rates
          ),
          .groups = "drop"
        ) |>
        dplyr::arrange(date, model) |>
        dplyr::distinct()  # Remove duplicate rows from summarise
    }
  ),

  # LLM usage summary statistics
  targets::tar_target(
    telemetry_llm_summary,
    {
      if (nrow(telemetry_llm_daily) == 0) {
        return(tibble::tibble(
          metric = character(),
          value = character()
        ))
      }

      total_cost <- sum(telemetry_llm_daily$estimated_cost_usd, na.rm = TRUE)
      total_tokens <- sum(telemetry_llm_daily$total_tokens, na.rm = TRUE)
      total_requests <- sum(telemetry_llm_daily$n_requests, na.rm = TRUE)
      days_active <- dplyr::n_distinct(telemetry_llm_daily$date)
      date_range <- range(telemetry_llm_daily$date, na.rm = TRUE)

      tibble::tibble(
        metric = c("Total Cost (USD)", "Total Tokens", "Total Requests",
                   "Days Active", "Avg Cost/Day", "Avg Tokens/Day", "Date Range"),
        value = c(
          sprintf("$%.2f", total_cost),
          format(total_tokens, big.mark = ","),
          format(total_requests, big.mark = ","),
          as.character(days_active),
          sprintf("$%.2f", total_cost / max(days_active, 1)),
          format(round(total_tokens / max(days_active, 1)), big.mark = ","),
          paste(date_range, collapse = " to ")
        )
      )
    }
  ),

  # Cost by model breakdown
  targets::tar_target(
    telemetry_llm_by_model,
    {
      if (nrow(telemetry_llm_daily) == 0) {
        return(tibble::tibble(
          model = character(),
          total_cost = numeric(),
          total_tokens = integer(),
          n_requests = integer(),
          pct_cost = numeric(),
          model_clean = character()
        ))
      }

      total <- sum(telemetry_llm_daily$estimated_cost_usd, na.rm = TRUE)

      telemetry_llm_daily |>
        dplyr::group_by(model) |>
        dplyr::summarise(
          total_cost = sum(estimated_cost_usd, na.rm = TRUE),
          total_tokens = sum(total_tokens, na.rm = TRUE),
          n_requests = sum(n_requests, na.rm = TRUE),
          .groups = "drop"
        ) |>
        dplyr::mutate(
          pct_cost = round(100 * total_cost / total, 1),
          model_clean = gsub("claude-", "", model)
        ) |>
        dplyr::arrange(dplyr::desc(total_cost))
    }
  ),

  # Plot: Daily cost trend
  targets::tar_target(
    plot_telemetry_llm_cost_trend,
    {
      data <- telemetry_llm_daily
      if (nrow(data) == 0) return(NULL)

      data |>
        dplyr::group_by(date) |>
        dplyr::summarise(daily_cost = sum(estimated_cost_usd, na.rm = TRUE), .groups = "drop") |>
        ggplot2::ggplot(ggplot2::aes(x = date, y = daily_cost)) +
        ggplot2::geom_col(fill = "steelblue", alpha = 0.7) +
        ggplot2::geom_smooth(method = "loess", se = FALSE, color = "darkred") +
        ggplot2::scale_y_continuous(labels = scales::dollar_format()) +
        ggplot2::labs(
          title = "Daily LLM Costs (irishbuoys project)",
          subtitle = "Estimated cost based on Claude API pricing",
          x = "Date",
          y = "Cost (USD)"
        ) +
        ggplot2::theme_minimal()
    }
  ),

  # Plot: Token usage by type
  targets::tar_target(
    plot_telemetry_llm_tokens,
    {
      data <- telemetry_llm_daily
      if (nrow(data) == 0) return(NULL)

      token_data <- data |>
        dplyr::group_by(date) |>
        dplyr::summarise(
          Input = sum(total_input, na.rm = TRUE),
          Output = sum(total_output, na.rm = TRUE),
          `Cache Create` = sum(total_cache_creation, na.rm = TRUE),
          `Cache Read` = sum(total_cache_read, na.rm = TRUE),
          .groups = "drop"
        ) |>
        tidyr::pivot_longer(-date, names_to = "type", values_to = "tokens")

      token_data |>
        ggplot2::ggplot(ggplot2::aes(x = date, y = tokens / 1e6, fill = type)) +
        ggplot2::geom_col() +
        ggplot2::scale_fill_manual(values = c(
          "Input" = "#3498db",
          "Output" = "#e74c3c",
          "Cache Create" = "#f39c12",
          "Cache Read" = "#2ecc71"
        )) +
        ggplot2::labs(
          title = "Token Usage by Type",
          subtitle = "Daily breakdown of input, output, and cache tokens",
          x = "Date",
          y = "Tokens (millions)",
          fill = "Type"
        ) +
        ggplot2::theme_minimal()
    }
  ),

  # Plot: Cost by model
  targets::tar_target(
    plot_telemetry_llm_by_model,
    {
      data <- telemetry_llm_by_model
      if (nrow(data) == 0) return(NULL)

      data |>
        ggplot2::ggplot(ggplot2::aes(x = reorder(model_clean, total_cost), y = total_cost)) +
        ggplot2::geom_col(fill = "steelblue") +
        ggplot2::coord_flip() +
        ggplot2::scale_y_continuous(labels = scales::dollar_format()) +
        ggplot2::labs(
          title = "Cost by Model",
          subtitle = "Total estimated cost per Claude model",
          x = NULL,
          y = "Cost (USD)"
        ) +
        ggplot2::theme_minimal()
    }
  ),

  # Formatted tables
  targets::tar_target(
    table_telemetry_llm_summary,
    create_telemetry_dt(
      telemetry_llm_summary,
      caption = "LLM Usage Summary — total tokens (input/output/cache), estimated cost (USD), and session count. Source: Claude Code JSONL logs."
    )
  ),

  targets::tar_target(
    table_telemetry_llm_daily,
    create_telemetry_dt(
      telemetry_llm_daily |>
        dplyr::mutate(
          estimated_cost_usd = round(estimated_cost_usd, 4),
          model = gsub("claude-", "", model)
        ),
      caption = "Daily LLM Usage — tokens and estimated cost (USD) per day by model. Cache tokens reduce costs via prompt caching."
    )
  ),

  targets::tar_target(
    table_telemetry_llm_by_model,
    create_telemetry_dt(
      telemetry_llm_by_model |>
        dplyr::select(-model) |>
        dplyr::rename(model = model_clean) |>
        dplyr::mutate(total_cost = round(total_cost, 2)),
      caption = "Usage by Claude Model — sessions, total tokens, and cost (USD) per model variant (opus, sonnet, haiku)."
    )
  ),

  # ==========================================================================
  # TEST STATISTICS
  # ==========================================================================

  # Collect test statistics from testthat files
  targets::tar_target(
    telemetry_test_stats,
    {
      test_dir <- "tests/testthat"
      if (!dir.exists(test_dir)) {
        return(tibble::tibble(
          file = character(),
          test_type = character(),
          n_tests = integer(),
          n_expectations = integer()
        ))
      }

      test_files <- list.files(test_dir, pattern = "^test-.*\\.R$", full.names = TRUE)

      # Parse test files to count tests and categorize
      stats <- lapply(test_files, function(f) {
        content <- readLines(f, warn = FALSE)
        file_name <- basename(f)

        # Count test_that() blocks
        n_tests <- sum(grepl("^\\s*test_that\\s*\\(", content))

        # Count expectations
        n_expectations <- sum(grepl("expect_", content))

        # Count snapshot tests
        n_snapshots <- sum(grepl("expect_snapshot", content))

        # Count adversarial/null guard tests
        n_adversarial <- sum(grepl("adversarial|null|NULL|invalid", content, ignore.case = TRUE))

        # Categorize the test file
        test_type <- dplyr::case_when(
          grepl("adversarial", file_name, ignore.case = TRUE) ~ "Adversarial/Edge Cases",
          grepl("snapshot", file_name, ignore.case = TRUE) ~ "Snapshot Tests",
          grepl("integration", file_name, ignore.case = TRUE) ~ "Integration Tests",
          n_snapshots > 0 ~ "Contains Snapshots",
          n_adversarial > n_tests / 2 ~ "Defensive/Null Guards",
          TRUE ~ "Unit Tests"
        )

        tibble::tibble(
          file = file_name,
          test_type = test_type,
          n_tests = n_tests,
          n_expectations = n_expectations,
          n_snapshots = n_snapshots
        )
      })

      dplyr::bind_rows(stats) |>
        dplyr::arrange(test_type, file)
    }
  ),

  # Summary by test type
  targets::tar_target(
    telemetry_test_summary,
    {
      telemetry_test_stats |>
        dplyr::group_by(test_type) |>
        dplyr::summarise(
          n_files = dplyr::n(),
          total_tests = sum(n_tests, na.rm = TRUE),
          total_expectations = sum(n_expectations, na.rm = TRUE),
          total_snapshots = sum(n_snapshots, na.rm = TRUE),
          .groups = "drop"
        ) |>
        dplyr::bind_rows(
          tibble::tibble(
            test_type = "TOTAL",
            n_files = sum(telemetry_test_stats$n_tests > 0, na.rm = TRUE),
            total_tests = sum(telemetry_test_stats$n_tests, na.rm = TRUE),
            total_expectations = sum(telemetry_test_stats$n_expectations, na.rm = TRUE),
            total_snapshots = sum(telemetry_test_stats$n_snapshots, na.rm = TRUE)
          )
        )
    }
  ),

  # Formatted table for display
  targets::tar_target(
    table_telemetry_test_stats,
    create_telemetry_dt(
      telemetry_test_stats,
      caption = "Test Files by Type — file name, category (unit/adversarial/integration), test count, and expectation count per file."
    )
  ),

  targets::tar_target(
    table_telemetry_test_summary,
    {
      data <- telemetry_test_summary
      DT::datatable(
        data,
        caption = htmltools::tags$caption(
          style = "caption-side: top; font-size: 0.9em;",
          "Test Summary by Category \u2014 files, tests, expectations, and snapshot counts aggregated by test type. The TOTAL row is in bold."
        ),
        extensions = "Buttons",
        options = list(
          dom = "Bfrtip",
          buttons = c("csv", "excel", "print"),
          pageLength = 15,
          scrollX = TRUE
        ),
        rownames = FALSE,
        class = "display compact"
      ) |>
        DT::formatStyle(
          "test_type",
          target = "row",
          fontWeight = DT::styleEqual("TOTAL", "bold")
        )
    }
  ),

  # ==========================================================================
  # COMMIT VELOCITY (weekly, full history)
  # ==========================================================================

  targets::tar_target(
    telemetry_commit_velocity,
    {
      commits <- tryCatch(
        gert::git_log(max = 2000),
        error = function(e) NULL
      )
      if (is.null(commits) || nrow(commits) == 0) {
        return(tibble::tibble(
          week = as.Date(character()),
          n_commits = integer()
        ))
      }
      commits |>
        dplyr::mutate(week = lubridate::floor_date(as.Date(time), "week")) |>
        dplyr::count(week, name = "n_commits") |>
        dplyr::arrange(week)
    }
  ),

  targets::tar_target(
    table_telemetry_commit_velocity,
    {
      data <- telemetry_commit_velocity
      if (nrow(data) == 0) return(htmltools::p("No commit data available"))
      data |>
        dplyr::mutate(
          week_label = format(week, "%Y-W%V"),
          cumulative = cumsum(n_commits)
        ) |>
        create_telemetry_dt(
          caption = htmltools::tags$caption(
            style = "caption-side: top; font-size: 0.9em;",
            "Weekly commit counts. ",
            "Columns: week start date, ISO week label, commit count, cumulative total. ",
            "Key: Shows development velocity over full project history. ",
            "Source: gert::git_log()."
          )
        )
    }
  ),

  # Plot: Commit velocity timeline
  targets::tar_target(
    plot_telemetry_commit_velocity,
    {
      data <- telemetry_commit_velocity
      if (nrow(data) == 0) return(NULL)
      data |>
        ggplot2::ggplot(ggplot2::aes(x = week, y = n_commits)) +
        ggplot2::geom_col(fill = "#3498db", alpha = 0.7) +
        ggplot2::geom_smooth(method = "loess", se = FALSE, color = "#e74c3c",
                             span = 0.3, linewidth = 0.8) +
        ggplot2::labs(
          title = "Weekly Commit Velocity",
          subtitle = "Full project history with LOESS trend",
          caption = paste(
            "Commits per week from gert::git_log(max = 2000).",
            "Red line: LOESS smoother showing development intensity trend.",
            "Source: local git repository."
          ),
          x = "Week", y = "Commits"
        ) +
        ggplot2::theme_minimal()
    }
  ),

  # ==========================================================================
  # GITHUB ACTIVITY (issues, PRs, workflows)
  # ==========================================================================

  # Outside source (GitHub API): asked again on every run (cue = always), so a
  # failed call is retried next time instead of being kept for ever.
  targets::tar_target(
    telemetry_github_activity,
    fetch_github_activity("JohnGavin", "irishbuoys"),
    cue = targets::tar_cue(mode = "always")
  ),

  targets::tar_target(
    table_telemetry_github_activity,
    {
      ga <- telemetry_github_activity
      if (!ga$ok) {
        return(github_unavailable_note("The numbers of issues and pull requests", ga))
      }

      summary_df <- tibble::tibble(
        Metric = c("Open Issues", "Closed Issues", "Open PRs", "Closed PRs"),
        Count = c(ga$issues_open, ga$issues_closed, ga$prs_open, ga$prs_closed)
      )

      create_telemetry_dt(
        summary_df,
        caption = htmltools::tags$caption(
          style = "caption-side: top; font-size: 0.9em;",
          "GitHub issues and pull requests summary. ",
          "Source: GitHub API via gh::gh(). ",
          "Fetched: ", format(ga$fetched_at, "%Y-%m-%d %H:%M UTC"), "."
        )
      )
    }
  ),

  # ==========================================================================
  # CODEBASE METRICS
  # ==========================================================================

  targets::tar_target(
    telemetry_codebase_metrics,
    {
      r_files <- list.files("R", pattern = "\\.R$", recursive = TRUE)
      r_files_no_dev <- r_files[!grepl("^dev/", r_files)]
      test_files <- list.files("tests/testthat", pattern = "^test-.*\\.R$")

      # Count lines of R code (excluding blank/comment)
      loc <- tryCatch({
        all_r <- list.files("R", pattern = "\\.R$", full.names = TRUE, recursive = TRUE)
        all_r <- all_r[!grepl("R/dev/", all_r)]
        lines <- unlist(lapply(all_r, readLines, warn = FALSE))
        sum(!grepl("^\\s*$|^\\s*#", lines))
      }, error = function(e) NA_integer_)

      # Count exported functions from NAMESPACE
      exports <- tryCatch({
        ns <- readLines("NAMESPACE", warn = FALSE)
        sum(grepl("^export\\(", ns))
      }, error = function(e) NA_integer_)

      # Package version
      version <- tryCatch({
        desc <- read.dcf("DESCRIPTION", fields = "Version")
        as.character(desc[1, 1])
      }, error = function(e) NA_character_)

      tibble::tibble(
        Metric = c("R Source Files", "Test Files", "Lines of Code (R)",
                    "Exported Functions", "Package Version"),
        Value = c(
          as.character(length(r_files_no_dev)),
          as.character(length(test_files)),
          format(loc, big.mark = ","),
          as.character(exports),
          version
        )
      )
    }
  ),

  targets::tar_target(
    table_telemetry_codebase_metrics,
    create_telemetry_dt(
      telemetry_codebase_metrics,
      caption = htmltools::tags$caption(
        style = "caption-side: top; font-size: 0.9em;",
        "Codebase size and structure metrics. ",
        "LOC excludes blank lines and comments. ",
        "Exports counted from NAMESPACE file. ",
        "Source: local filesystem."
      )
    )
  ),

  # ==========================================================================
  # CI WORKFLOW RUNTIMES
  # ==========================================================================

  targets::tar_target(
    table_telemetry_ci_workflows,
    {
      if (!telemetry_github_activity$ok) {
        return(github_unavailable_note("The list of workflow runs", telemetry_github_activity))
      }
      wf <- telemetry_github_activity$recent_workflows
      if (nrow(wf) == 0) {
        return(htmltools::p("GitHub lists no workflow runs."))
      }
      create_telemetry_dt(
        wf,
        caption = htmltools::tags$caption(
          style = "caption-side: top; font-size: 0.9em;",
          "Recent CI workflow runs (last 5). ",
          "Columns: workflow name, conclusion/status, created timestamp. ",
          "Source: GitHub Actions API."
        ),
        pageLength = 5
      )
    }
  )
)
