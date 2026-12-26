# plan_email_report.R - Weekly email report pipeline
# Generates the weekly summary email and sends it via Gmail when it is due: at
# most once in 7 days, whatever the number of runs (R/weekly_email_rule.R).
# Requires GMAIL_USERNAME and GMAIL_APP_PASSWORD secrets in CI.

plan_email_report <- list(
  # Generate weekly summary data
  # data_update dependency ensures fresh data before email generation.
  # Always rebuilt: its period ends yesterday, also when no reading was added.
  # It covers the days since the last email (weekly_email_cover()).
  targets::tar_target(
    email_summary_data,
    {
      station_snapshot_file  # the station list comes from this file
      force(data_version) # explicit: this target reads the database
      cover <- weekly_email_cover()
      summary <- generate_weekly_summary(
        db_path = "inst/extdata/irish_buoys.duckdb",
        lookback_days = cover$days,
        update_result = data_update
      )
      summary$days_left_out <- cover$left_out
      summary
    },
    cue = targets::tar_cue(mode = "always")
  ),

  # Create HTML email from summary
  targets::tar_target(
    email_html,
    withCallingHandlers(
      create_email_summary(email_summary_data),
      error = function(e) {
        message("email_html traceback:")
        message(paste(capture.output(traceback()), collapse = "\n"))
      }
    )
  ),

  # Send email or save preview.
  # Always run: whether it is due depends on the day and on the record of the last
  # email, and a "sent" kept in the cache from an earlier run is not this run's.
  targets::tar_target(
    email_sent,
    {
      run_id <- weekly_email_run_id()
      # One clock for the decision, the days covered and the day that is recorded
      now <- Sys.time()
      today <- as.Date(format(now, "%Y-%m-%d", tz = "UTC"))

      # Due? Asked in a live run only: a dry run always renders the preview.
      if (!ib_dry_run()) {
        due <- weekly_email_due(today = today)
        if (due$verdict != "due") {
          cli::cli_alert_info("Weekly email not sent: {due$reason}")
          return(list(
            status = if (due$verdict == "not_due") "not_due" else "held_unknown",
            reason = due$reason, time = Sys.time(), run = run_id
          ))
        }
        # A report made for other days (midnight UTC passed since) would leave a
        # day in no email, or in two. It waits for the next run.
        if (!weekly_email_covers(email_summary_data$period, today)) {
          reason <- "midnight UTC passed while the pipeline ran, so the report no longer covers the right days"
          cli::cli_alert_danger("Weekly email not sent: {reason}")
          return(list(status = "held_period", reason = reason, time = Sys.time(), run = run_id))
        }
      }

      # Gate: refuse to send stale emails. The gate blocks the email only: a
      # refusal becomes a status here, so the rest of the pipeline and the
      # site still build (irishbuoys#113). scripts/email_status.R passes the
      # status to the workflow, which reports it; the email stays due.
      stats <- email_summary_data$ingestion_stats
      gate <- tryCatch(
        {
          validate_email_freshness(stats)
          NULL
        },
        error = function(e) conditionMessage(e)
      )
      if (!is.null(gate)) {
        cli::cli_alert_danger("Email not sent: {gate}")
        return(list(status = "blocked_stale", reason = gate, time = Sys.time(), run = run_id))
      }

      gmail_user <- ib_gmail_user() # "" in a dry run, so only a preview is saved
      gmail_pass <- ib_gmail_pass()

      subject <- email_subject(email_summary_data$period)

      if (nzchar(gmail_user) && nzchar(gmail_pass)) {
        cli::cli_alert_info("Sending email to {gmail_user}")

        creds <- blastula::creds_envvar(
          user = gmail_user,
          pass_envvar = "GMAIL_APP_PASSWORD",
          host = "smtp.gmail.com",
          port = 465,
          use_ssl = TRUE
        )

        tryCatch({
          blastula::smtp_send(
            email = email_html,
            to = gmail_user,
            from = gmail_user,
            subject = subject,
            credentials = creds
          )
          cli::cli_alert_success("Email sent successfully")
          list(status = "sent", to = gmail_user, time = now, run = run_id)
        }, error = function(e) {
          cli::cli_alert_danger("Failed to send email: {e$message}")
          preview_file <- file.path(tempdir(), paste0("email_preview_", Sys.Date(), ".html"))
          writeLines(as.character(email_html), preview_file)
          list(
            status = "error", error = e$message, preview = preview_file,
            time = Sys.time(), run = run_id
          )
        })
      } else {
        cli::cli_alert_info("No Gmail credentials - saving preview")
        preview_file <- file.path(tempdir(), paste0("email_preview_", Sys.Date(), ".html"))
        writeLines(as.character(email_html), preview_file)
        cli::cli_alert_success("Preview saved to {preview_file}")
        list(status = "preview", preview = preview_file, time = Sys.time(), run = run_id)
      }
    },
    cue = targets::tar_cue(mode = "always")
  )
)
