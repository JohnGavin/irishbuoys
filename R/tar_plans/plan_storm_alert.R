# plan_storm_alert.R - Daily storm alert pipeline
# Fetches wind forecasts from Open-Meteo, detects storms (threshold in R/storm_alert.R),
# and sends an email alert when storms are forecast.
# Requires GMAIL_USERNAME and GMAIL_APP_PASSWORD secrets in CI.

plan_storm_alert <- list(
  # Station info for forecast queries
  targets::tar_target(
    storm_station_info,
    {
      station_snapshot_file  # out of date when the station snapshot changes
      get_station_info()
    }
  ),

  # Fetch wind forecasts for all stations.
  # Kept between runs on purpose: data-update.yml runs this pipeline too, and a
  # new forecast there would send a second storm email. But whatever rebuilds the
  # events or the email must start from a new forecast, so the functions they
  # use are dependencies of this target. storm_alert_sent also refuses an old
  # forecast, for a rebuild that this list does not foresee.
  targets::tar_target(
    storm_forecasts,
    {
      list(
        detect_storm_events, create_storm_alert_email, stations_without_forecast,
        fetch_all_marine_forecasts, summarise_forecast_rogue_risk,
        fetch_met_eireann_warnings
      )
      fetch_all_forecasts(station_info = storm_station_info, forecast_days = 7)
    }
  ),

  # Detect storm events above threshold
  targets::tar_target(
    storm_events,
    detect_storm_events(storm_forecasts)
  ),

  # Fetch marine wave forecasts (Open-Meteo Marine API).
  # SOFT dependency: function returns empty tibble on any failure, so this
  # target always succeeds. Downstream email gracefully omits the wave section
  # when this is empty.
  targets::tar_target(
    storm_marine_forecasts,
    fetch_all_marine_forecasts(station_info = storm_station_info, forecast_days = 7)
  ),

  # Per-station forecast rogue-wave risk summary
  # (peak Hs, P(Hmax>20m), P(Hmax>25m) via Forristall short-term distribution).
  targets::tar_target(
    forecast_rogue_summary,
    summarise_forecast_rogue_risk(storm_marine_forecasts)
  ),

  # Fetch Met Eireann marine warnings (best-effort)
  targets::tar_target(
    met_warnings,
    fetch_met_eireann_warnings()
  ),

  # Create and send storm alert email (only if storms detected)
  targets::tar_target(
    storm_alert_sent,
    {
      stations_missing <- stations_without_forecast(storm_forecasts, storm_station_info)
      if (length(stations_missing) > 0) {
        cli::cli_warn("No storm forecast for {paste(stations_missing, collapse = ', ')}")
      }
      if (nrow(storm_events) == 0) {
        status <- if (length(stations_missing) > 0) "incomplete" else "no_storms"
        cli::cli_alert_info("No storms detected ({status}) - skipping email")
        return(list(
          status = status, n_storms = 0, stations_missing = stations_missing,
          time = Sys.time()
        ))
      }
      if (storm_forecast_is_stale(storm_forecasts)) {
        cli::cli_warn("The storm forecast is from an earlier run - not sent as new")
        return(list(
          status = "stale_forecast", n_storms = nrow(storm_events),
          stations_missing = stations_missing, time = Sys.time()
        ))
      }

      email <- create_storm_alert_email(
        storm_events,
        station_info = storm_station_info,
        all_forecasts = storm_forecasts,
        met_warnings = met_warnings,
        forecast_rogue_summary = forecast_rogue_summary
      )

      gmail_user <- ib_gmail_user() # "" in a dry run, so only a preview is saved
      gmail_pass <- ib_gmail_pass()

      subject <- paste0(
        "STORM ALERT: Beaufort ", max(storm_events$beaufort),
        " forecast at ", paste(unique(storm_events$station_id), collapse = "/"),
        " - ", format(Sys.Date(), "%d %b %Y")
      )

      if (nzchar(gmail_user) && nzchar(gmail_pass)) {
        cli::cli_alert_info("Sending storm alert to {gmail_user}")

        creds <- blastula::creds_envvar(
          user = gmail_user,
          pass_envvar = "GMAIL_APP_PASSWORD",
          host = "smtp.gmail.com",
          port = 465,
          use_ssl = TRUE
        )

        tryCatch({
          blastula::smtp_send(
            email = email,
            to = gmail_user,
            from = gmail_user,
            subject = subject,
            credentials = creds
          )
          cli::cli_alert_success("Storm alert sent successfully")
          list(
            status = "sent",
            n_storms = nrow(storm_events),
            stations = unique(storm_events$station_id),
            to = gmail_user,
            time = Sys.time()
          )
        }, error = function(e) {
          cli::cli_alert_danger("Failed to send storm alert: {e$message}")
          preview_file <- file.path(tempdir(), paste0("storm_alert_", Sys.Date(), ".html"))
          writeLines(as.character(email), preview_file)
          list(status = "error", error = e$message, preview = preview_file, time = Sys.time())
        })
      } else {
        cli::cli_alert_info("No Gmail credentials - saving preview")
        preview_file <- file.path(tempdir(), paste0("storm_alert_", Sys.Date(), ".html"))
        writeLines(as.character(email), preview_file)
        cli::cli_alert_success("Preview saved to {preview_file}")
        list(status = "preview", preview = preview_file, time = Sys.time())
      }
    }
  )
)
