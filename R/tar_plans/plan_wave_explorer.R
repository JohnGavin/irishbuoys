#' Targets Plan: the Page "Explore the Waves"
#'
#' Everything `vignettes/explore_waves.qmd` shows. The numbers are computed in
#' R/wave_explorer.R, the markup in R/wave_explorer_page.R, and the page's own
#' JavaScript and styles are in inst/explorer/.

plan_wave_explorer <- list(
  # Editing a script or the styles rebuilds the page
  targets::tar_target(
    wave_explorer_files,
    file.path("inst/explorer", .wave_explorer_files),
    format = "file"
  ),

  targets::tar_target(
    wave_explorer_numbers,
    {
      station_snapshot_file # positions come from this file
      wave_explorer_data(analysis_data, wave_record_periods, get_station_reference(), record_ratios)
    }
  ),

  targets::tar_target(
    wave_explorer,
    wave_explorer_page(wave_explorer_numbers, wave_explorer_files)
  )
)
