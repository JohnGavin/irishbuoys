# _targets.R file for Irish Buoys Package
# This file orchestrates modular pipeline components from R/tar_plans/

# Load required packages
library(targets)
library(tarchetypes)
library(crew)

# Load package functions (not installed, so use load_all)
pkgload::load_all(quiet = TRUE)

# Set target options
# Note: Don't include "irishbuoys" in packages - we load_all() above instead
tar_option_set(
  packages = c(
    "duckdb", "DBI", "dplyr", "ggplot2", "cli",
    "extRemes",  # For extreme value analysis
    "copula",    # For joint dependence analysis (issue #13)
    "SpatialExtremes",  # For max-stable spatial EVT models
    "DT",        # For telemetry tables
    "gert"       # For git metrics
  ),
  format = "rds",
  memory = "transient",
  garbage_collection = TRUE,
  # Crew parallel workers disabled: copula/SpatialExtremes C code crashes
  # when forked to crew workers (not fork-safe). The per-station target split
  # and adjacent-copula reduction provide the main speedup instead.
  # See issue #69 for re-enabling after investigating fork safety.
  controller = NULL
)

# Source all R functions (excluding R/dev/ and R/tar_plans/)
for (file in list.files("R", pattern = "\\.R$", full.names = TRUE)) {
  if (!grepl("R/(dev|tar_plans)/", file)) {
    source(file)
  }
}

# Source and load all pipeline plans
plan_files <- list.files("R/tar_plans", pattern = "^plan_.*\\.R$", full.names = TRUE)
for (plan_file in plan_files) {
  source(plan_file)
}

# Combine all plans into single pipeline
# Note: Plans are loaded dynamically from R/tar_plans/, but we list them
# explicitly here to ensure correct execution order and visibility
list(
  plan_data_acquisition,
  plan_data_validation,  # Temporal coverage, gaps, freshness, duplicates
  plan_quality_control,
  plan_wave_analysis,
  plan_joint_analysis,  # Joint distributions between buoys (issue #13)
  plan_spatial_extreme_values,  # H1 extremal dependence + max-stable (spatial EVT)
  plan_dashboard,
  plan_dashboard_vignette,  # Pre-computed display data for dashboard_static.qmd
  plan_wave_vignette,  # Pre-computed display data for wave_analysis.qmd
  plan_quiz,  # Problem-audit quiz page: questions computed from wave_vignette_* targets
  plan_api,  # Static JSON API at docs/api/v1/ (issue #32)
  plan_doc_examples,
  plan_dashboard_captions,
  plan_telemetry,
  plan_evidence,  # Claude session evidence and verification logs
  plan_predictions,  # Prediction calibration tracking (Brier scores, reliability)
  plan_vignettes,  # MANDATORY: All vignettes rendered via targets for reproducibility
  plan_pkgctx,  # LLM context files via pkgctx (https://github.com/b-rodrigues/pkgctx)
  plan_qa_gates,  # MANDATORY: Adversarial QA, quality gates, coverage (cannot be skipped)
  plan_nix_sync,  # DESCRIPTION/default.nix drift detection
  plan_email_report,  # Weekly email summary via Gmail
  plan_storm_alert,  # Daily storm forecast alerts via Open-Meteo + Gmail
  plan_pkgdown()       # pkgdown site build + stage docs/
)
