# Changelog

## 2026-12-25

### Completed
- Unfreeze the public data ([#105](https://github.com/JohnGavin/irishbuoys/issues/105), [#106](https://github.com/JohnGavin/irishbuoys/issues/106), partly). The live `api/v1/latest.json` and Parquet download had stopped at 2026-06-22 because targets that read the database had no data dependency, so they were never rebuilt.
- New target `data_version` (per-station row count and newest time, exported helper `compute_data_version()`); every target that reads the database now depends on it (33 targets; a test over the pipeline graph fails when one does not). Targets that read outside sources (`telemetry_github_activity`, `api_stations`, `latest_erddap_timestamp`, `stations`) refresh on every run, `recent_data` once a day.
- `telemetry_github_activity` counted issues and PRs with `per_page = 1` and `length()`, so it always said 1; it now reads `total_count` from the search API and returns NA with a warning when the call fails.
- One definition of "usable" quality flag (`qc_usable_flags`, `qc_is_usable()`, `qc_filter_usable()`, `qc_status()`, `qc_summary()`): flags 0 (not checked) and 1 (good) are usable, 9 (missing) and NA are not. Flag 0 is no longer called "good": reports show good, not checked and missing separately. Every row of the seed Parquet has flag 0, so the old `qc_flag = 1` filters had been dropping all of it. README, vignette snippets and docs examples updated.
- `save_api_files` is a `format = "file"` target (value: the paths; `api_files_summary` keeps the size table). New pre-upload check `check_api_outputs()` / `scripts/check_api_outputs.R`: every API file must exist and be valid JSON, and `latest.json` and the Parquet must not be older than the database's newest usable observation (exit 1 fail, 3 could not compare). It runs in `data-update.yml` before the site artifact is uploaded.
- `data-update.yml`: dry-run mode (`dry_run` input, and always on any ref other than `main`; no Gmail secrets, no commit or push, no Hugging Face, no deploy, no issue; the site is still built and uploaded as an artifact); the CI no longer commits the Parquet (the June file stays tracked as the fixed seed, refreshed by hand); the Hugging Face push is its own job (`push-huggingface`), fails loudly and opens or updates an issue labelled `hf-sync`.
- New workflow `r-tests.yml` runs `devtools::test()` on every pull request (read-only token, no secrets).
- `data-freshness-check.yml` also watches the live `latest.json`, the live Parquet and the Hugging Face copy, each with its own `stale-*` and `check-failed-*` labels (`scripts/gh_issue_for_label.sh`, `scripts/freshness_classify.sh`). Limit 96 h: the schedule is every second day (72 h across some month ends) plus about 10 h of ERDDAP lag.

### Known Limitations
- Not fully resolved: #105 and #106 stay open until a run on `main` has published fresh data and the freshness issues have closed. The seed Parquet (June) is still the bootstrap; each run replays everything since it from ERDDAP.
- `data_version` sees added rows and new newest times, not in-place revisions of existing rows.
- Storm-forecast targets are not refreshed by the new dependency: refreshing them would make `data-update.yml` send duplicate storm emails. `storm-alert.yml` still passes the Gmail secrets at job level; not changed here.
- Why `telemetry_github_activity` once failed with "Invalid GitHub PAT format" was not diagnosed.
- `generate_api_latest()` prints a dbplyr note ("ORDER BY is ignored in subqueries"); the result is correct.
- `generate_and_send_summary()` and the storm send functions still read the Gmail variables directly; only the pipeline targets use the dry-run helpers.
- The Hugging Face push previously may never have run (its `if` read a variable defined in its own step); the first run of the new job is the first real test. The freshness checks have not run on GitHub yet.
- The Parquet freshness check uses the file's Last-Modified (deploy time), a light proxy; the pre-upload check is what proves the content.
- Not run here: `devtools::check()` (see the PR).

## 2026-11-21

### Completed
- Palettes ([#116](https://github.com/JohnGavin/irishbuoys/issues/116), PR A): one palette home `R/palettes.R` with presets `okabe_ito` (new default), `viridis` and `classic` (the previous look); `ib_palette()`, `ib_group_colors()`, `ib_alpha()`.
- Every `create_plot_*()` takes `palette =` and draws only palette colours; every plotly figure carries a per-figure preset dropdown (`add_palette_menu()`). The 5 per-station rogue tabs and 3 random-forest figures of `wave_analysis.qmd` moved into `create_plot_rogue_station()` and `create_plot_rf_*()`.
- `dashboard_static.qmd` dygraph and ggplot colours come from `R/palettes.R`.
- Wind and gust labels corrected from "m/s" to "kn" (the data are in knots).
- `_quarto.yml`: dark-contrast post-render step through `scripts/quarto_post_render_contrast.sh`, which skips with a message when the global script is absent (GitHub Actions).
- Test that scans `R/plot_functions.R` and the R chunks of the deployed pages for colour literals, with an allow-list that states a reason per entry.

### Known Limitations
- The `classic` preset uses one station colour set (the by-station plots' Set1 colours); the per-station tabs previously used a second set.
- `create_plot_stl()` is a ggplot2 figure, so it takes `palette =` but has no in-browser menu.
- Beaufort class breaks in `create_plot_wind_beaufort()` and the Beaufort table in `wave_analysis.qmd` are m/s values applied to knots; not changed here.
- Wind-category labels in `R/tar_plans/plan_wave_analysis.R` and bounds labels in `R/validation.R` still say "m/s".

## 2026-10-26

### Completed
- Added `inst/scripts/preview_weekly_email.R` (helpers in `R/email_preview.R`, tests in `tests/testthat/test-email-preview.R`) to preview the weekly email from fresh data. The local `inst/extdata/irish_buoys.duckdb` is git-ignored and was about 7 months old, so it cannot be used. The committed `dashboard_buoy_data.rds` is fresh (latest 2026-10-26 14:00 UTC) but has no `qc_flag` column, which `generate_weekly_summary()` filters on, so it cannot stand in either. The script therefore fetches the last 21 days from the public ERDDAP (Environmental Research Division's Data Access Program) service into a temporary database via the existing `incremental_update()`.
- The script prints the latest timestamp and age per station, refuses (exit 1) through the unchanged `validate_email_freshness()`, has no bypass flag and never sends email.
- Weekly email: replaced the mixed `Value` table by one table per event type (High Waves, Storm Winds, Rogue Waves), unit in every header, header links to the dashboard definitions, rogue rows show Hs and the ratio (irishbuoys#110, #109)
- Removed the silent halving: every event up to a cap (`.email_max_events_per_table`, 20) with a "showing N of M" line; full UTC timestamps
- Thresholds, units, cap and dashboard URLs now have one home each (`.email_rules`, `.email_max_events_per_table`, `.dashboard_targets` in `R/email_summary.R`)

### Known Limitations
- The dashboard has no last-week-only event tables; email links go to the closest page-level sections (full history)
- Existing `[Variable Definitions](#variable-definitions)` links in `vignettes/dashboard_static.qmd` have no matching anchor on the live page (inner tab); the email links to the page-level `#reference` anchor instead
- The dashboard definitions do not state the 8 m / 48 kn thresholds yet
- `generate_weekly_summary()` computes staleness only from the last 7 days, and `validate_email_freshness()` ignores `NA` ages, so a database with no rows in that window passes the guard (falsified: with the new pre-check removed, a 30-day-old fixture rendered). The preview script adds its own pre-check; the guard itself is untouched.
- Station M4 returned no rows from ERDDAP in the 21-day window on 2026-10-26 and shows as offline in the preview.

## 2026-05-06

### Completed
- Migrated HuggingFace dataset from `dsfefvx/irish-buoy-network` to `JohnGavin/irish-buoy-network`
- Updated 4 code files: `R/huggingface.R`, `tests/testthat/test-huggingface.R`, `tests/testthat/_snaps/huggingface.md`, `.github/workflows/data-update.yml`
- Verified CI push to new HF repo works (run `25433685681`)
- Closes #87

### Failed Approaches
- None

### Known Limitations
- Old `dsfefvx/irish-buoy-network` dataset still exists (stale mirror) — can be deleted manually

## 2026-05-04

### Completed
- Updated CHANGELOG 2026-04-24 entry: moved resolved items from Known Limitations to Completed
- Documented 5 untracked rendered docs (`docs/vignettes/dashboard_perspective*`, `storm_oct2020*`, `_extensions/`) — local render artifacts, not for commit
- Tabulated HuggingFace #71 pros/cons; identified `dsfefvx` account ownership fragmentation
- Created cross-linked issues for HF account migration: irishbuoys#87, historical#83

### Failed Approaches
- None

### Known Limitations
- 5 untracked rendered docs (~13MB) in `docs/` — recommend `.gitignore` + delete (see session notes)
- HF datasets hosted under `dsfefvx` account, not `JohnGavin` — tracked in #87
- Plan file `noble-humming-charm.md` still exists but #71 is closed — can be deleted

## 2026-04-24

### Completed
- Fixed stale comment in `data-update.yml`: cron is daily at 06:00 UTC, not "every 6 hours"
- Diagnosed double "LLM Usage Report" emails: caused by `llmtelemetry` `daily-report.yaml` having a `push` trigger — two pushes to main = two emails
- Fixed `llmtelemetry/daily-report.yaml`: removed `push: branches: [main]` trigger (commit `1e3a688`)
- Fixed stale comment in `storm-alert.yml` line 8: "next 6-hourly run" → "next daily run" (commit `ce844ca`)

### Failed Approaches
- None

### Known Limitations
- None

## 2026-04-22

### Completed
- Fixed CI pipeline broken for 3 consecutive days (April 19-21): `if (row$coverage_pct >= 90)` crashed with "missing value where TRUE/FALSE needed" when `coverage_pct` was NaN
- Root cause: PR #84 added canonical station left-join but NaN propagated from `0/0` division when `expected_hours` was zero
- Fix: wrapped all `coverage_pct` comparisons with `isTRUE()` in `create_email_summary()`, added `expected_hours` validation in `compute_data_coverage()`
- Added `withCallingHandlers` traceback capture to `email_html` target for future debugging
- Updated 2 adversarial tests expecting 0 rows → 5 rows (canonical station left-join from PR #84)
- Commit `ac00013` pushed to main

### Failed Approaches
- None this session

### Accuracy / Metrics
- Tests: 133 passing, 0 failures, 4 warnings (expected from adversarial edge-case inputs)

### Known Limitations
- `default.nix` still lacks shellHook fix for nested shell R_LIBS_SITE contamination (local-only, not blocking CI)
- Next CI run needed to confirm fix works in production (can trigger: `gh -R JohnGavin/irishbuoys workflow run data-update.yml`)
- Untracked rendered docs in `docs/` (dashboard_perspective, storm_oct2020, _extensions/) — not committed

## 2026-04-10

### Completed
- `dv_station_completeness` downgraded from `cli_abort` to `cli_warn` — offline buoys no longer crash the pipeline. This was the root cause of both local run failures and likely `data-update.yml` CI failures
- First successful end-to-end run of `R/dev/local_pipeline_run.R` (permanent reproducible script from 2026-04-09)
- Fresh data through 2026-04-10 14:00 UTC deployed to GH Pages
- P(Hmax>10m) and P(Hmax>15m) thresholds added to storm-alert email forecast wave table (commit `7e8bd13`)
- Issue #68 opened: higher-value snapshot tests (phases 2-5)

### Failed Approaches
- None this session

### Accuracy / Metrics
- M6 storm forecast (2026-04-11 18:00): peak Hs 11.0 m, P(>10m) ≈ 100%, P(>15m) 97%, P(>20m) 8.6%, P(>25m) 0.07%
- `local_pipeline_run.R` total runtime: ~22 min (fetch + tar_make + 4 vignettes + copy)
- Pages deploy: 40s

### Known Limitations
- M4 buoy still offline (12 days, since 2026-03-29)
- `data-update.yml` CI untested after the `dv_station_completeness` fix — should now succeed but needs verification on next scheduled run
- `pkgdown_build` target still fails inside tar_make (quarto/pkgdown `--output-dir` integration quirk) — excluded from local runs, does not affect data refresh or Pages deploy

## 2026-04-08 / 2026-04-09

### Completed
- Local pipeline runs: fresh ERDDAP data through 2026-04-09 11:00 UTC, deployed to GH Pages twice
- Option C: forecast rogue-wave risk via Open-Meteo Marine API (DWD EWAM/GWAM). New functions: `fetch_open_meteo_marine()`, `fetch_all_marine_forecasts()`, `p_hmax_exceedance()` (Forristall 1978), `summarise_forecast_rogue_risk()`. Wired into storm-alert email as "Forecast Wave Conditions" section with 4 thresholds (10/15/20/25 m)
- Option E: obs-age confidence decay. New functions: `compute_obs_confidence()`, `obs_status_label()`, `widen_ci()`. `dash_vignette_scalars` now exposes per-station freshness, median-based global confidence, status label/colour
- Storm-alert email: base font 18px, lead-time caveat footnote citing Open-Meteo/ECMWF IFS source and day 1-2 vs day 5+ skill
- Snapshot tests: 0.4% → 34.0% ratio. Every file ≥30%. 235 new signature-lock snapshots via 3 automated passes. `helper-snapshot.R` infrastructure
- pkgdown reference index updated for 7 new exports (was silently breaking local tar_make)
- `_targets.R:69` drive-by fix: missing comma after `plan_storm_alert` breaking parse() since `plan_pkgdown()` was added
- `R/dev/local_pipeline_run.R`: permanent reproducible script replacing ad-hoc `/tmp` scripts
- Issue #67: ensemble forecast upgrade (Option D) — tracked, not started
- Issue #68: higher-value snapshot tests (phases 2-5) — tracked, not started

### Failed Approaches
- `tidyselect::matches("^dv_station_completeness$")` inside `tar_make(names = !...)` did not exclude the target. Workaround: bump `LOOKBACK_DAYS_VALIDATION` temporarily (7 → 14) so M4's 10-day outage didn't abort. Revert before committing
- `Rscript -e "...!..."` in bash double-quotes triggers history expansion. Workaround: write R code to a file and `Rscript /path/to/file.R`. Now permanent at `R/dev/local_pipeline_run.R`
- `pkgdown_build` target aborts inside `tar_make()` because `pkgdown::build_site()` calls `quarto render` with different `--output-dir` args than standalone `quarto render`. Workaround: exclude `pkgdown_*` from local data-refresh runs; pkgdown site build is presentation, not a quality gate
- Nested nix-shell segfault from R_LIBS_SITE contamination (570 paths from outer impure shell). Fix: `env -u R_LIBS_SITE -u R_LIBS_USER -u R_LIBS` wrapper

### Accuracy / Metrics
- Storm-alert tests: 27 → 40 blocks (PASS 96/96)
- Obs-confidence tests: 13 → 20 blocks (PASS 34/34)
- Snapshot ratio: 0.4% → 34.0% (2 → 237 snapshots, 463 → 698 test_that blocks)
- New exported functions: 10
- Live M6 storm forecast: peak Hs 11.0 m → P(>10m) ≈ 100%, P(>15m) 97%, P(>20m) 8.6%, P(>25m) 0.07%

### Known Limitations
- `data-update.yml` CI still broken — every data refresh requires local run + push
- M4 buoy offline since 2026-03-29 — real outage, not our bug. `dv_station_completeness` aborts with 7-day lookback; needs temp bump for every local run until M4 is back
- Forecast rogue probabilities are deterministic single-point (no ensemble spread). Tracked in #67
- Snapshot coverage is 34% signature locks only. Higher-value snapshots (email HTML, CLI messages, error paths, tibble structure, plot labels) tracked in #68
- `pkgdown_build` target fails inside tar_make() due to quarto/pkgdown integration quirk with `--output-dir`
