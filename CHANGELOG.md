# Changelog

## 2026-12-25 (published numbers)

### Completed
- Beaufort (#118): one scale in knots, `knots_to_beaufort()`; the rogue-wave plot used m/s edges on knot data. A missing wind speed stays missing (it was class 12). Wind labels that said m/s say kn. New export `beaufort_scale_table()`.
- Weekly email: the station block says "Peak significant wave height (Hs)" and shows the highest single wave as a separate "Highest single wave (Hmax)" line (#114).
- Sensor faults (#114): `flag_wave_faults()` marks whole fault episodes at one station (Hmax/Hs above 3, Hmax of 0 or below Hs, or Hs and period unchanged for 6 hours, plus the hours between and 1 hour either side). One constants set, `.wave_fault_rules`, replaces the separate 1-3 rules. Marked rows are left out of rogue-wave counts, Hmax return levels, records and the weekly anomaly list, never deleted (`mask_faulty_hmax()` keeps `hmax_raw`). The number left out is stated in the email, `detect_rogue_waves()`, `analyze_rogue_statistics()` and the wave and dashboard vignettes. New exports: `flag_wave_faults()`, `mask_faulty_hmax()`, `summarise_wave_faults()`.
- Storm alert (#115): the threshold is Beaufort 10 (48 kn) of sustained wind, set in one place (`.storm_alert_default_threshold_kn`). The email heading, Beaufort wording, Hours column and schedule line follow it. The email no longer says gusts trigger the alert; gusts are shown for information. `storm-alert.yml` no longer sets its own threshold.
- Email freshness guard (#113): each station's age is taken from its newest observation over all time; a station with none is stale; the email is refused when more than half of the stations are stale. The email lists stations that stopped reporting (computed from the data). A refusal blocks the email only: `email_sent` returns status `blocked_stale` and the pipeline and site still build.
- Station lags count hours: `cross_correlation_stations()` puts both stations on a full hourly grid, correlates the hour pairs present at both, reports the pairs behind each lag and refuses a lag with fewer than 720 (30 days of hourly readings). Before, the gaps were removed and a lag counted rows.
- One sign for a lag: positive when the first station leads, documented in `cross_correlation_stations()` and shown on the page and in the API from one text. Every non-zero `optimal_lag` in `spatial.json` and `correlations.json` changes sign. The M6 models were fitted with the lag reversed; in-sample R² on the committed data is now 0.31 (M2), 0.77 (M3), 0.74 (M4) and 0.45 (M5), from 0.30, 0.57, 0.52 and 0.37.
- Annual change is estimated within station and calendar month, on whole years only (at least 70% of the hours in at least 10 months), with an interval from the scatter of the years. A trend is published only from 10 whole years. The committed data have 7, so `trend_per_decade`, `p_value` and `r_squared` are `null`. In their place: wave height -0.19 m per decade (95% interval -0.80 to +0.42), wind speed -0.17 kn per decade (-2.53 to +2.19). With data to 25 December 2026, which is what the site will publish, there are 8 whole years: -0.04 m (-0.52 to +0.44) and +0.57 kn (-1.56 to +2.69), still no trend. The former -0.14 m and +0.95 kn per decade followed which stations reported and how much of the current year had passed.
- `mann_kendall_test()` uses one value per whole year and an exact p-value. On hourly readings it reported "increasing" or "decreasing" for nearly every station.
- API: `trends.json` and `seasonal.json` add `note`, `trend_supported`, `estimate_per_decade`, `ci_low`, `ci_high`, `conf_level`, `n_years`, `first_year`, `last_year`; `seasonal.json` adds `year_effects`, and `n_stations` and `n_whole_stations` in `annual_stats`; station pairs add `n_pairs_optimal`; `methods.json` adds `annual_trend`, and the sign and pair minimum of lags. `trend_direction` is now "increasing", "decreasing", "not established" or "insufficient data"; "no trend" is gone.
- Page sentences about lags, M6 fits and annual change are written from pipeline values; a test fails on a typed figure there.

### Known Limitations
- The whole years 2019 and 2020 rest on two stations and one station, and count as much as the later years.
- The trend interval assumes that one year's scatter does not carry over to the next. Seven years cannot test that.
- The R² of the M6 fits is in-sample; no held-out forecast was scored.
- Not changed: `decompose_stl()`, `compute_acf_summary()` and `prepare_wave_features()` still count rows, so gaps shift their daily cycle and lags.
- `flag_wave_faults()` limits (ratio 3, 6 unchanged hours, 3 hour merge, 1 hour margin) are conventions of this package, not published limits.
- Version 0.4.0 is provisional; adjust at rebase.

## 2026-12-25

### Completed
- Second review, item 1 and 2: the expected-lag table from M6 gave travel times to M5 and M2 although Ireland lies on both lines. Distances are now called straight-line distances, and a pair whose line crosses land gets "no direct path (land between)" instead of a lag. Land is read from data: `inst/scripts/build_station_snapshot.R` samples EMODnet Bathymetry along the great-circle line of each of the ten station pairs and writes `inst/extdata/station_paths.csv` (verdict, number of samples and land samples, highest elevation, the source URL and fetch date). A pair whose profile could not be fetched, has missing or too few samples, or was fetched for other station positions than the current snapshot, is "unknown" with its own text, never "clear". Result for the current positions: M6 to M3 and M4 clear (14.9 and 15.6 hours at T = 10 s; 9.9 and 10.4 hours at T = 15 s); M6 to M5 and M2 cross land.
- One speed for a lag: the pair table (`analyze_station_pairs()`, `expected_lag`) used 30 km/h while the M6 table used 28.1 km/h. Both now use `swell_group_velocity()` (T = 10 s, 28.1 km/h; the periods are `swell_periods_s`); `expected_lag` is `NA` where the line crosses land, and two columns are added, `sea_path` and `expected_lag_text`. The API `methods` endpoint no longer says "~30 km/h". The sentence "over several hours" is now derived (`expected_lag_summary()`), and `expected_lag_note()` no longer shows `g*T/(4*pi)` with asterisks that rendered as italics.
- Second review, item 3, `storm_oct2020.qmd`: peaks come from readings in which Hmax and Hs agree (both above 0, Hmax between 1 and 3 times Hs); each station shows its number of valid readings, and a station with fewer than 50% valid readings is shown as "too few readings" with no peak (M2 33 of 96; M5 40 of 96: three readings on a stuck Hs of 1.172 m, among them the 16.406 m Hmax, are excluded). M6's peak time (28 October 03:00 UTC, not about 06:00), its pressure fall (1005.5 to 979.9 hPa in 32 hours, not 1010 to 975 hPa in 18) and the wave heights in the text are computed from the data. The plotted Hmax uses the same valid readings. The title no longer says Storm Eowyn (a January 2025 storm): it is "October 2020 storm"; the name of the storm was not verified. The claim "the highest in the network's history" is gone: it was not checked against anything.
- Station positions ([#98](https://github.com/JohnGavin/irishbuoys/issues/98)): `get_station_info()` no longer holds typed coordinates. Positions and depths for M2-M6 are read from one committed file, `inst/extdata/station_snapshot.csv`, which `inst/scripts/build_station_snapshot.R` writes from live sources, with the fetch date and source URL on every row: positions from ERDDAP; `depth_m` from the EMODnet Bathymetry model read at the ERDDAP position (a modelled seabed depth in metres below Lowest Astronomical Tide, about 115 m grid, not a buoy measurement); NDBC's own depth, position and place name kept as a cross-check. Reading it needs no network, so storm alerts work during an ERDDAP outage.
- The old table put M2 at the south-west coast (ERDDAP: Irish Sea, 53.48 N 5.43 W), M4 off the south-east (ERDDAP: off the north-west, 55.00 N 10.00 W) and M5 on the west (ERDDAP: off the south-east, 51.69 N 6.70 W). Storm and marine forecasts, distances, expected lags and the spatial-extremes inputs for M2, M4 and M5 used the wrong places until now.
- Depth source changed after review: NDBC's 72 m for M4 does not fit its position (EMODnet gives 116.6 m at 55.00 N 10.00 W; 72.6 m at the retired `M4-Archive` position, 54.67 N 9.07 W, so NDBC's depth and its name "Donegal Bay" probably belong to the old position). `depth_status` now compares the two depths as well as the positions: M4 is `ndbc_depth_conflicts`; M3, M5 and M6 are `ndbc_position_differs` (NDBC places them 18, 37 and 24 km away); M2 is `consistent`. Depth categories: only M4 changes (Shallow to Intermediate).
- Station areas in the storm email, dashboard table and map are now `station_area()`: the compass sector of the ERDDAP position seen from the middle of Ireland (for example "North-west of Ireland"). NDBC place names stay in their own column.
- New: `get_station_reference()`, `station_area()`, `station_depth_category()` (cut-offs 100 m and 1000 m), `station_depth_caveat()` (shown beside every displayed depth), `check_station_drift()` (snapshot vs live ERDDAP: match / differs / could_not_check; warns, never errors), `write_station_snapshot()`. Pipeline target `station_drift` runs the check every `tar_make()`.
- Pipeline: `station_snapshot_file` (a `format = "file"` target) is a dependency of every target that reads station positions, depths or names, so editing the CSV makes them out of date (45 targets are downstream of it; `tests/testthat/test-station-reference.R` checks it). Targets `station_depth_note`, `m6_expected_lag_table` and `m6_expected_lag_note` feed the vignettes.
- `wave_analysis.qmd`: the table of expected lags from M6 was typed and wrong (M5 200 km against 641 km computed, M2 420 against 696, M3 380 against 418, M4 580 against 440). It is now computed from `station_distances`, nearest station first. The old lags also used 15.6 m/s, which is the phase speed; the deep-water group velocity `g*T/(4*pi)` is half of it (7.8 m/s for T = 10 s), so the expected lags are about double the old ones.
- `storm_oct2020.qmd`: the typed claim "M3 and M4 peaked 6-12 hours later" was wrong (M3 peaked 2 hours before M6, M4 7 hours after); the peak lags are now computed from the data.
- `dashboard_static.qmd` no longer carries its own station table: the table and caption are targets built from the snapshot. README station list is one list again. Test labels for the M2 position corrected.
- Tests that fail on a wrong depth, status or name: independent reference values per station, status recomputed from the stored numbers, and a scan of the documents for typed distances and lags (each with a positive control).

### Known Limitations
- `get_station_info()$distance_km` (distance from shore) is now `NA`: its old values were unsourced and no published source gives it.
- The station pairs of the copula ring and the propagation test were chosen on the wrong map; not changed here (later PR). Published results that used M2, M4 or M5 positions or distances change when the pipeline is next run.
- The EMODnet depth is a modelled grid value: near a steep slope it can differ from the true depth under the buoy by more than its cell size.
- Rendering: the reviewer rendered the vignettes (the first draft of this entry wrongly said they were not rendered). After the second review `wave_analysis.qmd` and `storm_oct2020.qmd` were rendered again in a scratch copy with a rebuilt pipeline store; `dashboard_static.qmd` was not changed in that round and was not rendered again.
- The second review's cases that are not fixed here: the opposite lag sign of `cross_correlation_stations()` and `predict_station_lagged()`, gap handling in `ccf()`, the propagation and copula station pairs, storm thresholds and Beaufort classes.
- The land check treats any EMODnet sample at or above 0 m (above Lowest Astronomical Tide) as land, so intertidal ground counts as land. The M2-M5 line has 17 of 1000 samples above 0 m (highest 4.5 m), so it may cross only intertidal ground; its "land" verdict, which gives it no expected lag, is the least certain of the ten.
- Version 0.3.1 is provisional: another PR takes 0.3.0; adjust at rebase.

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
