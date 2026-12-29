# Changelog

## 2026-12-29 (session notes)

### Completed
- Merged #131, #136 and #135; closed #124, #125, #126, #128 and #129, which they replace. The entries below describe the changes.

### Failed Approaches
- Waiting for the scheduled update to publish the merged work: on 27 and 29 December GitHub's servers (centralus, eastus2) timed out before connecting to ERDDAP, 3 of 3 attempts each, while the server answered a connection from outside GitHub. The update was skipped and the run was still green ([#133](https://github.com/JohnGavin/irishbuoys/issues/133)).

### Accuracy / Metrics
- Test suite of the page-check branch before its merge: 4,605 passed, 0 failed, 13 skipped (local); `r-tests` passed on GitHub.

### Known Limitations
- The website still shows the site published on 23 December. The page check has not had a real run.

## 2026-12-26 (page scan)

### Completed
- The rendered pages are read as a visitor sees them before every deploy ([#105](https://github.com/JohnGavin/irishbuoys/issues/105)): `scan_pages()`, `scripts/scan_pages.R`, step "Scan the rendered pages" of `data-update.yml`. It reads the page text and the data inside tables and charts, and looks for error text, results that were not built, NA/NaN/NULL/Inf/N/A in place of a value, empty tables, columns and charts, raw R output, missing pages, scripts and files, captions with a fixed colour, and a stated data period more than a day off the newest observation in `latest.json`. Outcomes: pass (exit 0), fail (1), could not decide (3).
- New data does not wait for a broken page. When the landing page, the dashboard or the wave analysis is missing, shows an R error or an unbuilt result, lacks a script or has blank charts, its last good copy takes its place, with a note at the top that gives its age, and the new data files and the other pages are deployed. The copy comes from the published site: every deploy writes `page_versions.json` (which core pages are good, when they were built, and a checksum of each file), and a copy is used only when it is complete, unchanged and passes the scan itself (`R/page_restore.R`). Without such a copy the site is held back; that is so on the first run, because today's site has no such record.
- Any other fault, and a scan that could not decide or did not finish, is deployed and reported. The job `page-scan-alert` has a label per outcome (`page-scan`, `page-older-version`, `site-held-back`, `page-scan-unfinished`), so that a serious one is not silent after a minor one on the same day, and closes an issue when a later scan disproves it. It is red for all but the first, and it also reports when the update job failed or was stopped at the scan. A dry run opens no issue and turns red itself. The scan step stops after 10 minutes.
- When something could not be checked, `page-scan-unfinished` is raised and the job is red, also beside minor faults or an older page. The scan says so in an output of its own (`unchecked`); before, it was looked up in the report, which is cut off after 40 lines.
- The rendered pages are moved from `docs/vignettes/` to `docs/articles/`, no longer copied: all of `docs/` is published, so a broken page still went out at its old address. A small redirect page stays at each old address and keeps `?query` and `#anchor`. The scan now reads every page of the site, wherever it is, and reports those not in its list.
- Fetching good copies has one limit of 5 minutes for all files; after that the site is held back, with that reason. The scan writes its answer to a file, always as a whole, and a step of its own publishes it, so a scan that is killed cannot let a page through that it already knows to be broken.
- `page_versions.json`: a core page that could not be checked is not recorded as good (its earlier record stays), and a record with an impossible or future date is refused. A published site that does not answer is no longer called a site without a record.
- `Error: 2 targets failed` counts as an error; `Error: 0.12 m`, a chart label, still does not.
- Charts and tables: data that is not valid JSON or is missing from the page is a fault that counts as a broken page (blanking 34 of the dashboard's 35 charts and tables passed as "could not decide"). A chart whose values are all missing is empty even when its time axis is there. A chart or table over the whole period that ends more than a day off the newest observation is reported.
- Only error messages of R and notes about unbuilt results count as errors. A sentence such as "Station data not available for M4 since 3 December" is reported and stops nothing.
- A page that is not in `page_scan_pages()` is scanned and reported as not in the list. A page whose tables are filled by its own script takes one line there, with the id of its data element, which must then hold valid data.
- Website monitor (`website-freshness-check.yml`): it said nothing while any issue labelled `website-stale` was open, so issue #97 had muted it since July. It now uses `freshness_monitor.sh`, like the data monitor: at most one comment a day, a label of its own when the page cannot be read (`check-failed-website`), and its issue is closed when the page is fresh again. The limit is 96 hours instead of 48, which the two-day schedule passed also when all was well.
- Texts that only look like faults are in `inst/page_scan/allow.tsv`; a row without a reason, or for a whole page or rule, is refused.
- "Invalid GitHub PAT format" on the telemetry page: `gh` 1.5.0 refuses tokens longer than 251 characters, and the tokens of GitHub Actions became longer in 2026 (r-lib/gh#231), so every call failed before it was sent. `github_get()` passes the token on without that check, and turns off the disk cache of `gh`, which stored the token with each reply. When GitHub cannot be asked, the page says so in a sentence, and the scan reports it. `data-update.yml` may now read issues, pull requests and workflow runs.
- "NA seconds" on the telemetry page: a target may not read the metadata of the pipeline it runs in, and that error was swallowed. The page now reads the metadata after the run (`pipeline_run_metrics()`), for the targets of the present pipeline only (the store also remembers deleted ones); five targets that could never work are gone.
- Telemetry: the stated period comes from the data (it always ended today); sections that need log files the build server does not have say so.
- Table captions were white on a white page. They now follow the page in light and dark mode, and tables opened full screen have a white background. A test over the sources and a rule of the scan catch a fixed caption colour.
- Hover texts say "no usable reading" where they said "NA kn" or "NA m" (1,937 points in three charts of the wave analysis).

### Known Limitations
- The scan does not run the page's scripts: a picture that is drawn but wrong, a fault that only appears in the browser, and colours in separate style files go unseen.
- The chart of a single buoy that ends too early is not noticed, because a silent buoy looks the same.
- A run whose scan crashed publishes no record of good pages, so a page that is broken in the very next run has no copy to fall back on. The same holds for a page that could not be checked: its earlier record is kept, but the files it describes were replaced, so the checksums no longer fit and the site is held back.
- The commit counts of the telemetry page are too low in CI, because the checkout there holds only the newest commit. Not changed.
- In dark mode the buttons, search label and page numbers of the telemetry tables are hard to read. Not changed.

## 2026-12-26 (explore the waves)

### Completed
- New page `vignettes/explore_waves.qmd`, "Explore the Waves", linked first on the landing page, in the Dashboards menu and in the README, and rendered and moved by `data-update.yml` like the other pages. About 2 MB with its libraries; it works from a file, by keyboard and at phone width.
- Part 1, a calculator: the most likely highest wave of a steady sea, the chance of a wave above a chosen height, and the chance of a rogue wave. It runs in the browser (`inst/explorer/model.js`) with the parameters of `p_hmax_exceedance()`, passed on from R. A test runs the page's own script in the V8 engine against that function, slider ends included. New export `most_likely_hmax()`.
- Part 2, a map and the last year of hourly waves and wind at one buoy, with a range slider that starts at the last 3 months. Hours without a reading are gaps, never joined by a line. Suspected sensor faults are left out and counted. The charts use dygraphs, which the site already had.
- Part 3, the calculator against the buoys: new export `compare_hmax_with_model()` counts how often the measured highest wave falls in the range that should hold 80% of them. With data to 26 December 2026 it does in 76% of the hours of either type of record, but the older type is lower than the range in 19% and higher in 5%, and the newer type lower in 1% and higher in 23% (10% each expected).
- `maps` (coastline), `V8` and `xml2` (tests) are in Suggests, in `default.R` and, by running it, in `default.nix`.
- After review: the mean-period slider covers every recorded period (it stopped at 13 s, and 46 readings are longer). "Not for safety decisions" stands directly under the result, with the chance of a wave above the most likely one and how often the newer buoy records run higher than the model. "About 1 in N" is shown only below 10%. Without the chart library the rest of the page works and a message stands where the charts would be.
- The calculator's two chances agree. "The chance of a higher one" was for the exact most likely height and is now for the height as shown, so it equals the chance given for the same height on the slider (it could say 60% beside 62%). Tested over all slider settings.
- A buoy that reports off the full hour is no longer called silent. Its readings stand in the hour they were taken in, with their true time in the text and the table; an hour without a reading stays a gap, and a second reading in an hour is dropped with a warning. The committed data have no such readings.
- Version 0.5.0.
- Record length: ERDDAP states 17.5 minutes for `WaveHeight` and `WavePeriod` and nothing for `Hmax`, so the page calls it an assumption and repeats the comparison for 30 and 60 minutes (`compare_hmax_with_model(duration_s = )`). With data to 26 December 2026 the newer type is lower / higher than the range in 1% / 23% of the hours at 17.5 minutes, 5% / 15% at 30 and 22% / 8% at 60; the older type in 19% / 5%, 40% / 3% and 66% / 1%.

### Known Limitations
- The comparison cannot say whether the model, the instrument or the assumed record length of 17.5 minutes is off.
- The theme's font comes from Google Fonts, as on the other pages; without a network the page falls back to a system font.

## 2026-12-26 (published numbers)

Figures are for the committed data (January 2019 to June 2026) unless a date is given.

### Completed
- Two types of wave record. The way the buoys measure or process waves changed, mostly on 21 November 2022 at 13:00 UTC, and the newer type gives a higher Hmax for the same sea. For 47 hours at M6 ERDDAP holds one record of each type with the same wind: Hs 1% higher, wave period the same, Hmax 14% higher. The middle value of Hmax/Hs is 1.44 in the older type and 1.61 in the newer; per station and quarter it is 1.40 to 1.50 in the older type and 1.58 to 1.64 in the newer, without overlap. Of the 1,642 rogue waves, 172 are in 67,083 hours of the older type (0.26%), 1,425 in 73,932 hours of the newer (1.93%) and 45 in 1,760 hours of unclear type. The total and the rogue-wave rule are unchanged. Which instrument was used is not known.
- The type is read from the peak period (`tp`), not from Hmax/Hs, which would be circular: the newer type reports `tp` only at 42 values. `derive_wave_record_periods()` dates the changes to the hour, `inst/scripts/build_wave_record_periods.R` writes `inst/extdata/wave_record_periods.csv` (32 periods), and `label_wave_record_type()` labels readings. The last period of a station is open. The target `wave_record_type_check` (`check_wave_record_type()`) warns when the last 14 days no longer fit it, and the analysis page prints the result. With a table made from the June data it warns about M5, which went over to the newer type on 27 July 2026.
- The split (rogue waves, eligible hours, rate) is on the analysis page, in the captions and notes of the dashboard, telemetry and the API page, and in `rogue-waves.json` (new keys `caution`, `record_type_totals`, `by_record_type`, `record_type_periods`, and `wave_record_type` per event). Hmax return levels, the exceedance plots and the propagation test carry a caution; they were not refitted. The weekly email gives no total or comparison of rogue waves and is unchanged. The paired hours are in `inst/extdata/wave_record_pairs.csv`, fetched by `inst/scripts/fetch_wave_record_pairs.R`.
- Beaufort (#118): one scale in knots, `knots_to_beaufort()`; the rogue-wave plot used m/s edges on knot data. A missing wind speed stays missing (it was class 12). Wind labels that said m/s say kn. New export `beaufort_scale_table()`.
- One definition of a rogue wave (#114), `rogue_wave_rule()`: Hmax above 2 times Hs, Hs at least 2 m, suspected sensor faults left out. `is_rogue_wave()` applies it and `rogue_wave_rule_text()` puts it in words; the pages, the API, telemetry, the quality report and the weekly email all use it, on rows with a usable quality flag (`qc_filter_usable()`). The count is 1,642 everywhere. The dashboard table gave 3,830 because it took any Hs above 0; `rogue_waves` and `telemetry_rogue_frequency` did the same. `test-one-rogue-count.R` compares 12 published counts on one fixture.
- Sensor faults (#114): `flag_wave_faults()` marks whole fault episodes at one station: Hmax/Hs above 3, Hmax more than one reporting step (0.16 m) below Hs or Hmax of 0, each with Hs of 0.5 m or more, or a wave record repeated unchanged, plus the hours between and 1 hour either side. A repeat is found after 2 hours when at least three of peak period, mean direction, peak direction and spread are recorded (4 hours with two, 24 with none or one). `Hmax` of 0 in a calmer sea is a wave too small for the buoy, not a fault (reason `hmax_floor`, 2,104 readings), and the odd ratios that coarse steps give there are not faults either. One constants set, `.wave_fault_rules`.
- Two more kinds of false Hs passed those rules. An Hs too steep for any sea, `max_steepness` 0.1 (Hs divided by the wavelength of the mean period): 5 hours at M6 between 19 June and 19 August 2019, one of them 15.703 m between hours of 3.1 and 2.9 m, which was M6's published record. And an Hs of exactly 0: 62 hours (M3 33, M6 13, M2 10, M5 6). Both are marked hour by hour; the hours beside them stay. A jump from the neighbours is deliberately not a sign of a fault: at M5 in February 2021 the values that jump are the real ones between copies of an old record, and a test holds that. The three hours before M3's zeros in March 2026 (1.99, 0.35 and 0.12 m) go too, because there an Hmax fault runs into the zeros and the directional spread had already jumped from 50-117 to 257-290 degrees.
- `mask_wave_faults()` leaves out Hmax in an episode (2,704 readings) and Hs in 2,068 hours: 1,998 in a repeated record (the first reading of each run included although it is probably real), 62 zeros, 5 too steep and 3 of the run-down. The mean period of those hours goes with the Hs. Nothing is deleted: the recorded values stay in `hmax_raw`, `wave_height_raw` and `wave_period_raw`. `summarise_wave_faults()` counts each reason, the rogue waves among the Hmax left out (144) and calm zeros separately, and the pages show one sentence with these numbers.
- What the false Hs changed: highest Hs at M6 15.12 m on 27 October 2020 (was 15.70 m on 19 August 2019); Hs return levels at M6 for 1, 5 and 10 years 13.98, 15.32 and 15.84 m (were 14.09, 15.47 and 16.01), the 10-year 95% interval 14.53 to 17.14 m (was 14.69 to 17.34); highest summer Hs of all buoys 11.02 m (was 15.70 m); pooled 10-year level 15.8 m (was 16.7 m); M3 follows M6 by 7 hours (was 8). Rogue waves stay at 1,642.
- Wind results no longer lose the hours without a wave reading: 295,600 hours instead of 275,218.
- Exceedance captions give missing, left-out and calm-sea readings separately, without "<" and ">", which plotly dropped with the text between them.
- Bulk Parquet: four new columns, `wave_fault`, `wave_fault_reason`, `wave_stuck` and `wave_hs_fault` (Hs to be left out, for any reason), in the data dictionary; every reading stays as recorded. The browser dashboard leaves marked readings out, with a switch to show them; the Perspective page leaves them out too.
- README queries returned nothing because they asked for `qc_flag` 1; they now take 0 and 1.
- Weekly email: Hs and Hmax are labelled separately. It reads the whole wave record, so a repeated record is found after 2 rows and not 24, and its averages, peaks, high-wave list, previous week and usual values use masked Hs; the station block says how many Hs readings were left out. A station with no reading all week shows 0% coverage and a gap (it showed "NA%" and no gap), and gaps run to both ends of the week.
- Email freshness guard (#113): a station's age is that of its newest observation over all time; the email is refused when more than half of the stations are stale, here and in `generate_and_send_summary()`. A refusal stops the email only. The email names the stations that stopped reporting. `data-update.yml` checks with the same rule (`email_freshness()`), and its new job `email-alert` raises an error and one issue labelled `email-not-sent` when the email was refused or failed, and closes it after the next one that is sent.
- Storm alert (#115): the threshold is Beaufort 10 (48 kn) of sustained wind, set in one place (`.storm_alert_default_threshold_kn`); gusts are shown for information. An invalid threshold (0, negative, NA, text) gives a warning and the default. A station without a forecast is named; with no storm at the others the status is `incomplete`. A forecast older than 6 hours is not mailed (`stale_forecast`).
- `storm-alert.yml` fails for every status except `sent` and `no_storms`. With missing Gmail secrets during a storm the status is `preview` and the job stayed green. A storm starts the data update even when its email failed. Previews without credentials still work locally.
- The update schedule is worded in one place (`R/update_schedule.R`) from the cron line of `data-update.yml`: "Scheduled for every second day (odd days of the month) at 06:00 UTC, often starts several hours later". The storm email words the storm check the same way (it said "daily at 08:00 UTC"; recent checks started between 13:50 and 18:38). The dashboards, the API page and `sources.json` said every 6 hours, `api_update_schedule` said every 24 hours, and the landing page said daily.
- `return-levels.json` no longer becomes empty when there is no interval comparison (a `return(NULL)` ended the whole target), and the unit column of its table is filled.
- Station lags count hours: `cross_correlation_stations()` puts both stations on a full hourly grid, correlates the hour pairs present at both, reports the pairs behind each lag and refuses a lag with fewer than 720 (30 days of hourly readings). Before, the gaps were removed and a lag counted rows.
- One sign for a lag: positive when the first station leads, documented in `cross_correlation_stations()` and shown on the page and in the API from one text. Every non-zero `optimal_lag` in `spatial.json` and `correlations.json` changes sign. The M6 models were fitted with the lag reversed; in-sample R² is now 0.31 (M2), 0.78 (M3), 0.74 (M4) and 0.47 (M5), from 0.30, 0.57, 0.52 and 0.37.
- Annual change is estimated within station and calendar month, on whole years only (at least 70% of the hours in at least 10 months), with an interval from the scatter of the years. A trend is published only from 10 whole years. The committed data have 7, so `trend_per_decade`, `p_value` and `r_squared` are `null`. In their place: wave height -0.23 m per decade (95% interval -0.87 to +0.40), wind speed -0.00 kn per decade (-2.10 to +2.10). With data to 26 December 2026 there are 8 whole years: -0.08 m (-0.58 to +0.42) and +0.76 kn (-1.10 to +2.62), still no trend. The former -0.14 m and +0.95 kn per decade followed which stations reported and how much of the current year had passed.
- `mann_kendall_test()` uses one value per whole year and an exact p-value. On hourly readings it reported "increasing" or "decreasing" for nearly every station.
- API: `trends.json` and `seasonal.json` add `note`, `trend_supported`, `estimate_per_decade`, `ci_low`, `ci_high`, `conf_level`, `n_years`, `first_year`, `last_year`; `seasonal.json` adds `year_effects`, and `n_stations` and `n_whole_stations` in `annual_stats`; station pairs add `n_pairs_optimal`; `methods.json` adds `annual_trend`, and the sign and pair minimum of lags. `trend_direction` is now "increasing", "decreasing", "not established" or "insufficient data"; "no trend" is gone.
- Pages: shares, usual ratio ranges, counts and the sentences about lags, M6 fits and annual change come from the pipeline. `test-typed-results.R` scans whole pages against an allow-list with a reason per entry.

- Return levels of all Hmax readings were labelled "Rogue Wave"; they are now "Highest Single Wave". The API key `rogue_wave` is kept.
- `spatial_extremes.qmd` takes its numbers of replicates (250 and 1,000) from the pipeline; it said 100 and 500. `example_usage.R` lists rogue waves with `detect_rogue_waves()`, which leaves suspected faults out.
- The `update-skipped` issue says that no weekly email was sent either. The seven quality-flag topics are in `_pkgdown.yml`, and `pkgdown::check_pkgdown()` passes.

### Known Limitations
- At M5, 29 single hours that copy an old record between real readings (16 of them with Hs 1.172 m) keep their Hs: a repeat is only recognised in consecutive hours. Their Hmax is left out where it is 0.
- Hmax return levels, exceedance chances and the propagation test still mix the two types of wave record.
- A period holds the type of nearly all its readings, not of each: in 2020 up to about 1 in 10 readings of a newer period are of the older type. M4 since 18 February 2026 and M2 since 30 October 2026 are unclear, because no directional spread is recorded.
- For the 47 hours with two records at M6 the loader keeps whichever comes first; not changed.
- The whole years 2019 and 2020 rest on one or two stations and count as much as the later years; the pages say so.
- The trend interval assumes that one year's scatter does not carry over to the next. Seven years cannot test that.
- The R² of the M6 fits is in-sample; no held-out forecast was scored.
- Not changed: `decompose_stl()`, `compute_acf_summary()` and `prepare_wave_features()` still count rows, so gaps shift their daily cycle and lags.
- The fault limits are conventions of this package, chosen from the record, not published limits. A few repeated records can be chance.
- `rogue_waves` in the quality report is a list of the newest 100 events, not a count.
- A changed `STORM_ALERT_THRESHOLD_KNOTS` does not by itself rebuild `storm_events`.

## 2026-12-25 (station positions)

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

## 2026-12-25 (public data unfrozen)

### Completed
- Unfreeze the public data ([#105](https://github.com/JohnGavin/irishbuoys/issues/105), [#106](https://github.com/JohnGavin/irishbuoys/issues/106), partly). The live `api/v1/latest.json` and Parquet download had stopped at 2026-06-22 because targets that read the database had no data dependency, so they were never rebuilt.
- New target `data_version` (per-station row count and newest time, exported helper `compute_data_version()`); every target that reads the database now depends on it (33 targets; a test over the pipeline graph fails when one does not). Two targets that read outside sources and are used downstream (`telemetry_github_activity`, `api_stations`) refresh on every run; `latest_erddap_timestamp`, `stations` and `recent_data` keep targets' default cue, because no target reads them (checked with `targets::tar_network()`; a test fails if one gains a reader or loses the default).
- `telemetry_github_activity` counted issues and PRs with `per_page = 1` and `length()`, so it always said 1; it now reads `total_count` from the search API and returns NA with a warning when the call fails.
- One definition of "usable" quality flag (`qc_usable_flags`, `qc_is_usable()`, `qc_filter_usable()`, `qc_status()`, `qc_summary()`): flags 0 (not checked) and 1 (good) are usable, 9 (missing) and NA are not. Flag 0 is no longer called "good": reports show good, not checked and missing separately. Every row of the seed Parquet has flag 0, so the old `qc_flag = 1` filters had been dropping all of it. README, vignette snippets and docs examples updated.
- `save_api_files` is a `format = "file"` target (value: the paths; `api_files_summary` keeps the size table). New pre-upload check `check_api_outputs()` / `scripts/check_api_outputs.R`: every API file must exist and be valid JSON, and `latest.json` and the Parquet must not be older than the database's newest usable observation (exit 1 fail, 3 could not compare). It runs in `data-update.yml` before the site artifact is uploaded.
- `data-update.yml`: dry-run mode (`dry_run` input, and always on any ref other than `main`; no Gmail secrets, no commit or push, no Hugging Face, no deploy, no issue; the site is still built and uploaded as an artifact); the CI no longer commits the Parquet (the June file stays tracked as the fixed seed, refreshed by hand); the Hugging Face push is its own job (`push-huggingface`), fails loudly and opens or updates an issue labelled `hf-sync`.
- New workflow `r-tests.yml` runs `devtools::test()` on every pull request (read-only token, no secrets).
- `data-freshness-check.yml` watches the source (ERDDAP) and the three public copies (live `latest.json`, live Parquet, Hugging Face), each with its own `stale-<source>` and `check-failed-<source>` labels. The decisions moved out of the YAML into scripts the tests run: `scripts/freshness_monitor.sh` (limits, labels, what to raise or close), `freshness_stamp.sh` (newest timestamp of a reply), `freshness_classify.sh` (fresh, stale or could not decide; timestamps with or without `Z`, on GNU and BSD `date`; words such as "yesterday" are refused), `gh_issue_for_label.sh`.
- Limits (hours): ERDDAP 24, the three copies 72. The schedule (`0 6 */2 * *`) leaves a gap of 1 or 2 days, never 3 (an earlier note said 72 h across month ends); a healthy newest observation is at most about 62 h old, and 72 h fires the first check after about 12 h following a missed run. A test computes the gaps from the cron line and runs the monitor at the worst healthy age and after one missed run.
- The live Parquet is judged by the newest time inside it: `api_bulk_validate` returns `newest_time` and `status.json` publishes it as `data.parquet_newest`. Its HTTP `Last-Modified` was the deploy time and called the June file fresh. Until the first deploy of this change the field is absent, which is "could not check", never fresh. Hugging Face is judged by the last commit of `buoy_data.parquet` in the file listing (not the repository's `lastModified`, which any commit moves); its content is not read (that needs the 7 MB file and a Parquet reader on the runner), so a push of an old file would look fresh.
- Issues: a repeat adds at most one comment a day; when a source is fresh again the workflow comments once and closes an open issue only if it carries that source's label AND was opened by `github-actions` (a person's issue is left alone). The ERDDAP issues no longer share the `data-freshness` label, so the open issue #104 (October) no longer silences new outages; it is not closed by this change.
- `data-update.yml`: the ERDDAP probe is `scripts/erddap_probe.sh` and records why it failed (timeout before or after the connection, refused, DNS, TLS, HTTP status, with connect and total times) in the log, the job summary and a job output. A skipped update raises an `::error` annotation and opens or updates one issue labelled `update-skipped` (never in a dry run; at most one comment a day; closed after the next successful deploy). The site is untouched and `deploy-pages` does not wait for it.
- Least privilege in `data-update.yml`: the workflow default is `contents: read`; only `update-data` holds `contents: write` (the commit step; a dry run still holds the token there, the step is gated), only `deploy-pages` holds `pages` and `id-token`, only `push-huggingface` and `update-skipped` hold `issues: write`; `mode` holds nothing. A test lists the holders.
- The Hugging Face job downloads the built site into `built-site/`, not over the checkout's `docs/`.
- Wave Manhattan hover text said "QC flag: passed" for flag 0; it now says "not checked" (flag 1 "good", 9 and other codes "suspect", no column "not available"). The data dictionary no longer tells users to filter `QC_Flag == 1` (no row has it); it names `qc_filter_usable()`.

### Known Limitations
- Not fully resolved: #105 and #106 stay open until a run on `main` has published fresh data and the freshness issues have closed. The seed Parquet (June) is still the bootstrap; each run replays everything since it from ERDDAP.
- `data_version` sees added rows and new newest times, not in-place revisions of existing rows.
- Storm-forecast targets are not refreshed by the new dependency: refreshing them would make `data-update.yml` send duplicate storm emails. `storm-alert.yml` still passes the Gmail secrets at job level; not changed here.
- Why `telemetry_github_activity` once failed with "Invalid GitHub PAT format" was not diagnosed.
- `generate_api_latest()` prints a dbplyr note ("ORDER BY is ignored in subqueries"); the result is correct.
- `generate_and_send_summary()` and the storm send functions still read the Gmail variables directly; only the pipeline targets use the dry-run helpers.
- The Hugging Face push did run before: the 23 Dec 2026 log shows `git clone` failing in git-lfs because the access token had expired, and the script turned that into the warning "HF clone failed - skipping push" with exit 0. Now that failure turns the job red and opens an `hf-sync` issue. The `HF_TOKEN` secret has to be renewed by hand; until then that job fails on every live run.
- The Hugging Face check reads the file's last-commit date (the push time), not its content.
- The ERDDAP monitor job now fails the run (exit 3) when ERDDAP cannot be read, as the three other sources do; before, it only raised an issue.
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
