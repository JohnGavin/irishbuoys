# Test fixtures

Rebuild both files with `Rscript tests/testthat/fixtures/fetch_wave_fault_fixtures.R`
from the package root (project shell).

## `m2_2026-10_fault.csv`

- Source: Marine Institute ERDDAP, dataset `IWBNetwork`, station M2, hourly
  rows 2026-10-22 12:00 to 2026-10-31 00:00 UTC (205 rows). Fetched read-only
  on 2026-12-25 with `download_buoy_data()`.
- Columns: `time`, `station_id`, `wave_height` (Hs, m), `hmax` (m),
  `wave_period` (s), `qc_flag`.
- What it shows: a sensor fault. From 2026-10-23 10:00 the Hmax of 0 (rows at
  10:00 and 13:00) and of 12 to 22 m (rows 11:00, 15:00 to 18:00) appear beside
  an Hs that stops moving: Hs 2.695 m and period 4.922 s are repeated every
  hour from 15:00 on 2026-10-23 until 08:00 on 2026-10-30 (141 rows), with
  Hmax 0 from 19:00. The 14:00 row has Hmax/Hs 2.77, inside the episode but
  below a ratio bound of 3. The provider's own `qc_flag` is 0 (unchecked) for
  every row, so it did not flag any of it.

## `genuine_rogue_events.csv`

- Source: the committed seed data `docs/vignettes/data/buoy_data.parquet`
  (2019-01-21 to 2026-06-22).
- 20 events (4 per station) of 25 hourly rows each, `event_time` marking the
  centre. Chosen without the fault detector: Hs of 3 m or more, Hmax/Hs between
  2 and 2.6, and all 13 rows within 6 hours of the event have Hmax between Hs
  and 2.6 x Hs; events at least 48 hours apart, highest Hs first.
- What it is for: rogue waves that must survive the fault filter.
