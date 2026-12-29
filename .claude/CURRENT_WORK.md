# Current Work

## Last session: 25 to 29 December 2026

### State
- `main` is f28966f, version 0.6.0. Merged: #131 (published numbers, public data, alerts), #136 (Explore the Waves), #135 (page check before each deploy).
- None of it is on the website yet. GitHub's servers cannot connect to ERDDAP, the Marine Institute's data server, so `update-data` was skipped on 27 and 29 December (#133, #141). The run is green all the same: look at the `update-data` and `deploy-pages` jobs, not at the run.
- The site was last published on 23 December.

### Next steps
- [ ] After each scheduled run (odd days of the month): did `update-data` run? The first run that does is also the first real run of the page check. No good copies exist before it, so a broken core page holds the whole site back (label `site-held-back`).
- [ ] Mid-January 2027: review #133. Owner's decision: wait, do not send the drafted emails, do not route around the block.
- [ ] Postponed by the owner: branch `feat/gust-alert-weekly-email` (08d8ba3, pushed, no PR). Gust limit 64 kn, email at most once every 7 days. Bring it onto main first; it says 0.5.0 and needs a new version number.
- [ ] With that email work: roborev job 19177 (low, open). The "Dataset Totals" line never appears in the weekly email: `R/email_summary.R:749` passes a connection to `get_database_stats()`, which needs a path; the error is swallowed; and the reader wants `overall$total_records`, not `total_records`. Close the job after the fix.
- [ ] #122 (quiz page) needs `data-update.yml` and `CHANGELOG.md` brought up to date.
- [ ] Small points from the review of #136: "N times Hs" uses the unrounded height; readings a few seconds before the hour can be dropped; hover time, "Highest" column time and rounding down to the hour have no test that fails on a regression.
- [ ] Later: #127 with #120, #132, #130.
