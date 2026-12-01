# SHUTTLE_MONITOR — when do data change on the FLUXNET Shuttle?

A side project that keeps a record of changes to the FLUXNET Shuttle's site listing: which sites
appear or disappear, and which get a new product file, product ID or last year of data. It is
completely separate from the FLUXNET Annual Paper 2026 pipeline.

## What it does

- **History** (`code/01_build_history.R`): compares, in time order, the listings already in the
  repository (`data/snapshots/fluxnet_shuttle_snapshot_*.csv` and `data/snapshots/check_only/`),
  read only. It writes the event, listing-summary and update-interval tables in `tables/`.
- **Weekly monitor** (`code/run_listing.R`, scheduled by launchd every Monday at 06:15 local time):
  1. Takes one live listing with `fluxnet::flux_listall()`.
  2. Applies the hub-drop guard from `scripts/01_download.R` (AmeriFlux, ICOS and TERN must all be
     present) and also stops if the Shuttle's own log reports a hub fetch error.
  3. Records the installed Shuttle version.
  4. Saves the listing to `listings/`, compares it with the previous listing using the same rules
     as the history, and appends any changes to `logs/events_log.csv`.
  5. Writes one status line to `logs/run_log.txt` every run.
- **Monthly summary** (`code/summarise_month.R`): counts the month's changes by hub and type into
  `tables/monthly_summary_<YYYY-MM>.csv`. Run it by hand or from a Claude Code session, not from the
  scheduled job, so that only summaries get committed.

## What it does not do

- It downloads no data (listings only) and never calls `flux_download()`.
- It never touches the paper's snapshot:
  - Nothing is written to `data/snapshots/` or its subfolders. Every write goes through a guard,
    `sm_assert_writable()`, that refuses such paths.
  - `write_snapshot()` is never called.
  - Existing listings are only read.
- It never changes `.env`, `FLUXNET_SNAPSHOT_MODE`, `FLUXNET_SNAPSHOT_FILE`, the pipeline config,
  or any paper script or output.
- The scheduled job never runs git; committing summaries is a manual step.
- It does not interpret the changes. Its tables are counts and dates only.

## Change rules

Sites are matched on `site_id`. Between two consecutive listings, each site can have:

| Change type | Meaning |
|---|---|
| `added` | The site is in the newer listing only. |
| `removed` | The site is in the older listing only. |
| `product_name` | `fluxnet_product_name` changed. `change_detail` says what changed: `version` (e.g. `v1.3_r1` to `v1.3_r2`), `year_range` (e.g. `2012-2013` to `2012-2024`), or `both`. |
| `product_id` | `product_id` changed. |
| `last_year` | `last_year` changed. |

There is one row per site and change, so one update can produce several rows. A column,
`hub_absent_in_pair`, flags events where the site's whole `data_hub` had no rows in one of the two
listings. That is a listing-level gap, not a site-level change.

## Files

| Path | What | Committed? |
|---|---|---|
| `code/00_config.R` | Paths, the local `write_meta()`, `read_listing()`, `compare_listings()` | yes |
| `code/01_build_history.R` | History tables from the listings already in the repo | yes |
| `code/run_listing.R` | Weekly live listing and comparison | yes |
| `code/run_listing.sh` | Wrapper launchd calls; writes a failure marker even if R cannot start | yes |
| `code/org.ecosystemecologylab.shuttle-monitor.plist` | Reference copy of the LaunchAgent | yes |
| `code/summarise_month.R` | Monthly summary | yes |
| `code/02_growth.R` | Sites and site-years per listing and hub, table and figure | yes |
| `tables/shuttle_growth.csv` | One row per listing (one per day, last file) and hub: sites, site-years | yes |
| `figures/fig_shuttle_growth.{pdf,png}` | Stacked step areas of sites and site-years by hub, with `.legend.txt` and `.meta.json` | yes |
| `code/03_townhall_candidates.R` | Townhall candidate figures A–F and contact sheet | yes |
| `figures/townhall_candidates/` | Candidates A–F (`.pdf`, `.png`, `.legend.txt`, `.meta.json`) and `contact_sheet.png` | yes |
| `code/04_townhall_A_versions.R` | Candidate A versions A2 (by hub), A3 (by IGBP class), A4 (by country) and their contact sheet | yes |
| `tables/townhall_step_components.csv` | Per step, hub and component (added, removed, extended, first-year change): the counts behind the candidates' labels | yes |
| `tables/shuttle_events.csv` | History: one row per site and change | yes |
| `tables/shuttle_listing_summary.csv` | History: one row per listing (sites by hub, changes since previous) | yes |
| `tables/shuttle_update_intervals.csv` | History: per hub, sites updated and intervals between updates | yes |
| `tables/shuttle_listing_files.csv` | Which listing files were merged as same-day byte-identical duplicates | yes |
| `tables/monthly_summary_<YYYY-MM>.csv` | Monthly counts from the weekly monitor | yes |
| `docs/` | Reports | yes |
| `listings/` | Weekly live listings | **no** (gitignored) |
| `logs/run_log.txt` | One line per run: `OK` or `FAILED`, with time, Shuttle version, sites by hub, number of changes, or the error | **no** |
| `logs/events_log.csv` | Every change found by the weekly runs | **no** |
| `logs/LAST_RUN_FAILED` | Present only if the most recent run failed; contains the reason | **no** |
| `logs/shuttle_version_accepted.txt` | Last accepted Shuttle version | **no** |
| `logs/shuttle_listall_<time>.log`, `logs/launchd_*.log` | Shuttle and launchd output | **no** |

Every committed table has a `.meta.json` companion.

## Failures are never silent

Any of the following makes a run fail:

- a missing hub, or a hub fetch error in the Shuttle log
- a network or listing error
- an empty listing
- a write error
- a Shuttle version that differs from `FLUXNET_SHUTTLE_VERSION` in `.env` or from the last accepted
  version

A failed run appends a `FAILED` line to `logs/run_log.txt` and writes `logs/LAST_RUN_FAILED` with
the reason. If R itself cannot start, the shell wrapper writes both. A successful run removes
`LAST_RUN_FAILED`; the run log keeps the history.

To accept a new Shuttle version after reviewing it, put the new version string in
`logs/shuttle_version_accepted.txt`. If it also differs from `FLUXNET_SHUTTLE_VERSION`, that pin is
the paper's to change, not this project's.

Check after a scheduled Monday:

```sh
tail -3 SHUTTLE_MONITOR/logs/run_log.txt; ls SHUTTLE_MONITOR/logs/LAST_RUN_FAILED 2>/dev/null
```

## Reading the update intervals

A change is only seen when a listing is taken. Its true time lies somewhere between the two listings
that bracket it. So the interval between two successive updates of a site is only known to within
the gaps between listings:

- `interval_days` measures between the listings at which the two updates were first seen.
- `interval_min_days` and `interval_max_days` give the shortest and longest intervals consistent
  with the bracketing listings.

The historical listings are irregular, from 8 minutes to 69 days apart, so the bounds are wide. Weekly listings
will narrow them to about a week from now on.

## Schedule: pause, resume, remove

The job is a user LaunchAgent, `org.ecosystemecologylab.shuttle-monitor`. The installed plist is
`~/Library/LaunchAgents/org.ecosystemecologylab.shuttle-monitor.plist`, a copy of
`code/org.ecosystemecologylab.shuttle-monitor.plist`.

```sh
# status
launchctl list | grep shuttle-monitor
launchctl print gui/$(id -u)/org.ecosystemecologylab.shuttle-monitor | head -20

# run once now
launchctl kickstart gui/$(id -u)/org.ecosystemecologylab.shuttle-monitor

# pause (stays installed, will not run)
launchctl disable gui/$(id -u)/org.ecosystemecologylab.shuttle-monitor

# resume
launchctl enable gui/$(id -u)/org.ecosystemecologylab.shuttle-monitor

# remove completely
launchctl bootout gui/$(id -u)/org.ecosystemecologylab.shuttle-monitor
rm ~/Library/LaunchAgents/org.ecosystemecologylab.shuttle-monitor.plist

# reinstall after editing the repo copy of the plist
cp SHUTTLE_MONITOR/code/org.ecosystemecologylab.shuttle-monitor.plist ~/Library/LaunchAgents/
launchctl bootout gui/$(id -u)/org.ecosystemecologylab.shuttle-monitor 2>/dev/null
launchctl bootstrap gui/$(id -u) ~/Library/LaunchAgents/org.ecosystemecologylab.shuttle-monitor.plist
```

launchd runs a missed job when the machine next wakes, but it does not run it if the machine was
switched off at 06:15. The run log shows any gaps.

## Running by hand (from the repo root)

```sh
Rscript SHUTTLE_MONITOR/code/01_build_history.R       # rebuild the history tables
sh SHUTTLE_MONITOR/code/run_listing.sh                # one live listing, same as the scheduled job
Rscript SHUTTLE_MONITOR/code/summarise_month.R 2026-12
Rscript SHUTTLE_MONITOR/code/02_growth.R             # growth table and figure
Rscript SHUTTLE_MONITOR/code/03_townhall_candidates.R # townhall candidates (needs tables/shuttle_growth.csv)
Rscript SHUTTLE_MONITOR/code/04_townhall_A_versions.R # A2-A4 (needs the two tables above)
```

## Where it came from

The task prompt is `logs/prompts/2026-11-30_shuttle_monitor.md`; the first report is
`docs/report_back_2026-11-30.md`.
