# SHUTTLE_MONITOR — report back (2026-11-30)

Task: `logs/prompts/2026-11-30_shuttle_monitor.md`. Listings only; no data were downloaded. Nothing
was written to `data/snapshots/`, and `.env`, the pipeline config and the paper's scripts and
outputs are unchanged (see "Confirmation" at the end).

## 0. The paper's current pin — not locked

Values read from `.env` (snapshot variables only) and confirmed by running
`check_pipeline_config()` (no credentials printed):

| Setting | Value |
|---|---|
| `FLUXNET_SNAPSHOT_MODE` | `development` (`check_pipeline_config()`: "Snapshot mode: development") |
| `FLUXNET_SNAPSHOT_FILE` | set to an empty string in `.env` |

**The paper is not locked to `data/snapshots/fluxnet_shuttle_snapshot_20260920T102211.csv`**, or to
any snapshot, at the pipeline-config level. I did not lock it, per the task.

Individual paper scripts do hard-code their own snapshot paths: 20 September in Figs. 2 and 6, and
1 September in Figs. 1, 4 and 7, as found in today's poster work. That is separate from the
pipeline's locked mode.

## 1. History from the listings already in the repository

### Listings used and merged

- **Files read:** all 29 `fluxnet_shuttle_snapshot_*.csv` files, 28 in `data/snapshots/` and 1 in
  `data/snapshots/check_only/`, dated 28 March to 24 November 2026. They were read only.
  `data/snapshots/archive_20260507/` was not used, since the task named only the two folders.
- **Same-day byte-identical files merged:** 17 files, leaving **12 listings**. The earliest file of
  each group stands for the listing.

| Day | Files | Merged into one listing |
|---|---|---|
| 28 Mar | 2 | yes |
| 2 Apr | 2 | yes |
| 14 Apr | 16 | yes |

- **Byte-identical across midnight, kept separate:** `20260519T235757` and `20260520T000609` are 8
  minutes apart but on different calendar days. The rule merges same-day files only, so they stay
  separate, and the pair between them shows 0 changes.
- **Merge record:** `tables/shuttle_listing_files.csv` records which file went into which listing.

### Columns

- All 29 files have identical column names in the same order (18 columns, `data_hub` through
  `product_source_network`). No column was absent or renamed in the early listings, so nothing
  needed handling.
- In every listing, `site_id` is unique and `fluxnet_product_name`, `product_id` and `last_year` are
  never missing.
- All 928 distinct product file names follow `<prefix>_<site>_FLUXNET_<y1>-<y2>_v<version>_r<n>.zip`,
  so every product-name change could be classified.

### Listings with a whole hub missing or short

| Listing | Hub status | Effect on events |
|---|---|---|
| 12 Apr (`20260412T024606`) | No AmeriFlux rows at all | 53 AmeriFlux `removed` events (2 → 12 Apr) |
| 14 Apr | AmeriFlux back with 340 sites | 340 AmeriFlux `added` events (12 → 14 Apr) |
| 28 Mar | 52 AmeriFlux sites | — |
| 2 Apr | 53 AmeriFlux sites | — |

These events are kept in `tables/shuttle_events.csv` but flagged `hub_absent_in_pair = TRUE` (393
events in all), and the counts below are given with and without them. I compared 2 April directly
with 14 April for the 53 AmeriFlux sites present on both: there were no product-name, product-ID or
last-year changes. So the gap hides no AmeriFlux update.

### Counts by hub across the history

An "updated" site has at least one `product_name`, `product_id` or `last_year` change. The counts
below are distinct sites by `data_hub`, excluding the 393 hub-absent events:

| data_hub | sites added | sites removed | sites updated |
|---|---|---|---|
| AmeriFlux | 42 | 0 | 0 |
| ICOS | 96 | 0 | 111 |
| TERN | 43 | 1 (AU-GWW, 24 Nov) | 9 |

Including the hub-absent events, AmeriFlux has 381 sites added and 53 removed; ICOS and TERN are
unchanged.

**Events by type, excluding hub-absent pairs:**

| data_hub | added | removed | product_name | product_id | last_year |
|---|---|---|---|---|---|
| AmeriFlux | 42 | 0 | 0 | 0 | 0 |
| ICOS | 96 | 0 | 137 | 137 | 114 |
| TERN | 43 | 1 | 7 | 18 | 7 |

**Product-name changes by what changed:**

| data_hub | year range only | version only | both |
|---|---|---|---|
| ICOS | 108 | 22 | 7 |
| TERN | 7 | 0 | 0 |

**Sites and changes per listing** (from `tables/shuttle_listing_summary.csv`):

| Listing | Sites | AmeriFlux | ICOS | TERN | Added | Removed | Updated | Events (hub-absent) |
|---|---|---|---|---|---|---|---|---|
| 2026-03-28 | 317 | 52 | 256 | 9 | — | — | — | — |
| 2026-04-02 | 334 | 53 | 272 | 9 | 17 | 0 | 10 | 28 (0) |
| 2026-04-12 | 331 | 0 | 280 | 51 | 50 | 53 | 9 | 126 (53) |
| 2026-04-14 | 672 | 340 | 280 | 52 | 341 | 0 | 0 | 341 (340) |
| 2026-04-28 | 716 | 340 | 324 | 52 | 44 | 0 | 15 | 74 (0) |
| 2026-05-19 | 718 | 340 | 326 | 52 | 2 | 0 | 1 | 4 (0) |
| 2026-05-20 | 718 | 340 | 326 | 52 | 0 | 0 | 0 | 0 (0) |
| 2026-06-01 | 759 | 375 | 332 | 52 | 41 | 0 | 1 | 43 (0) |
| 2026-06-24 | 767 | 375 | 340 | 52 | 8 | 0 | 0 | 8 (0) |
| 2026-09-01 | 781 | 381 | 348 | 52 | 14 | 0 | 44 | 144 (0) |
| 2026-09-20 | 781 | 381 | 348 | 52 | 0 | 0 | 17 | 50 (0) |
| 2026-11-24 | 784 | 381 | 352 | 51 | 4 | 1 | 58 | 177 (0) |

The table also breaks sites down by `product_source_network` (AMF, CNF, EUF, FLX, ICOS, JPF, KOF,
SAEON, TERN).

### Update intervals by hub

From `tables/shuttle_update_intervals.csv`, by `data_hub`:

| data_hub | Sites ever listed | Sites updated ≥ once | Sites with ≥ 2 updates | Intervals | Median interval (days) | Range (days) | Median bounds (days) | Widest bounds (days) |
|---|---|---|---|---|---|---|---|---|
| AmeriFlux | 381 | 0 | 0 | 0 | — | — | — | — |
| ICOS | 352 | 111 | 26 | 26 | 84.1 | 84.1–235.6 | 19.0–153.1 | 19.0–240.9 |
| TERN | 52 | 9 | 9 | 9 | 9.2 | 9.2–9.2 | 0.0–14.5 | 0.0–14.5 |

The same table also gives these figures by `product_source_network`.

**Caveat:** each update is only known to lie between the two listings that bracket it, so each
interval is known only to within the gaps between listings.

- **Median and range** use the listings at which the two updates were first seen.
- **Bounds** are the shortest and longest intervals consistent with those listings.

The historical listings are from 8 minutes to 69 days apart, so the bounds are wide.

## 2–3. Weekly monitor and schedule

**Choice: R `flux_listall()`, not the Shuttle CLI directly.** `flux_listall()` runs the same
`fluxnet-shuttle listall` command and reads its CSV, so the output has exactly the columns of the
29 historical listings, and the comparison rules apply unchanged. It also resolves the Shuttle
installed in the project's pinned virtualenv (`fluxnet_annual_2026`, 0.3.7), the same way the
pipeline and `check_pipeline_config()` do.

The robustness concerns of running under launchd are handled by a small wrapper,
`code/run_listing.sh`:

- absolute `Rscript` path
- fixed `HOME`/`PATH`/`LANG`
- working directory set to the repo root, so the project's `.Rprofile` activates renv (macos
  profile)
- writes a FAILED line and `LAST_RUN_FAILED` if R exits non-zero without logging

`run_listing.R` takes these steps:

1. Loads `.env` with `dotenv::load_dot_env()` as the pipeline does and runs
   `check_pipeline_config()`. No credential is printed: I checked that none of the four credential
   values from `.env` appears anywhere in `SHUTTLE_MONITOR/logs/` (0 occurrences each).
2. Records the installed Shuttle version and fails if it differs from `FLUXNET_SHUTTLE_VERSION` or
   from the last accepted version.
3. Takes one live listing with a private, fresh cache directory and `cache_age = 0`. This matters
   because `flux_listall()` otherwise reuses any listing cached in the last day, and prunes the
   user's shared cache.
4. Applies the hub-drop guard from `scripts/01_download.R`, and fails if the Shuttle's per-run log
   reports a hub fetch error ("N results, k errors" with k > 0).
5. Saves the listing to `listings/` and compares it with the previous listing. The previous listing
   is the newest file in `listings/`, or else the newest historical listing, read only.
6. Appends changes to `logs/events_log.csv` and writes one `OK` or `FAILED` line to
   `logs/run_log.txt`.

**Failure-path test (offline, before scheduling).** I set a fake last-accepted version. The run:

- exited 1
- wrote `FAILED shuttle=0.3.7 reason=fluxnet-shuttle version changed from 0.0.0-test ...`
- created `LAST_RUN_FAILED`
- saved no listing

I deleted those test files afterwards.

**Scheduler.** I installed the user LaunchAgent
`~/Library/LaunchAgents/org.ecosystemecologylab.shuttle-monitor.plist`, a copy of
`code/org.ecosystemecologylab.shuttle-monitor.plist`:

- runs `/bin/sh SHUTTLE_MONITOR/code/run_listing.sh` with `StartCalendarInterval` Weekday 1,
  Hour 6, Minute 15
- sends stdout and stderr to `SHUTTLE_MONITOR/logs/launchd_stdout.log` and `launchd_stderr.log`

It was loaded with `launchctl bootstrap gui/<uid>`, and `plutil -lint` passed.
`launchctl list | grep shuttle-monitor` showed `- 0 org.ecosystemecologylab.shuttle-monitor`, and
`launchctl print` showed the Monday 06:15 calendar trigger and the repo working directory.

**Test run** (`launchctl kickstart gui/<uid>/org.ecosystemecologylab.shuttle-monitor`): finished in
about 28 s with last exit status 0. `logs/run_log.txt`:

```
2026-11-30T11:18:30-0700 OK shuttle=0.3.7 sites=784 AmeriFlux=381 ICOS=352 TERN=51 changes=0 sites_changed=0 listing=fluxnet_shuttle_snapshot_20261130T111830.csv previous=fluxnet_shuttle_snapshot_20261124T125845.csv
```

- **Listing written:** `SHUTTLE_MONITOR/listings/fluxnet_shuttle_snapshot_20261130T111830.csv`
  (784 rows).
- **No `LAST_RUN_FAILED` file.**
- **Shuttle log:** reported `get_all_sites: 784 results, 0 errors`.
- **Events:** none found against the 24 November listing, so `logs/events_log.csv` has not been
  created yet.

The pause, resume and remove commands are in the README.

## 4. Monthly summary

`code/summarise_month.R [YYYY-MM]` reads `logs/events_log.csv` and `logs/run_log.txt` and writes
`tables/monthly_summary_<YYYY-MM>.csv`, with changes by `data_hub`, `product_source_network`,
change type and detail, plus a `.meta.json`. It is not run by the scheduled job.

I ran it for 2026-11. The result is a header-only table, since no changes were found, and the
`.meta.json` notes "Monitor runs that month: 1 OK, 0 FAILED. No changes were recorded this month."

## Anything unexpected

- **12 April listing had no AmeriFlux rows** (see above). It is in `data/snapshots/` and is
  consistent with the known silent hub drop in `flux_listall()`.
- **AU-GWW (TERN).** It appears as removed on 24 November. Today's Shuttle log says the TERN plugin
  skipped it ("Error processing site AU-GWW: 1 validation error for BadmSiteGeneralInfo ...
  string_too_short. Skipping this site."). The site is absent from the listing because the Shuttle
  rejected its metadata, not because TERN stopped listing it. It is recorded as `removed`, per the
  rules.
- **Byte-identical listings across midnight** on 19/20 May (see above).
- **Same content, different file size.** Today's listing file is larger than the 24 November one
  (621,833 vs 614,785 bytes) with no changes in the compared fields. The difference is in columns
  this monitor does not compare (for example team members or citations); it was not investigated.
- **`flux_listall()` cache.** It reuses any listing cached in the last day and prunes old cache
  files. The monitor uses its own cache directory to avoid both.
- **No AmeriFlux updates.** No AmeriFlux site changed product name, product ID or last year across
  the whole history; AmeriFlux changes were additions only.

## Confirmation

`git status` after all of the above, excluding files that were already untracked before this
session: only `.gitignore` (two lines added: `SHUTTLE_MONITOR/listings/`,
`SHUTTLE_MONITOR/logs/`) and `SHUTTLE_MONITOR/` changed. `git status --short data/snapshots` is
empty.
