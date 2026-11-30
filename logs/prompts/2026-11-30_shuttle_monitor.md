New side project SHUTTLE_MONITOR/: a record of when data change on the FLUXNET Shuttle, kept completely separate from the paper. Follow the side-project conventions in CLAUDE.md (own code/, tables/, docs/, logs/, a local write_meta(), logs inside the folder). No data downloads at any point: listings only.

Hard constraints (the paper must not be affected)
- Do not write anything to data/snapshots/ or any of its subfolders, and do not modify, move or delete any existing listing there. Do not call write_snapshot() with its default directory.
- Do not change .env, FLUXNET_SNAPSHOT_MODE, FLUXNET_SNAPSHOT_FILE, the pipeline config or any paper script or output. Confirm with git status at the end that only SHUTTLE_MONITOR/ (and .gitignore, if needed) changed.
- The scheduled job must never run git.

0. Report the paper's current pin, without changing it: the values of FLUXNET_SNAPSHOT_MODE and FLUXNET_SNAPSHOT_FILE that the pipeline would use (from .env and check_pipeline_config(); do not print credentials), and whether the paper is locked to data/snapshots/fluxnet_shuttle_snapshot_20260920T102211.csv. If it is not locked, say so in the report and stop there on this point; do not lock it.

1. History from the listings already in the repo (read only). Use the fluxnet_shuttle_snapshot_*.csv files in data/snapshots/ and data/snapshots/check_only/ (29 from 28 March to 24 November 2026), in time order, treating byte-identical files taken the same day as one listing. For each pair of consecutive listings, record per site: added; removed; a new product file name (fluxnet_product_name), and whether the change was in version (e.g. v1.3_r1 to r2), in year range, or both; a changed product_id; a changed last_year. Write:
   - tables/shuttle_events.csv: one row per site and change, with site, hub (data_hub and product_source_network), change type, old and new values, and the two listing timestamps that bracket the change.
   - tables/shuttle_listing_summary.csv: one row per listing, with sites by hub and the number of changes since the previous listing.
   - tables/shuttle_update_intervals.csv: per hub, the number of sites updated at least once, and the median and range of the interval between a site's successive updates, stating that each interval is only known to within the gap between listings.
   Note in the report which columns, if any, were absent or renamed in early listings, and how you handled it.

2. Weekly monitor script, code/run_listing.R (or the Shuttle's own command-line tool if that is more robust under launchd; say which and why):
   - Runs from the project root with the project's renv, loads .env the way the pipeline does, and never prints credentials.
   - Takes one live listing (flux_listall() or fluxnet-shuttle listall), applies the hub-drop guard from scripts/01_download.R, and records the installed Shuttle version.
   - Saves the listing as SHUTTLE_MONITOR/listings/fluxnet_shuttle_snapshot_<YYYYMMDDTHHMMSS>.csv. The listings/ folder is gitignored.
   - Compares it with the previous listing using the same rules as step 1, and appends any changes to SHUTTLE_MONITOR/logs/events_log.csv (gitignored).
   - Writes a one-line status to SHUTTLE_MONITOR/logs/run_log.txt every run: time, Shuttle version, sites by hub, number of changes, or the error. On any failure (hub missing, version change, network error, write error), write a FAILED line and a file SHUTTLE_MONITOR/logs/LAST_RUN_FAILED with the reason, so a silent failure is impossible.

3. Schedule it with launchd on this machine: a user LaunchAgent that runs code/run_listing.R every Monday at 06:15 local time, with stdout and stderr to SHUTTLE_MONITOR/logs/. Keep a copy of the plist in SHUTTLE_MONITOR/code/. Load it, confirm with launchctl list, then run the job once by hand (launchctl kickstart) and check that it wrote a listing, a run_log line and no LAST_RUN_FAILED file. Put the commands to pause, resume and remove the job in the README.

4. Monthly summary: code/summarise_month.R reads events_log.csv and writes tables/monthly_summary_<YYYY-MM>.csv (changes by hub and type for that month). It is run by hand or by a Claude Code session, not by the scheduled job, so that only summaries get committed.

5. README.md in SHUTTLE_MONITOR/: what the monitor does and does not do; that it never touches the paper's snapshot; where the files are; what is committed (code, history tables, monthly summaries, docs) and what is not (weekly listings, logs); how to read the interval caveat; how to pause or remove the schedule.

Report in SHUTTLE_MONITOR/docs/report_back_<date>.md: the paper pin from step 0; the number of listings used in step 1 and any merged as duplicates; counts of added, removed and updated sites by hub across the history; the update intervals by hub with the caveat; the scheduler set-up and the result of the test run; and anything unexpected. Do not interpret the results beyond these counts.

Write SESSION_LOG entries at the start, if anything goes wrong, and at the end, committing and pushing each. Save this prompt as logs/prompts/<date>_shuttle_monitor.md. Log, commit and push per CLAUDE.md.
