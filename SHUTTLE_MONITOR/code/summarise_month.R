## summarise_month.R -- monthly summary of Shuttle changes seen by the monitor
##
## Run by hand or from a Claude Code session (NOT by the scheduled job), from
## the repo root:
##   Rscript SHUTTLE_MONITOR/code/summarise_month.R            # current month
##   Rscript SHUTTLE_MONITOR/code/summarise_month.R 2026-12    # a given month
## Reads logs/events_log.csv and logs/run_log.txt (both local, gitignored) and
## writes tables/monthly_summary_<YYYY-MM>.csv (+ .meta.json), the only part
## of the weekly monitoring meant to be committed. A month is assigned by the
## run that detected the change (run_time), not by when the change happened.

source("SHUTTLE_MONITOR/code/00_config.R")

args <- commandArgs(trailingOnly = TRUE)
month <- if (length(args) >= 1) args[1] else format(Sys.Date(), "%Y-%m")
if (!grepl("^[0-9]{4}-[0-9]{2}$", month)) stop("Month must be YYYY-MM, got: ", month, call. = FALSE)

runs <- if (file.exists(SM_RUN_LOG)) readLines(SM_RUN_LOG, warn = FALSE) else character()
runs_month <- runs[substr(runs, 1, 7) == month]
n_ok <- sum(grepl(" OK ", runs_month)); n_failed <- sum(grepl(" FAILED ", runs_month))

ev <- if (file.exists(SM_EVENTS_LOG)) {
  readr::read_csv(SM_EVENTS_LOG, show_col_types = FALSE, col_types = readr::cols(.default = "c"))
} else NULL
ev_month <- if (is.null(ev)) NULL else dplyr::filter(ev, substr(run_time, 1, 7) == month)

out_tbl <- if (is.null(ev_month) || nrow(ev_month) == 0) {
  tibble::tibble(month = character(), data_hub = character(), product_source_network = character(),
                 change_type = character(), change_detail = character(), n_events = integer(), n_sites = integer())
} else {
  ev_month |>
    dplyr::group_by(data_hub, product_source_network, change_type, change_detail) |>
    dplyr::summarise(n_events = dplyr::n(), n_sites = dplyr::n_distinct(site_id), .groups = "drop") |>
    dplyr::mutate(month = month, .before = 1) |>
    dplyr::arrange(data_hub, product_source_network, change_type, change_detail)
}

out <- sm_assert_writable(file.path(SM_TABLES, paste0("monthly_summary_", month, ".csv")))
readr::write_csv(out_tbl, out)
write_meta(out, c(SM_EVENTS_LOG, SM_RUN_LOG),
           paste0("Changes detected by the weekly Shuttle monitor in ", month, ", by hub and change type. ",
                  "Monitor runs that month: ", n_ok, " OK, ", n_failed, " FAILED. ",
                  if (nrow(out_tbl) == 0) "No changes were recorded this month. " else "",
                  "A change is dated by the run that detected it; it happened at some time since the previous listing."))
message("Wrote ", out, " (", nrow(out_tbl), " rows; runs this month: ", n_ok, " OK, ", n_failed, " FAILED)")
