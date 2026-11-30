## 01_build_history.R -- change history from the listings already in the repo
##
## Reads (never modifies) every fluxnet_shuttle_snapshot_*.csv in
## data/snapshots/ and data/snapshots/check_only/, orders them in time,
## treats byte-identical files taken on the same calendar day as one listing
## (the earliest of them), and compares each consecutive pair with
## compare_listings() (00_config.R). Writes, under SHUTTLE_MONITOR/tables/:
##   shuttle_events.csv           one row per site and change
##   shuttle_listing_summary.csv  one row per listing
##   shuttle_update_intervals.csv per hub, intervals between a site's updates
##   shuttle_listing_files.csv    which file(s) make up each listing
##
## Run from the repo root: Rscript SHUTTLE_MONITOR/code/01_build_history.R

source("SHUTTLE_MONITOR/code/00_config.R")

files <- sort(unlist(lapply(SM_HISTORY_GLOBS, Sys.glob)))
message("Historical listing files found: ", length(files))

file_tbl <- tibble::tibble(
  path = files,
  time = listing_time(files),
  day  = format(listing_time(files), "%Y-%m-%d"),
  md5  = unname(tools::md5sum(files))
) |>
  dplyr::arrange(time) |>
  dplyr::group_by(day, md5) |>
  dplyr::mutate(listing_time = min(time), kept = time == min(time), n_files_merged = dplyr::n()) |>
  dplyr::ungroup()
listings <- file_tbl |> dplyr::filter(kept) |> dplyr::arrange(listing_time)
message("Distinct listings after merging same-day byte-identical files: ", nrow(listings))

## Byte-identical files on different days are kept apart (rule is same day only) -- report them.
cross_day_identical <- file_tbl |> dplyr::filter(kept) |> dplyr::group_by(md5) |>
  dplyr::filter(dplyr::n() > 1) |> dplyr::ungroup()
if (nrow(cross_day_identical)) {
  message("Byte-identical listings on different days (kept separate): ",
          paste(basename(cross_day_identical$path), collapse = ", "))
}

files_out <- file.path(SM_TABLES, "shuttle_listing_files.csv")
file_tbl |>
  dplyr::transmute(file = path, file_time = format(time, "%Y-%m-%dT%H:%M:%S"),
                   listing_time = format(listing_time, "%Y-%m-%dT%H:%M:%S"), kept_as_listing = kept,
                   md5, n_files_in_listing = n_files_merged) |>
  readr::write_csv(files_out)

dat <- lapply(listings$path, read_listing)
names(dat) <- format(listings$listing_time, "%Y-%m-%dT%H:%M:%S")

## Column check across listings (all are read as character).
cols <- lapply(dat, names)
ref_cols <- cols[[length(cols)]]
same_cols <- vapply(cols, function(cc) identical(cc, ref_cols), logical(1))
message("Column names and order identical in every listing: ", all(same_cols),
        if (!all(same_cols)) paste0(" (differ: ", paste(names(dat)[!same_cols], collapse = ", "), ")") else "")

## ---- Events -----------------------------------------------------------------
events <- dplyr::bind_rows(lapply(seq_len(length(dat) - 1), function(i) {
  compare_listings(dat[[i]], dat[[i + 1]], listings$listing_time[i], listings$listing_time[i + 1])
}))
events <- events |> dplyr::select(site_id, data_hub, product_source_network, change_type, change_detail,
                                  old_value, new_value, listing_before, listing_after, hub_absent_in_pair)
ev_out <- file.path(SM_TABLES, "shuttle_events.csv")
readr::write_csv(events, ev_out)

## ---- Listing summary ------------------------------------------------------
hub_counts <- dplyr::bind_rows(lapply(names(dat), function(nm) {
  d <- dat[[nm]]
  dplyr::bind_rows(
    d |> dplyr::count(hub = paste0("data_hub_", data_hub)),
    d |> dplyr::count(hub = paste0("source_", product_source_network))
  ) |> dplyr::mutate(listing_time = nm)
})) |> tidyr::pivot_wider(names_from = hub, values_from = n, values_fill = 0)

per_listing <- events |>
  dplyr::group_by(listing_time = listing_after) |>
  dplyr::summarise(
    n_events = dplyr::n(),
    n_sites_added = dplyr::n_distinct(site_id[change_type == "added"]),
    n_sites_removed = dplyr::n_distinct(site_id[change_type == "removed"]),
    n_sites_updated = dplyr::n_distinct(site_id[!change_type %in% c("added", "removed")]),
    n_product_name = sum(change_type == "product_name"),
    n_product_id = sum(change_type == "product_id"),
    n_last_year = sum(change_type == "last_year"),
    n_events_hub_absent_in_pair = sum(hub_absent_in_pair),
    .groups = "drop")

summary_tbl <- tibble::tibble(
  listing_time = names(dat),
  previous_listing = c(NA_character_, head(names(dat), -1)),
  files_in_listing = listings$n_files_merged,
  file = listings$path,
  n_sites = vapply(dat, nrow, integer(1)),
  hubs_present = vapply(dat, function(d) paste(sort(unique(d$data_hub)), collapse = ";"), ""),
  expected_hubs_missing = vapply(dat, function(d) paste(setdiff(SM_EXPECTED_HUBS, d$data_hub), collapse = ";"), "")
) |>
  dplyr::left_join(hub_counts, by = "listing_time") |>
  dplyr::left_join(per_listing, by = "listing_time") |>
  dplyr::mutate(dplyr::across(c(n_events, n_sites_added, n_sites_removed, n_sites_updated, n_product_name,
                                n_product_id, n_last_year, n_events_hub_absent_in_pair),
                              ~ dplyr::if_else(is.na(previous_listing), NA_integer_, dplyr::coalesce(.x, 0L))))
sum_out <- file.path(SM_TABLES, "shuttle_listing_summary.csv")
readr::write_csv(summary_tbl, sum_out)

## ---- Update intervals -----------------------------------------------------
## An "update" of a site = at least one product_name, product_id or last_year
## change between two consecutive listings. Its true time is only known to lie
## between the two listings (listing_before, listing_after].
updates <- events |>
  dplyr::filter(!change_type %in% c("added", "removed")) |>
  dplyr::distinct(site_id, data_hub, product_source_network, listing_before, listing_after) |>
  dplyr::mutate(before = as.POSIXct(listing_before, format = "%Y-%m-%dT%H:%M:%S"),
                after  = as.POSIXct(listing_after,  format = "%Y-%m-%dT%H:%M:%S")) |>
  dplyr::arrange(site_id, after)

intervals <- updates |>
  dplyr::group_by(site_id) |>
  dplyr::mutate(prev_after = dplyr::lag(after), prev_before = dplyr::lag(before)) |>
  dplyr::ungroup() |>
  dplyr::filter(!is.na(prev_after)) |>
  dplyr::mutate(
    interval_days       = as.numeric(difftime(after, prev_after, units = "days")),
    interval_min_days   = as.numeric(difftime(before, prev_after, units = "days")),
    interval_max_days   = as.numeric(difftime(after, prev_before, units = "days"))
  )

caveat <- paste0("Each update is only known to lie between the two listings that bracket it, so each ",
                 "interval is known only to within the gaps between listings: interval_days uses the ",
                 "listings at which the updates were first seen; the true interval lies between ",
                 "interval_min_days and interval_max_days.")
summarise_hub <- function(field) {
  listed <- dplyr::bind_rows(lapply(dat, function(d) d[, c("site_id", field)])) |> dplyr::distinct() |>
    dplyr::count(hub = .data[[field]], name = "n_sites_ever_listed")
  upd <- updates |> dplyr::group_by(hub = .data[[field]]) |>
    dplyr::summarise(n_sites_updated_at_least_once = dplyr::n_distinct(site_id),
                     n_site_updates = dplyr::n(), .groups = "drop")
  iv <- intervals |> dplyr::group_by(hub = .data[[field]]) |>
    dplyr::summarise(n_sites_with_2plus_updates = dplyr::n_distinct(site_id), n_intervals = dplyr::n(),
                     median_interval_days = stats::median(interval_days),
                     min_interval_days = min(interval_days), max_interval_days = max(interval_days),
                     median_interval_min_days = stats::median(interval_min_days),
                     median_interval_max_days = stats::median(interval_max_days),
                     smallest_possible_interval_days = min(interval_min_days),
                     largest_possible_interval_days = max(interval_max_days), .groups = "drop")
  listed |> dplyr::left_join(upd, by = "hub") |> dplyr::left_join(iv, by = "hub") |>
    dplyr::mutate(hub_field = field, .before = 1) |>
    dplyr::mutate(dplyr::across(c(n_sites_updated_at_least_once, n_site_updates, n_sites_with_2plus_updates, n_intervals),
                                ~ dplyr::coalesce(.x, 0L)))
}
int_tbl <- dplyr::bind_rows(summarise_hub("data_hub"), summarise_hub("product_source_network")) |>
  dplyr::mutate(dplyr::across(dplyr::where(is.numeric), ~ round(.x, 1)), caveat = caveat)
int_out <- file.path(SM_TABLES, "shuttle_update_intervals.csv")
readr::write_csv(int_tbl, int_out)

## ---- Metadata ------------------------------------------------------------------
src <- listings$path
note_listings <- paste0(length(files), " listing files read (read-only); ", nrow(listings),
                        " distinct listings after merging same-day byte-identical files.")
write_meta(files_out, files, paste0("Listing files and how they were merged. ", note_listings))
write_meta(ev_out, src, paste0("One row per site and change between consecutive listings (rules in ",
                               "SHUTTLE_MONITOR/code/00_config.R::compare_listings()). hub_absent_in_pair = TRUE ",
                               "when the site's data_hub has no rows in one of the two listings. ", note_listings))
write_meta(sum_out, src, paste0("One row per listing: sites by data_hub and product_source_network, and changes ",
                                "since the previous listing. ", note_listings))
write_meta(int_out, src, paste0("Per hub (data_hub and product_source_network): sites updated at least once and ",
                                "intervals between a site's successive updates. ", caveat))

message("Events: ", nrow(events), " rows (", sum(events$hub_absent_in_pair), " in pairs where the site's hub was absent ",
        "from one listing). Wrote: ", ev_out, ", ", sum_out, ", ", int_out, ", ", files_out)
print(table(events$change_type, events$hub_absent_in_pair))
print(as.data.frame(summary_tbl[, c("listing_time", "files_in_listing", "n_sites", "hubs_present", "n_sites_added",
                                    "n_sites_removed", "n_sites_updated")]))
print(as.data.frame(int_tbl[, 1:12]))
