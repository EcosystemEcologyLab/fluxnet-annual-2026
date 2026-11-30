## 00_config.R -- shared setup for SHUTTLE_MONITOR
##
## Side project, NOT part of the FLUXNET Annual Paper 2026 pipeline. It keeps
## a record of when data change on the FLUXNET Shuttle, from listings only
## (no data downloads). It never writes to data/snapshots/ (the paper's
## snapshot directory), never changes .env or the pipeline config, and never
## runs git. Historical listings in data/snapshots/ are read, never modified.
##
## Sourced by the other scripts in this directory; run them from the REPO
## ROOT, e.g. Rscript SHUTTLE_MONITOR/code/01_build_history.R

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(readr)
  library(fs)
  library(jsonlite)
})

SM_ROOT         <- "SHUTTLE_MONITOR"
SM_TABLES       <- file.path(SM_ROOT, "tables")
SM_DOCS         <- file.path(SM_ROOT, "docs")
SM_LOGS         <- file.path(SM_ROOT, "logs")
SM_LISTINGS     <- file.path(SM_ROOT, "listings")
SM_EVENTS_LOG   <- file.path(SM_LOGS, "events_log.csv")
SM_RUN_LOG      <- file.path(SM_LOGS, "run_log.txt")
SM_FAILED_FLAG  <- file.path(SM_LOGS, "LAST_RUN_FAILED")
SM_VERSION_FILE <- file.path(SM_LOGS, "shuttle_version_accepted.txt")

## Read-only sources: the listings already in the repo.
SM_HISTORY_GLOBS <- c("data/snapshots/fluxnet_shuttle_snapshot_*.csv",
                      "data/snapshots/check_only/fluxnet_shuttle_snapshot_*.csv")

SM_EXPECTED_HUBS <- c("AmeriFlux", "ICOS", "TERN")   # same as scripts/01_download.R

for (sub in c("tables", "docs", "logs", "listings")) fs::dir_create(file.path(SM_ROOT, sub))

## Guard: nothing in this project may write under data/snapshots/.
sm_assert_writable <- function(path) {
  p <- fs::path_norm(fs::path_abs(path))
  if (grepl("/data/snapshots(/|$)", p)) {
    stop("SHUTTLE_MONITOR refuses to write under data/snapshots/: ", path, call. = FALSE)
  }
  invisible(path)
}

#' Write a .meta.json companion for one SHUTTLE_MONITOR output file
#'
#' Same fields as the other side projects' write_meta() (RSCOTT_AGU26,
#' WAFNET), without r_session_info, which stays with the paper's
#' outputs/session_info.txt -- this project never writes there.
#' @param output_path Path to the output file.
#' @param input_sources Character vector of inputs.
#' @param notes Free text ("" if none).
#' @return Invisibly, the path written.
write_meta <- function(output_path, input_sources, notes = "") {
  if (!is.character(notes) || length(notes) != 1) stop("write_meta(): notes must be a single string.")
  meta <- list(
    run_datetime_utc = format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
    pipeline_version = tryCatch(system("git rev-parse --short HEAD", intern = TRUE, ignore.stderr = TRUE),
                                error = function(e) NA_character_, warning = function(w) NA_character_),
    input_sources    = as.list(input_sources),
    notes            = notes
  )
  meta_path <- sm_assert_writable(paste0(tools::file_path_sans_ext(output_path), ".meta.json"))
  writeLines(jsonlite::toJSON(meta, pretty = TRUE, auto_unbox = TRUE), meta_path)
  invisible(meta_path)
}

#' Timestamp encoded in a listing file name (local time, as written by the Shuttle tools)
listing_time <- function(path) {
  as.POSIXct(sub(".*fluxnet_shuttle_snapshot_([0-9]{8}T[0-9]{6})\\.csv$", "\\1", basename(path)),
             format = "%Y%m%dT%H%M%S", tz = "")
}

#' Read one listing with every column as character
read_listing <- function(path) {
  d <- readr::read_csv(path, show_col_types = FALSE, col_types = readr::cols(.default = "c"))
  need <- c("site_id", "data_hub", "product_source_network", "fluxnet_product_name", "product_id", "last_year")
  miss <- setdiff(need, names(d))
  if (length(miss) > 0) stop("Listing ", path, " lacks column(s): ", paste(miss, collapse = ", "), call. = FALSE)
  if (anyDuplicated(d$site_id)) stop("Listing ", path, " has duplicate site_id rows.", call. = FALSE)
  d
}

#' Split a product file name into its year range and version
#'
#' Names look like AMF_AR-Bal_FLUXNET_2012-2013_v1.3_r1.zip.
parse_product_name <- function(x) {
  re <- "^([A-Z]+)_(.+)_FLUXNET_([0-9]{4})-([0-9]{4})_v([0-9.]+)_r([0-9]+)\\.zip$"
  ok <- grepl(re, x)
  tibble::tibble(
    parsed     = ok,
    year_range = ifelse(ok, sub(re, "\\3-\\4", x), NA_character_),
    version    = ifelse(ok, sub(re, "v\\5_r\\6", x), NA_character_)
  )
}

#' Compare two listings site by site
#'
#' Rules (used for the history and for the weekly monitor alike):
#'   added / removed           -- site_id present in only one listing
#'   product_name              -- fluxnet_product_name differs; change_detail says
#'                                whether the version (v.._r..), the year range, or
#'                                both changed ("other" if neither parsed part did)
#'   product_id                -- product_id differs
#'   last_year                 -- last_year differs
#' One row per site and change. hub_absent_in_pair is TRUE when the site's
#' data_hub has no rows at all in one of the two listings (a whole hub
#' missing from a listing, not a site-level change).
#' @param old,new Listings (data frames from read_listing()).
#' @param t_old,t_new Listing times (POSIXct).
#' @return A tibble of events (possibly zero rows).
compare_listings <- function(old, new, t_old, t_new) {
  fmt <- function(t) format(t, "%Y-%m-%dT%H:%M:%S")
  hubs_old <- unique(old$data_hub); hubs_new <- unique(new$data_hub)
  base_cols <- c("site_id", "data_hub", "product_source_network")
  ev <- list()

  add <- dplyr::anti_join(new, old, by = "site_id")
  if (nrow(add)) ev$add <- add |> dplyr::transmute(dplyr::across(dplyr::all_of(base_cols)), change_type = "added",
                                                   change_detail = NA_character_, old_value = NA_character_,
                                                   new_value = fluxnet_product_name)
  rem <- dplyr::anti_join(old, new, by = "site_id")
  if (nrow(rem)) ev$rem <- rem |> dplyr::transmute(dplyr::across(dplyr::all_of(base_cols)), change_type = "removed",
                                                   change_detail = NA_character_, old_value = fluxnet_product_name,
                                                   new_value = NA_character_)

  both <- dplyr::inner_join(old, new, by = "site_id", suffix = c("_old", "_new"))
  both <- both |> dplyr::mutate(data_hub = data_hub_new, product_source_network = product_source_network_new)

  pn <- both |> dplyr::filter(fluxnet_product_name_old != fluxnet_product_name_new)
  if (nrow(pn)) {
    po <- parse_product_name(pn$fluxnet_product_name_old); pw <- parse_product_name(pn$fluxnet_product_name_new)
    v_ch <- po$version != pw$version; y_ch <- po$year_range != pw$year_range
    detail <- dplyr::case_when(!po$parsed | !pw$parsed ~ "unparsed",
                               v_ch & y_ch ~ "both", v_ch ~ "version", y_ch ~ "year_range", TRUE ~ "other")
    ev$pn <- pn |> dplyr::transmute(dplyr::across(dplyr::all_of(base_cols)), change_type = "product_name",
                                    change_detail = detail, old_value = fluxnet_product_name_old,
                                    new_value = fluxnet_product_name_new)
  }
  pid <- both |> dplyr::filter(product_id_old != product_id_new)
  if (nrow(pid)) ev$pid <- pid |> dplyr::transmute(dplyr::across(dplyr::all_of(base_cols)), change_type = "product_id",
                                                   change_detail = NA_character_, old_value = product_id_old,
                                                   new_value = product_id_new)
  ly <- both |> dplyr::filter(last_year_old != last_year_new)
  if (nrow(ly)) ev$ly <- ly |> dplyr::transmute(dplyr::across(dplyr::all_of(base_cols)), change_type = "last_year",
                                                change_detail = NA_character_, old_value = last_year_old,
                                                new_value = last_year_new)

  out <- dplyr::bind_rows(ev)
  if (nrow(out) == 0) {
    out <- tibble::tibble(site_id = character(), data_hub = character(), product_source_network = character(),
                          change_type = character(), change_detail = character(), old_value = character(),
                          new_value = character())
  }
  out |>
    dplyr::mutate(listing_before = fmt(t_old), listing_after = fmt(t_new),
                  hub_absent_in_pair = !(data_hub %in% hubs_old) | !(data_hub %in% hubs_new)) |>
    dplyr::arrange(site_id, change_type)
}
