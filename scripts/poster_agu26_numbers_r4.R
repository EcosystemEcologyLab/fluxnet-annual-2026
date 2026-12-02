## scripts/poster_agu26_numbers_r4.R
## AGU26 poster, round 4, step 1: numbers for the poster table.
## (logs/prompts/2026-12-02_agu26_poster_figures_round4.md)
##
## Poster-only output; changes no paper figure, table or snapshot. Reads only.
##
## Today's live listing (SHUTTLE_MONITOR/code/run_listing.R, run twice on
## 2026-12-02 at 08:00 and 08:01) FAILED the monitor's hub guard: the ICOS
## plugin's HTTP response could not be parsed, so no listing was saved. The
## site, IGBP and site-year numbers therefore come from the latest COMPLETE
## listing, SHUTTLE_MONITOR/listings/fluxnet_shuttle_snapshot_20261130T111830.csv
## (30 November 2026). Today's AmeriFlux and TERN counts and the AU-GWW status
## are read from today's Shuttle logs (SHUTTLE_MONITOR/logs/shuttle_listall_
## 20261202T0800*.log), which still report per-hub counts.
##
## Output: review/figures/poster_agu26/poster_numbers_r4.csv (+ .meta.json)
## Run from the repo root: Rscript scripts/poster_agu26_numbers_r4.R

if (file.exists(".env")) dotenv::load_dot_env()
source("R/pipeline_config.R")
source("R/utils.R")
source("R/plot_constants.R")
check_pipeline_config()
suppressPackageStartupMessages({ library(dplyr); library(readr) })

OUT      <- "review/figures/poster_agu26/poster_numbers_r4.csv"
LATEST   <- "SHUTTLE_MONITOR/listings/fluxnet_shuttle_snapshot_20261130T111830.csv"
APR14    <- "data/snapshots/fluxnet_shuttle_snapshot_20260414T154430.csv"
SEP20    <- "data/snapshots/fluxnet_shuttle_snapshot_20260920T102211.csv"
PRESENCE <- "data/snapshots/site_year_data_presence.csv"
TODAY_LOGS <- sort(Sys.glob("SHUTTLE_MONITOR/logs/shuttle_listall_20261202T*.log"))
HUBS <- c("AmeriFlux", "ICOS", "TERN"); GWW <- "AU-GWW"
stopifnot(length(TODAY_LOGS) >= 1, all(file.exists(c(LATEST, APR14, SEP20, PRESENCE))))

rd <- function(f) read_csv(f, show_col_types = FALSE, col_types = cols(.default = "c")) |>
  filter(data_hub %in% HUBS) |>
  mutate(first_year = as.integer(first_year), last_year = as.integer(last_year), sy = last_year - first_year + 1L)
latest <- rd(LATEST); apr14 <- rd(APR14); sep20 <- rd(SEP20)
stopifnot(!anyDuplicated(latest$site_id), !anyDuplicated(apr14$site_id), !anyDuplicated(sep20$site_id))
stopifnot(!GWW %in% latest$site_id, GWW %in% apr14$site_id, GWW %in% sep20$site_id)
gww_sep <- sep20 |> filter(site_id == GWW)

## ---- Today's logs: per-hub counts and the AU-GWW skip ----------------------
today <- lapply(TODAY_LOGS, function(f) {
  x <- readLines(f, warn = FALSE)
  hc <- grep("Data hub counts:", x, value = TRUE)
  stopifnot(length(hc) == 1)
  counts <- regmatches(hc, gregexpr("'[A-Za-z]+': [0-9]+", hc))[[1]]
  tibble(log = f, hub = sub("'([A-Za-z]+)'.*", "\\1", counts), n = as.integer(sub(".*: ", "", counts)),
         gww_skipped = any(grepl("Error processing site AU-GWW: 1 validation error for BadmSiteGeneralInfo", x)),
         icos_error = any(grepl("Plugin 'icos' error in 'get_sites'", x)))
}) |> bind_rows()
stopifnot(all(today$gww_skipped), all(today$icos_error), !any(today$hub == "ICOS"))
## the two runs agree
t1 <- today |> filter(log == TODAY_LOGS[1]); tl <- today |> filter(log == dplyr::last(TODAY_LOGS))
stopifnot(identical(t1$hub, tl$hub), identical(t1$n, tl$n))

## ---- Paper's site-year count (Fig. 2 / collection table) --------------------
presence <- read_csv(PRESENCE, show_col_types = FALSE) |> mutate(has_data = as.logical(has_data), year = as.integer(year))
win <- data_year_window(presence)
paper_sy <- presence |> filter(site_id %in% sep20$site_id, has_data, year >= win$first_year, year <= win$last_year) |> nrow()
stopifnot(paper_sy == 6200L)   # the Fig. 2 gate and data/snapshots/collection_sites_siteyears.csv "Current"

## ---- Rows ---------------------------------------------------------------------
igbp_latest <- PAPER_IGBP_ORDER[PAPER_IGBP_ORDER %in% latest$igbp]
stopifnot(all(latest$igbp %in% PAPER_IGBP_ORDER))
D_SPAN  <- "last_year - first_year + 1 per site, from the listing's first_year and last_year (gap years inside the span count)"
D_PAPER <- paste("paper's count (Fig. 2 and collection_sites_siteyears.csv 'Current'): site-years with at least one month",
                 "of non-NA NEE, GPP, RECO, LE or H (VUT or CUT) in the monthly data (site_year_data_presence.csv, has_data),",
                 sprintf("for the sites in the 20 September 2026 snapshot, years %d-%d", win$first_year, win$last_year))
row <- function(item, listing, hub, value, definition = "", note = "")
  tibble(item, listing, hub, value = as.character(value), definition, note)
by_hub_rows <- function(d, item, listing, note = "") {
  bind_rows(lapply(HUBS, function(h) row(item, listing, h, sum(d$data_hub == h), note = note)),
            row(item, listing, "all", nrow(d), note = note))
}
apr_no_gww <- apr14 |> filter(site_id != GWW)
latest_gww <- bind_rows(latest, gww_sep)
out <- bind_rows(
  row("latest_complete_listing", basename(LATEST), "all", "2026-11-30",
      note = "today's (2026-12-02) live listing failed: ICOS plugin HTTP response could not be parsed (two runs); no listing saved"),
  row("sites", basename(LATEST), "all", nrow(latest), note = "as listed (AU-GWW not listed)"),
  row("sites_with_AU-GWW", basename(LATEST), "all", nrow(latest_gww), note = "AU-GWW carried forward from 20 Sep 2026"),
  row("igbp_classes_present_n", basename(LATEST), "all", length(igbp_latest)),
  row("igbp_classes_present", basename(LATEST), "all", paste(igbp_latest, collapse = ";"), note = "PAPER_IGBP_ORDER"),
  row("site_years_span", basename(LATEST), "all", sum(latest$sy), D_SPAN, "as listed (AU-GWW not listed)"),
  row("site_years_span_with_AU-GWW", basename(LATEST), "all", sum(latest_gww$sy), D_SPAN, "AU-GWW carried forward from 20 Sep 2026"),
  row("site_years_paper", basename(SEP20), "all", paper_sy, D_PAPER, sprintf("%d sites", nrow(sep20))),
  row("site_years_span_same_snapshot", basename(SEP20), "all", sum(sep20$sy), D_SPAN,
      "same snapshot as the paper's count, for comparison"),
  by_hub_rows(apr14, "sites_listed_with_AU-GWW", basename(APR14), "AU-GWW listed on 14 Apr"),
  by_hub_rows(apr_no_gww, "sites_listed_without_AU-GWW", basename(APR14)),
  by_hub_rows(latest_gww, "sites_listed_with_AU-GWW", basename(LATEST), "AU-GWW carried forward from 20 Sep 2026"),
  by_hub_rows(latest, "sites_listed_without_AU-GWW", basename(LATEST), "as listed"),
  bind_rows(lapply(seq_len(nrow(t1)), function(i)
    row("sites_returned_today_without_AU-GWW", paste(basename(TODAY_LOGS), collapse = ";"), t1$hub[i], t1$n[i],
        note = "from the Shuttle log 'Data hub counts' line; listing not saved (ICOS failed)"))),
  row("sites_returned_today_without_AU-GWW", paste(basename(TODAY_LOGS), collapse = ";"), "ICOS", NA,
      note = "ICOS plugin error: Expecting ':' delimiter: line 179815 column 1 (char 5967124)"),
  row("AU-GWW_skipped_today", paste(basename(TODAY_LOGS), collapse = ";"), "TERN", "yes",
      note = "TERN plugin: 'Error processing site AU-GWW: 1 validation error for BadmSiteGeneralInfo' (site_name empty) in both runs")
)
write_csv(out, OUT)
write_output_metadata(OUT, input_sources = c(LATEST, APR14, SEP20, PRESENCE, TODAY_LOGS),
  notes = paste("AGU26 poster round 4 step 1 numbers. Today's live listing failed for ICOS (two runs), so site,",
                "IGBP and site-year numbers use the 30 Nov 2026 listing; today's AmeriFlux/TERN counts and the",
                "AU-GWW status are from today's Shuttle logs. Two site-year definitions: see the definition column."))
print(as.data.frame(out[, c("item", "listing", "hub", "value")]), right = FALSE)
