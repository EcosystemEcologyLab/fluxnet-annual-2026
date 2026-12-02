## NOTE (2026-12-02): the figures this script made are archived in
## SHUTTLE_MONITOR/figures/archive/2026-12-02/. Its output path is unchanged, so a
## rerun would write new copies to figures/.
##
## 02_growth.R -- sites and site-years listed on the FLUXNET Shuttle over time
##
## Side project, NOT part of the paper pipeline. Reads (never modifies) the
## listings in data/snapshots/, data/snapshots/check_only/ and
## SHUTTLE_MONITOR/listings/. Keeps one listing per calendar day (the LAST
## file that day), leaves out any listing in which a whole expected hub
## (AmeriFlux, ICOS, TERN) has no rows, and writes:
##   tables/shuttle_growth.csv            one row per listing and hub
##   figures/fig_shuttle_growth.{pdf,png} two panels: sites, site-years
##   figures/fig_shuttle_growth.legend.txt
## each with a .meta.json companion. A site's site-years are
## last_year - first_year + 1.
##
## Run from the repo root: Rscript SHUTTLE_MONITOR/code/02_growth.R

source("SHUTTLE_MONITOR/code/00_config.R")
suppressPackageStartupMessages(library(ggplot2))

SM_FIGURES <- file.path(SM_ROOT, "figures")
fs::dir_create(SM_FIGURES)

## Okabe-Ito; checked with the dataviz palette validator (light surface):
## CVD and normal-vision separation pass; orange is < 3:1 contrast against
## white, so hub identity is also carried by the legend and the table.
HUB_COLOURS <- c(AmeriFlux = "#0072B2", ICOS = "#E69F00", TERN = "#009E73")

## ---- Listing files, one per day (the last that day) ---------------------------
globs <- c(SM_HISTORY_GLOBS, file.path(SM_LISTINGS, "fluxnet_shuttle_snapshot_*.csv"))
files <- sort(unique(unlist(lapply(globs, Sys.glob))))
message("Listing files found: ", length(files))

file_tbl <- tibble::tibble(path = files, time = listing_time(files)) |>
  dplyr::mutate(day = as.Date(format(time, "%Y-%m-%d"))) |>
  dplyr::arrange(time) |>
  dplyr::group_by(day) |>
  dplyr::mutate(n_files_that_day = dplyr::n(), kept = time == max(time)) |>
  dplyr::ungroup()
if (any(is.na(file_tbl$time))) stop("Could not parse a time from: ",
                                    paste(file_tbl$path[is.na(file_tbl$time)], collapse = ", "))
daily <- file_tbl |> dplyr::filter(kept)
message("Listings after one per day (last file): ", nrow(daily))

## ---- Per-listing, per-hub counts ---------------------------------------------
checks <- list()
per_listing <- lapply(seq_len(nrow(daily)), function(i) {
  d <- read_listing(daily$path[i])
  fy <- suppressWarnings(as.integer(d$first_year))
  ly <- suppressWarnings(as.integer(d$last_year))
  checks[[i]] <<- tibble::tibble(
    file = daily$path[i], n_rows = nrow(d),
    n_first_year_na = sum(is.na(fy)), n_last_year_na = sum(is.na(ly)),
    n_last_before_first = sum(ly < fy, na.rm = TRUE),
    other_hubs = paste(setdiff(unique(d$data_hub), SM_EXPECTED_HUBS), collapse = ";"),
    hubs_missing = paste(setdiff(SM_EXPECTED_HUBS, unique(d$data_hub)), collapse = ";"))
  tibble::tibble(data_hub = d$data_hub, site_years = ly - fy + 1L) |>
    dplyr::filter(data_hub %in% SM_EXPECTED_HUBS) |>
    dplyr::group_by(data_hub) |>
    dplyr::summarise(n_sites = dplyr::n(), n_site_years = sum(site_years), .groups = "drop") |>
    tidyr::complete(data_hub = SM_EXPECTED_HUBS, fill = list(n_sites = 0L, n_site_years = 0L)) |>
    dplyr::mutate(listing_date = daily$day[i],
                  listing_time = format(daily$time[i], "%Y-%m-%dT%H:%M:%S"),
                  listing_file = daily$path[i], .before = 1)
})
checks <- dplyr::bind_rows(checks)
print(as.data.frame(checks))
if (any(checks$n_first_year_na + checks$n_last_year_na > 0)) {
  stop("first_year or last_year missing or non-integer in a listing; see the table above.")
}

all_rows <- dplyr::bind_rows(per_listing)
omitted <- checks |> dplyr::filter(hubs_missing != "")
growth <- all_rows |>
  dplyr::filter(!listing_file %in% omitted$file) |>
  dplyr::mutate(data_hub = factor(data_hub, levels = SM_EXPECTED_HUBS)) |>
  dplyr::arrange(listing_date, data_hub) |>
  dplyr::mutate(data_hub = as.character(data_hub))
message("Listings omitted (a whole hub missing): ",
        if (nrow(omitted)) paste0(basename(omitted$file), " [", omitted$hubs_missing, "]", collapse = ", ") else "none")
message("Listings used: ", dplyr::n_distinct(growth$listing_file))

tab_path <- sm_assert_writable(file.path(SM_TABLES, "shuttle_growth.csv"))
readr::write_csv(growth, tab_path)
write_meta(tab_path, input_sources = unique(growth$listing_file),
           notes = paste0("One listing per calendar day (the last file that day). site-years = last_year - first_year + 1, ",
                          "summed per data_hub. Listings omitted because a whole hub had no rows: ",
                          if (nrow(omitted)) paste0(omitted$file, " (", omitted$hubs_missing, " missing)", collapse = "; ") else "none",
                          ". Same-day files not used (an earlier file the same day): ",
                          paste(file_tbl$path[!file_tbl$kept], collapse = "; "), "."))

## ---- Figure ------------------------------------------------------------------
long <- growth |>
  tidyr::pivot_longer(c(n_sites, n_site_years), names_to = "measure", values_to = "value") |>
  dplyr::mutate(panel = factor(ifelse(measure == "n_sites", "(a) Sites listed", "(b) Site-years listed"),
                               levels = c("(a) Sites listed", "(b) Site-years listed")),
                data_hub = factor(data_hub, levels = SM_EXPECTED_HUBS)) |>
  dplyr::arrange(panel, listing_date, data_hub) |>
  dplyr::group_by(panel, listing_date) |>
  dplyr::mutate(ymax = cumsum(value), ymin = ymax - value) |>
  dplyr::ungroup()

## Step expansion: each listing's value holds until the next listing date.
dates <- sort(unique(long$listing_date))
step <- long |>
  dplyr::group_by(panel, data_hub) |>
  dplyr::arrange(listing_date, .by_group = TRUE) |>
  dplyr::reframe(
    x    = as.Date(c(rbind(listing_date, dplyr::lead(listing_date, default = dplyr::last(listing_date))))[-(2 * dplyr::n())]),
    ymin = c(rbind(ymin, ymin))[-(2 * dplyr::n())],
    ymax = c(rbind(ymax, ymax))[-(2 * dplyr::n())],
    start = rep(c(TRUE, FALSE), dplyr::n())[-(2 * dplyr::n())]   # TRUE = the point drawn at a listing's own date
  )

totals <- long |>
  dplyr::group_by(panel, listing_date) |>
  dplyr::summarise(total = sum(value), .groups = "drop")
ends <- totals |>
  dplyr::group_by(panel) |>
  dplyr::filter(listing_date %in% range(listing_date)) |>
  ## first total to the left of its dot, latest to the right, vertically centred
  dplyr::mutate(hjust = ifelse(listing_date == min(listing_date), 1, 0),
                nudge = ifelse(listing_date == min(listing_date), -4, 4),
                label = format(total, big.mark = ",")) |>
  dplyr::ungroup()

ink <- "#2B2B2B"
p <- ggplot() +
  geom_ribbon(data = step, aes(x, ymin = ymin, ymax = ymax, fill = data_hub),
              colour = "white", linewidth = 0.25, outline.type = "upper") +
  geom_point(data = totals, aes(listing_date, total), colour = ink, size = 0.9) +
  geom_text(data = ends, aes(listing_date + nudge, total, label = label, hjust = hjust),
            vjust = 0.5, size = 2.6, colour = ink) +
  facet_wrap(~panel, nrow = 1, scales = "free_y") +
  scale_fill_manual(values = HUB_COLOURS, name = NULL) +
  scale_x_date(date_breaks = "2 months", date_labels = "%b\n%Y",
               expand = expansion(mult = c(0.13, 0.13))) +
  scale_y_continuous(labels = function(v) format(v, big.mark = ",", scientific = FALSE),
                     expand = expansion(mult = c(0, 0.06))) +
  labs(x = NULL, y = NULL) +
  theme_minimal(base_size = 8) +
  theme(panel.grid.minor = element_blank(), panel.grid.major.x = element_blank(),
        panel.grid.major.y = element_line(colour = "#E6E6E6", linewidth = 0.25),
        axis.ticks.x = element_line(colour = "#9A9A9A", linewidth = 0.25),
        axis.text = element_text(colour = "#555555"),
        strip.text = element_text(hjust = 0, face = "bold", size = 8, colour = ink),
        legend.position = "bottom", legend.key.size = unit(8, "pt"),
        legend.margin = margin(0, 0, 0, 0), legend.box.spacing = unit(2, "pt"),
        panel.spacing = unit(14, "pt"),
        plot.background = element_rect(fill = "white", colour = NA),
        plot.margin = margin(4, 8, 2, 4))

## ---- Check figure totals against the table ------------------------------------
b <- ggplot_build(p)
pts <- b$data[[2]] |> dplyr::transmute(PANEL = as.integer(PANEL), x = as.Date(x, origin = "1970-01-01"), y)
tab_tot <- growth |>
  dplyr::group_by(listing_date) |>
  dplyr::summarise(n_sites = sum(n_sites), n_site_years = sum(n_site_years), .groups = "drop")
fig_sites <- pts |> dplyr::filter(PANEL == 1) |> dplyr::arrange(x)
fig_sy    <- pts |> dplyr::filter(PANEL == 2) |> dplyr::arrange(x)
lab <- b$data[[3]] |> dplyr::transmute(PANEL = as.integer(PANEL), label = as.character(label))
exp_lab <- c(format(tab_tot$n_sites[c(1, nrow(tab_tot))], big.mark = ","),
             format(tab_tot$n_site_years[c(1, nrow(tab_tot))], big.mark = ","))
ok <- c(
  dots_dates_sites = identical(fig_sites$x, tab_tot$listing_date),
  dots_dates_sy    = identical(fig_sy$x, tab_tot$listing_date),
  dots_sites       = isTRUE(all.equal(fig_sites$y, as.numeric(tab_tot$n_sites))),
  dots_site_years  = isTRUE(all.equal(fig_sy$y, as.numeric(tab_tot$n_site_years))),
  labels           = setequal(trimws(lab$label), trimws(exp_lab)) && nrow(lab) == 4,
  ## stacked area top at each listing date equals the table total
  area_tops        = {
    top <- step |> dplyr::filter(start) |> dplyr::group_by(panel, x) |>
      dplyr::summarise(t = max(ymax), .groups = "drop") |> dplyr::arrange(panel, x)
    identical(top$x[top$panel == "(a) Sites listed"], tab_tot$listing_date) &&
      isTRUE(all.equal(top$t[top$panel == "(a) Sites listed"], as.numeric(tab_tot$n_sites))) &&
      isTRUE(all.equal(top$t[top$panel == "(b) Site-years listed"], as.numeric(tab_tot$n_site_years)))
  }
)
print(ok)
if (!all(ok)) stop("Figure totals do not match tables/shuttle_growth.csv: ", paste(names(ok)[!ok], collapse = ", "))
message("Figure totals match the table: dots, end labels and stacked-area tops.")

## ---- Write --------------------------------------------------------------------
W <- 7; H <- 3
png_path <- sm_assert_writable(file.path(SM_FIGURES, "fig_shuttle_growth.png"))
pdf_path <- sm_assert_writable(file.path(SM_FIGURES, "fig_shuttle_growth.pdf"))
ggsave(png_path, p, width = W, height = H, dpi = 300, bg = "white")
## cairo_pdf is unavailable on this machine (no XQuartz); Quartz PDF embeds Helvetica.
grDevices::quartz(type = "pdf", file = pdf_path, width = W, height = H, bg = "white")
print(p)
invisible(grDevices::dev.off())

day_text <- function(d) paste(as.integer(format(d, "%d")), format(d, "%B %Y"))
first_d <- day_text(min(tab_tot$listing_date))
last_d  <- day_text(max(tab_tot$listing_date))
legend_txt <- paste0(
  "Sites and site-years listed on the FLUXNET Shuttle, by hub, ", first_d, " to ", last_d, ". ",
  "(a) Number of sites listed. (b) Number of site-years listed, where a site's site-years are ",
  "last_year - first_year + 1 as given in the listing. Areas are stacked by hub (AmeriFlux, ICOS, TERN; ",
  "data_hub field) and drawn as steps: each listing's value holds until the next listing. Dots mark the ",
  nrow(tab_tot), " listings used (one per calendar day, the last file that day); numbers give the totals ",
  "at the first and latest listing. ",
  if (nrow(omitted)) paste0("Listings in which a whole hub had no rows are omitted (",
                            paste0(day_text(as.Date(format(listing_time(omitted$file), "%Y-%m-%d"))),
                                   ", ", omitted$hubs_missing, " missing", collapse = "; "), "). ") else "",
  "The listing dates are irregular, so a change can have happened at any time between two dots. ",
  "Source: fluxnet_shuttle_snapshot_*.csv listings in data/snapshots/, data/snapshots/check_only/ and ",
  "SHUTTLE_MONITOR/listings/; table: SHUTTLE_MONITOR/tables/shuttle_growth.csv.")
leg_path <- sm_assert_writable(file.path(SM_FIGURES, "fig_shuttle_growth.legend.txt"))
writeLines(strwrap(legend_txt, 100), leg_path)

fig_inputs <- c(unique(growth$listing_file), tab_path, "SHUTTLE_MONITOR/code/02_growth.R")
fig_notes <- paste0("7 x 3 in; PNG 300 dpi, PDF via Quartz. Totals checked programmatically against ",
                    tab_path, " (dots, end labels, stacked-area tops). Omitted listings: ",
                    if (nrow(omitted)) paste(omitted$file, collapse = "; ") else "none", ".")
write_meta(png_path, fig_inputs, fig_notes)   # fig_shuttle_growth.meta.json serves png and pdf (same base name)
message("Wrote ", tab_path, ", ", png_path, ", ", pdf_path, ", ", leg_path)

## Totals at the first and latest listing, by hub (for the report)
print(as.data.frame(growth |> dplyr::filter(listing_date %in% range(listing_date))))
print(as.data.frame(tab_tot))
