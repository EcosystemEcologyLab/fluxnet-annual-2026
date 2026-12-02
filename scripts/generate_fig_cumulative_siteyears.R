## generate_fig_cumulative_siteyears.R
## Figure 2: cumulative site-years by IGBP class, with a framed record-length
## inset (rebuilt 2026-10-12 -- logs/prompts/2026-10-12_renumber_figures.md).
##
## Rebuild history:
##  - Figure stage 2 (2026-10-02): promoted to its own main-text figure,
##    single panel, no inset, 89mm, pinned snapshot 20260901T094522.
##  - 2026-10-12 renumber: rebuilt to match Dave's edited mockup
##    (review/figures/candidates/fig_02alt_mockup_dave_02.png) -- a framed
##    inset (the S6-style record-length histogram, via
##    fig_record_length_histogram(), R/figures/fig_network_growth.R) in the
##    upper left of the main panel, with a single-column IGBP legend inside
##    the inset's own frame. The three historical-release dashed lines
##    (2000/2007/2015) are removed from the main panel; the Marconi line and
##    label are recoloured dark grey (#404040) so La Thuile (red) and
##    FLUXNET2015 (blue) read unambiguously without them. 120x120mm (not the
##    89mm save_nature_figure() ceiling -- see save_candidate() below).
##  - Snapshot: moved from the old pinned fluxnet_shuttle_snapshot_
##    20260901T094522.csv to the latest snapshot
##    (fluxnet_shuttle_snapshot_20260920T102211.csv), per the "latest
##    snapshot is the default" decision (docs/decisions_pending.md
##    2026-10-12) -- this script had no documented pin reason of its own
##    (unlike scripts/supp_stage2_record_length_collections_figure.R, which
##    stays pinned for S6/S1 stability). Both snapshots carry the same 781
##    sites; gates below confirm the switch changes nothing material.
##
## Output: review/figures/draft_manuscript_v1/fig_02_cumulative_siteyears_igbp.png/.pdf/.legend.txt/.meta.json
## Superseded files (the pre-rebuild, 5 October version): moved to
## review/figures/draft_manuscript_v1/deprecated/fig_02_cumulative_siteyears_igbp_20261005.*
##
## Gates (stop, do not save, on any mismatch): main panel 6,200 site-years;
## inset 781 sites; threshold counts 483 / 225 / 63 (same gates as the
## candidate this rebuild is based on,
## scripts/generate_fig02alt_cumulative_siteyears_record_length_inset.R).

if (file.exists(".env")) {
  library(dotenv)
  dotenv::load_dot_env()
}
source("R/pipeline_config.R")
source("R/utils.R")
source("R/plot_constants.R")
source("R/figures/fig_network_growth.R")
source("R/nature_format.R")
source("R/presentation_format.R")
source("R/poster_format.R")
check_pipeline_config()

suppressPackageStartupMessages({
  library(dplyr); library(readr); library(ggplot2); library(readxl); library(tidyr)
  library(patchwork); library(fs)
})

msg <- function(...) message(format(Sys.time(), "[%Y-%m-%d %H:%M:%S]"), " ", ...)
msg("=== Figure 2: cumulative site-years by IGBP, with framed record-length inset ===")

OUT_DIR  <- file.path("review", "figures", "draft_manuscript_v1")
OUT_STEM <- file.path(OUT_DIR, "fig_02_cumulative_siteyears_igbp")
fs::dir_create(OUT_DIR)

SNAP_FILE <- "data/snapshots/fluxnet_shuttle_snapshot_20260920T102211.csv"
if (!file.exists(SNAP_FILE)) stop("Latest snapshot not found: ", SNAP_FILE, call. = FALSE)
msg("Using snapshot (latest): ", SNAP_FILE)
shuttle_meta <- read_csv(SNAP_FILE, show_col_types = FALSE)
if (dplyr::n_distinct(shuttle_meta$site_id) != 781L) {
  stop("Expected 781 sites in ", SNAP_FILE, ", got ", dplyr::n_distinct(shuttle_meta$site_id), call. = FALSE)
}

sites_marconi     <- read_csv("data/snapshots/sites_marconi_clean.csv", show_col_types = FALSE) |>
  left_join(read_csv("data/snapshots/years_marconi.csv", show_col_types = FALSE), by = "site_id")
sites_la_thuile   <- read_csv("data/snapshots/sites_la_thuile_clean.csv", show_col_types = FALSE) |>
  left_join(read_csv("data/snapshots/years_la_thuile.csv", show_col_types = FALSE), by = "site_id")
sites_fluxnet2015 <- read_csv("data/snapshots/sites_fluxnet2015_clean.csv", show_col_types = FALSE) |>
  left_join(read_csv("data/snapshots/years_fluxnet2015.csv", show_col_types = FALSE), by = "site_id")

presence_df <- read_csv(file.path(FLUXNET_DATA_ROOT, "snapshots", "site_year_data_presence.csv"),
                         show_col_types = FALSE) |>
  mutate(year = as.integer(.data$year), has_data = as.logical(.data$has_data))
msg("Loaded presence_df: ", nrow(presence_df), " rows")

## ---- La Thuile actual year-indicator presence (not first-to-last span) -----
## Correct total 965 site-years -- see R/figures/fig_network_growth.R docs.
la_thuile_xlsx        <- read_excel("data/lists/LaThuileList.xlsx")
la_thuile_yr_cols     <- names(la_thuile_xlsx)[grepl("^[0-9]{4}$", names(la_thuile_xlsx))]
la_thuile_year_matrix <- la_thuile_xlsx |>
  dplyr::select(site_id = "SITE", dplyr::all_of(la_thuile_yr_cols)) |>
  tidyr::pivot_longer(cols = dplyr::all_of(la_thuile_yr_cols), names_to = "year", values_to = "flag") |>
  dplyr::mutate(year = as.integer(.data$year), present = !is.na(.data$flag) & .data$flag == 1)
msg("Loaded La Thuile year-indicator matrix: ",
    sum(la_thuile_year_matrix$present), " site-years (expect 965)")

## =============================================================================
## Gate checks -- stop, do not save, on any mismatch
## =============================================================================
window <- data_year_window(presence_df)
siteyears_plotted <- presence_df |>
  dplyr::filter(has_data, year >= window$first_year, year <= window$last_year) |>
  dplyr::left_join(
    shuttle_meta |> dplyr::distinct(site_id, .keep_all = TRUE) |> dplyr::select(site_id, igbp),
    by = "site_id"
  ) |>
  dplyr::filter(!is.na(igbp), igbp %in% PAPER_IGBP_ORDER)
main_total_siteyears <- nrow(siteyears_plotted)
msg("Main panel total site-years (", window$first_year, "-", window$last_year, "): ", main_total_siteyears)

record_length <- fig_record_length_histogram(
  site_meta           = shuttle_meta,
  presence_df         = presence_df,
  thresholds          = c(5L, 10L, 20L),
  base_size           = NATURE_SMALL_PT,
  show_legend         = FALSE,
  show_thresh_labels  = FALSE,
  x_label             = NULL,
  y_label             = "Sites"
)
msg("Inset sites: ", record_length$n_sites,
    "; threshold counts (>=5,>=10,>=20): ", paste(record_length$thresh_counts, collapse = ", "))

gate_issues <- character(0)
if (main_total_siteyears != 6200L) {
  gate_issues <- c(gate_issues, paste0("main panel total site-years = ", main_total_siteyears, ", expected 6200"))
}
if (record_length$n_sites != 781L) {
  gate_issues <- c(gate_issues, paste0("inset n_sites = ", record_length$n_sites, ", expected 781"))
}
if (!identical(as.integer(record_length$thresh_counts), c(483L, 225L, 63L))) {
  gate_issues <- c(gate_issues, paste0("inset threshold counts = ",
                                        paste(record_length$thresh_counts, collapse = ", "),
                                        ", expected 483, 225, 63"))
}
if (length(gate_issues) > 0L) {
  stop("Gate check FAILED -- not saving any output:\n  - ", paste(gate_issues, collapse = "\n  - "), call. = FALSE)
}
msg("Gate checks PASSED: 6200 main-panel site-years; 781 inset sites; thresholds 483/225/63.")

## =============================================================================
## Build panels
## =============================================================================

## ---- Main panel: no release-year dashed lines; Marconi dark grey -----------
main_panel <- fig_cumulative_siteyears_igbp(
  presence_df              = presence_df,
  shuttle_meta              = shuttle_meta,
  sites_marconi             = sites_marconi,
  sites_la_thuile           = sites_la_thuile,
  sites_fluxnet2015         = sites_fluxnet2015,
  base_size                 = 9L,
  la_thuile_year_matrix     = la_thuile_year_matrix,
  show_release_year_lines   = FALSE,
  marconi_colour            = "#404040"
) +
  nature_theme(base_size = NATURE_BASE_PT) +
  ggplot2::theme(
    legend.position  = "none",   # the shared legend is drawn inside the inset's frame instead
    plot.margin      = ggplot2::margin(t = 5.5, r = 14, b = 5.5, l = 5.5, unit = "pt")
  )

## ---- Inset footprint, in main-panel data coordinates -----------------------
## Matches review/figures/candidates/fig_02alt_mockup_dave_02.png (measured
## directly from the mockup PNG's own pixel geometry: panel border, inset
## border, and axis tick-label positions -- not eyeballed) -- a large, framed
## box filling most of the upper-left quadrant, flush with the panel's top
## and left edges. Converted to npc via the main panel's own scale_x/y_
## continuous() expansion (1% each side on x; 0/18% on y), exactly as the
## candidate inset script does, so the footprint stays correct if the
## data-driven year window or y-axis max ever changes.
##
## The mockup's own bottom edge measured at ~y=1,894 cumulative site-years --
## checked directly against this script's actual data (not assumed): the
## main-panel stacked-area cumulative total reaches 1,968 site-years by year
## 2012 (the inset's right edge), which would sit INSIDE a box bottomed at
## 1,894. Kept at y=2,300 instead -- the same bottom edge already proven
## clear (332 site-years of margin at the right edge) in the Figure 2 inset
## candidate's revision 2 (logs/prompts/2026-10-12_fig02_inset_rev2.md) --
## rather than reproduce the mockup's unsafe literal value. The top edge
## follows the mockup up to near the panel's own top (y=7,200 of a ~7,316
## max), taller than the candidate's y=7,000, since the candidate's bottom
## edge (2,300) is unchanged and Dave's mockup asks for the inset to fill
## more of the available vertical space.
x_expand_half <- 0.01 * (window$last_year - window$first_year)
x_lo <- window$first_year - x_expand_half
x_hi <- window$last_year  + x_expand_half
npc_x <- function(year) (year - x_lo) / (x_hi - x_lo)

y_hi <- main_total_siteyears * 1.18   # scale_y_continuous(expand = c(0, 0.18)) in fig_cumulative_siteyears_igbp()
npc_y <- function(siteyears) siteyears / y_hi

INSET_LEFT   <- npc_x(1992)
INSET_RIGHT  <- npc_x(2012)
INSET_BOTTOM <- npc_y(2300)
INSET_TOP    <- npc_y(7200)
msg("Inset footprint (npc): left=", round(INSET_LEFT, 3), " right=", round(INSET_RIGHT, 3),
    " bottom=", round(INSET_BOTTOM, 3), " top=", round(INSET_TOP, 3),
    " (", round(100 * (INSET_RIGHT - INSET_LEFT), 1), "% width x ",
    round(100 * (INSET_TOP - INSET_BOTTOM), 1), "% height of the panel)")

## ---- Legend: single-column IGBP key, INSIDE the inset's own frame ----------
## Unlike the candidate (whose legend could extend past the inset's own right
## edge, capped only by the 2015 reference line), the rebuilt figure's legend
## box is a strict sub-rectangle of [INSET_LEFT, INSET_RIGHT] x [INSET_BOTTOM,
## INSET_TOP] -- "single-column IGBP key inside the inset", per Dave's
## mockup -- so it can never newly overlap main-panel data beyond what the
## inset itself already, legitimately covers; the only remaining check is
## that it stays clear of the histogram's own bars (verified after
## rendering -- see run report / SESSION_LOG.md).
## Fractions measured directly from the mockup's own legend swatch/title
## pixel positions within the inset's cropped pixel box (title "IGBP" flush
## at the inset's own top edge; last legend row ends about 13% up from the
## inset's own bottom edge; swatches begin about 74% across the inset's own
## width).
LEGEND_LEFT   <- INSET_LEFT   + 0.74 * (INSET_RIGHT - INSET_LEFT)
LEGEND_RIGHT  <- INSET_RIGHT  - 0.015 * (INSET_RIGHT - INSET_LEFT)
LEGEND_BOTTOM <- INSET_BOTTOM + 0.13  * (INSET_TOP - INSET_BOTTOM)
LEGEND_TOP    <- INSET_TOP    - 0.02  * (INSET_TOP - INSET_BOTTOM)

## Frame line weight: same as nature_theme()'s default panel.border weight
## (the main panel's own frame), per "inset frame at the main panel's frame
## line weight".
FRAME_LWD <- nature_lwd((NATURE_LINEWIDTH_MIN + NATURE_LINEWIDTH_MAX) / 2)

## A near-empty theme_void() plot carrying only the legend -- same mechanism
## as the Figure 2 inset candidate's legend_panel() (keeps absolute pt/mm
## sizes regardless of its assigned inset box; see that script's comments for
## why a raw extracted grob was rejected). Rev2 fixes carried over unchanged:
## alpha = 0.8 keys matching the plotted fills' own alpha, and geom_tile()
## (not geom_point()) so legend.key.size alone governs key size, set here to
## about one text-line tall.
legend_panel <- function(legend_size) {
  key_mm <- legend_size * 0.37   # ~1 text line height in mm (1pt = 0.3528mm; a little slack for ascenders)
  ggplot2::ggplot(record_length$hist_df, ggplot2::aes(x = 1, y = 1, fill = .data$igbp)) +
    ggplot2::geom_tile(alpha = 0) +
    scale_fill_paper_igbp(name = "IGBP", na.value = "grey70") +
    ggplot2::guides(fill = ggplot2::guide_legend(
      override.aes = list(alpha = 0.8),   # matches geom_area()/geom_histogram()'s own alpha = 0.8
      ncol = 1
    )) +
    ggplot2::theme_void() +
    ggplot2::theme(
      legend.position         = "inside",
      legend.position.inside  = c(0, 1),
      legend.justification    = c(0, 1),
      legend.background       = ggplot2::element_blank(),
      legend.key              = ggplot2::element_rect(fill = "white", colour = NA),
      legend.key.size         = grid::unit(key_mm, "mm"),
      legend.key.spacing.y    = grid::unit(key_mm * 0.15, "mm"),
      legend.spacing.y        = grid::unit(0, "pt"),
      legend.text             = ggplot2::element_text(size = legend_size, family = NATURE_FONT, colour = "grey10"),
      legend.title            = ggplot2::element_text(size = legend_size, family = NATURE_FONT, colour = "grey10"),
      plot.background         = ggplot2::element_rect(fill = NA, colour = NA)
    )
}

## ---- Inset: record-length histogram, framed, opaque white background ------
## Axis titles and "n=" threshold labels as in S6 (both restored from the
## candidate, which already had them). The frame (plot.background, not
## panel.border -- the mockup's border encloses the axis titles and tick
## labels too, not just the inner data panel) is drawn here at FRAME_LWD.
build_inset_panel <- function(base_size) {
  rl <- fig_record_length_histogram(
    site_meta           = shuttle_meta,
    presence_df         = presence_df,
    thresholds          = c(5L, 10L, 20L),
    base_size           = base_size,
    show_legend         = FALSE,
    show_thresh_labels  = TRUE,
    x_label             = "Record length (years)",
    y_label             = "Number of sites"
  )
  rl$plot +
    ggplot2::theme(
      plot.background  = ggplot2::element_rect(fill = "white", colour = "black", linewidth = FRAME_LWD),
      panel.border     = ggplot2::element_blank(),   # single outer frame only, not a second inner box
      plot.margin      = ggplot2::margin(t = 3, r = 3, b = 3, l = 3, unit = "pt"),
      axis.title       = ggplot2::element_text(size = base_size),
      axis.text        = ggplot2::element_text(size = base_size)
    )
}

build_combined <- function(inset_base_size, legend_size) {
  inset_panel  <- build_inset_panel(inset_base_size)
  legend_inset <- legend_panel(legend_size)
  main_panel +
    patchwork::inset_element(
      inset_panel,
      left = INSET_LEFT, bottom = INSET_BOTTOM, right = INSET_RIGHT, top = INSET_TOP,
      align_to = "panel"
    ) +
    patchwork::inset_element(   # added after (drawn on top of) inset_panel, inside its own frame
      legend_inset,
      left = LEGEND_LEFT, bottom = LEGEND_BOTTOM, right = LEGEND_RIGHT, top = LEGEND_TOP,
      align_to = "panel"
    )
}

## ---- Local save helper (not save_nature_figure(): that function asserts
## main-text widths of exactly 89 or 183mm, and this rebuild is 120x120mm per
## Dave's mockup -- same PNG/PDF mechanics otherwise: ragg::agg_png at
## 600dpi, base grDevices::pdf with Helvetica, white bg.) -----------------
save_candidate <- function(plot, path_stem, width_mm, height_mm) {
  png_path <- paste0(path_stem, ".png")
  pdf_path <- paste0(path_stem, ".pdf")
  ggplot2::ggsave(png_path, plot, width = width_mm, height = height_mm, units = "mm",
                   dpi = 600, device = ragg::agg_png, bg = "white")
  ggplot2::ggsave(pdf_path, plot, width = width_mm, height = height_mm, units = "mm",
                   device = grDevices::pdf, family = "Helvetica", bg = "white")
  invisible(list(png = png_path, pdf = pdf_path))
}

## Text no larger than 7pt (NATURE_BASE_PT) anywhere -- main panel, inset
## axis/tick text, and legend text all at 7pt (checked by rendering and
## inspection to fit cleanly at 120mm -- see run report).
combined <- build_combined(inset_base_size = NATURE_BASE_PT, legend_size = NATURE_BASE_PT)
saved <- save_candidate(combined, OUT_STEM, width_mm = 120, height_mm = 120)
msg("Saved: ", saved$png, ", ", saved$pdf)

## ---- Historical line end points (reported in the legend) -------------------
marconi_end     <- sites_marconi |>
  dplyr::distinct(site_id, .keep_all = TRUE) |>
  dplyr::filter(!is.na(first_year), !is.na(last_year)) |>
  dplyr::summarise(n = sum(last_year - first_year + 1L)) |> dplyr::pull(n)
la_thuile_end   <- sum(la_thuile_year_matrix$present)
fluxnet2015_end <- sites_fluxnet2015 |>
  dplyr::distinct(site_id, .keep_all = TRUE) |>
  dplyr::filter(!is.na(first_year), !is.na(last_year)) |>
  dplyr::summarise(n = sum(last_year - first_year + 1L)) |> dplyr::pull(n)
msg("Historical line end points -- Marconi: ", marconi_end,
    ", La Thuile: ", la_thuile_end, ", FLUXNET2015: ", fluxnet2015_end)

## ---- Legend text -------------------------------------------------------------
legend_lines <- c(
  "FIGURE LEGEND -- fig_02_cumulative_siteyears_igbp.png",
  strrep("=", 60), "",
  "TITLE: Figure 2. Cumulative site-years of the FLUXNET Shuttle network through time,",
  "by IGBP land-cover class, with a record-length inset", "",
  "DESCRIPTION:",
  "Cumulative site-years of the current network through time, stacked by IGBP class",
  "(paper-wide palette, R/plot_constants.R::PAPER_IGBP_COLOURS), with Marconi/La Thuile/",
  "FLUXNET2015 cumulative site-year lines overlaid for historical context (comparison data",
  "only, not primary data -- see CLAUDE.md Hard Rule 1). Marconi is drawn dark grey",
  "(#404040); La Thuile stays red, FLUXNET2015 stays blue. No panel letter.",
  "",
  paste0("INSET (framed, upper left): distribution of years with data per site in the snapshot"),
  "(781 sites), stacked by IGBP class, same measure and palette as the main panel.",
  "\"Record length\" = years with any of the flux variables checked by",
  "compute_site_year_presence() (R/utils.R) present in at least one month of that year --",
  "not a published site-table listing (the current network has no such table). Dashed",
  "vertical lines mark 5, 10 and 20 years with data, each labelled with the number of sites",
  paste0("at or above that threshold: n=", record_length$thresh_counts[1], " (>=5yr), n=",
         record_length$thresh_counts[2], " (>=10yr), n=", record_length$thresh_counts[3],
         " (>=20yr), positioned clear of every bar (confirmed by measurement of the rendered"),
  "PDF, not visual inspection -- see SESSION_LOG.md 2026-10-12). Opaque white background,",
  "solid black frame at the main panel's own border line weight. Same panel-building",
  "function as Supplementary Figure S1 panel a and the retired record-length inset",
  "candidate (fig_record_length_histogram(), R/figures/fig_network_growth.R).",
  "",
  "LEGEND: one shared IGBP legend for both panels (both use PAPER_IGBP_ORDER/",
  "PAPER_IGBP_COLOURS), drawn as a single column inside the inset's own frame, in its",
  "empty upper-right region, clear of every bar. Keys drawn at the same alpha (0.8, over",
  "white) as the plotted fills, confirmed by pixel sampling to match exactly; key height",
  "set to approximately one text line. No separate border around the legend -- it shares",
  "the inset's single outer frame.",
  "",
  "SITE-YEAR RULE (each series counts site-years by its own collection's convention):",
  paste0("  Current network: compute_site_year_presence() -- a site-year counts if any of its"),
  paste0("    flux variables (NEE/GPP/RECO/LE/H) has a non-NA monthly value; has_data = TRUE, ",
         window$first_year, "-", window$last_year, "."),
  paste0("  Marconi: sum(last_year - first_year + 1) over its own 'Years in Marconi' ranges",
         " -- ends at ", marconi_end, "."),
  paste0("  La Thuile: count of 1s in its own year-indicator matrix, NOT the first-to-last",
         " span (which over-counts at 1008) -- ends at ", la_thuile_end, "."),
  paste0("  FLUXNET2015: count of non-NA cells in its own year-presence matrix -- ends at ",
         fluxnet2015_end, "."),
  "",
  paste0("YEAR WINDOW (data-driven, data_year_window() in R/utils.R -- not hard-coded): ",
         window$first_year, "-", window$last_year, ". ", window$n_sites_last_year,
         " of ", dplyr::n_distinct(shuttle_meta$site_id), " network sites report data in ",
         window$last_year, ", the most recent year with any site data (ignoring empty",
         " ONEFlux padding years)."),
  paste0("TOTAL SITE-YEARS PLOTTED (", window$first_year, "-", window$last_year, "): ",
         main_total_siteyears, "."),
  "",
  paste0("DATA: ", SNAP_FILE, " (781 sites, the snapshot used for this figure -- see",
         " docs/decisions_pending.md 2026-10-12)."),
  "",
  "SOURCE: scripts/generate_fig_cumulative_siteyears.R, calling",
  "R/figures/fig_network_growth.R::fig_cumulative_siteyears_igbp() and",
  "::fig_record_length_histogram(). Gate checks (stop, no save, on mismatch): main panel",
  "6,200 site-years; inset 781 sites; threshold counts 483/225/63 -- all passed.",
  "",
  "DIMENSIONS: 120 x 120 mm, 600 dpi PNG + vector PDF, Helvetica, white background.",
  "All text 7pt (the ceiling for this rebuild)."
)
writeLines(legend_lines, paste0(OUT_STEM, ".legend.txt"))
msg("Saved: ", paste0(OUT_STEM, ".legend.txt"))

write_output_metadata(
  saved$png,
  input_sources = c(SNAP_FILE,
                     "data/snapshots/site_year_data_presence.csv",
                     "data/snapshots/sites_marconi_clean.csv", "data/snapshots/years_marconi.csv",
                     "data/snapshots/sites_la_thuile_clean.csv", "data/snapshots/years_la_thuile.csv",
                     "data/lists/LaThuileList.xlsx",
                     "data/snapshots/sites_fluxnet2015_clean.csv", "data/snapshots/years_fluxnet2015.csv"),
  notes = paste0("Rebuilt 2026-10-12 to match Dave's edited mockup (fig_02alt_mockup_dave_02.png): ",
                  "framed record-length inset, no release-year dashed lines, Marconi dark grey. ",
                  "Snapshot: ", SNAP_FILE, ". Gate checks passed: 6200 main-panel site-years, ",
                  "781 inset sites, thresholds 483/225/63. See .legend.txt.")
)

## =============================================================================
## Presentation mode (slide deck) -- additive, gated by an env var; does not
## touch anything above (same data/gates/colours as the manuscript figure).
## Default (unset) behaviour is unaffected -- see R/presentation_format.R.
## =============================================================================
presentation_mode <- identical(Sys.getenv("FLUXNET_PRESENTATION_MODE"), "1")
if (presentation_mode) {
  msg("--- Presentation mode v2: building Figure 2 slides ---")
  SLIDE_DIR <- file.path("review", "figures", "presentation_figures", "slides")
  fs::dir_create(SLIDE_DIR)

  ## All three slides use the manuscript's own 120x120mm panel aspect (the
  ## inset, when present, overlays inside that same panel area -- it adds no
  ## extra canvas). Built with the SAME base_size=9L + nature_theme(7pt)
  ## normalisation as the manuscript main_panel, then uniformly scaled --
  ## "only size changes" per the v2 design rule.

  ## Step 1: historical lines only, on the manuscript's own final axes. The
  ## function's own geom_label() direct end-of-line labels + scale_colour_
  ## manual(..., guide="none") are how the MANUSCRIPT itself identifies these
  ## three lines in every mode (not a presentation-only substitute for a
  ## legend) -- reused unchanged, just scaled.
  pres_step1_base <- fig_cumulative_siteyears_igbp(
    presence_df              = presence_df,
    shuttle_meta              = shuttle_meta,
    sites_marconi             = sites_marconi,
    sites_la_thuile           = sites_la_thuile,
    sites_fluxnet2015         = sites_fluxnet2015,
    base_size                 = 9L,
    la_thuile_year_matrix     = la_thuile_year_matrix,
    show_current_network      = FALSE,
    show_release_year_lines   = FALSE,
    marconi_colour            = "#404040"
  ) + nature_theme(base_size = NATURE_BASE_PT)
  pres_step1 <- presentation_scale_ggplot(pres_step1_base)
  ## plot.margin is a fixed-pt spacing value, not a theme text/line size --
  ## presentation_scale_ggplot() does not touch it. Scaled here by the same
  ## PRESENTATION_SCALE factor so the right margin (sized in the manuscript
  ## to clear the "2025" tick label at 7pt) keeps pace with the 2.5x-larger
  ## tick text; without this the last x-axis tick label clips at the image's
  ## right edge (found on first render -- see SESSION_LOG.md).
  pres_step1 <- pres_step1 + ggplot2::theme(
    plot.margin = ggplot2::margin(t = 5.5 * PRESENTATION_SCALE, r = 14 * PRESENTATION_SCALE,
                                   b = 5.5 * PRESENTATION_SCALE, l = 5.5 * PRESENTATION_SCALE, unit = "pt")
  )
  save_presentation_figure(pres_step1, file.path(SLIDE_DIR, "fig02_1_historical_lines"),
                            aspect_w = 120, aspect_h = 120)

  ## Step 2: + IGBP-stacked areas, no inset -- the function's own internal
  ## "inside" top-left IGBP legend (legend.position="inside"), not moved or
  ## restyled. Same axes as step 1 (fig_cumulative_siteyears_igbp() keeps the
  ## y-range identical either way via its internal geom_blank() mechanism).
  pres_step2_base <- fig_cumulative_siteyears_igbp(
    presence_df              = presence_df,
    shuttle_meta              = shuttle_meta,
    sites_marconi             = sites_marconi,
    sites_la_thuile           = sites_la_thuile,
    sites_fluxnet2015         = sites_fluxnet2015,
    base_size                 = 9L,
    la_thuile_year_matrix     = la_thuile_year_matrix,
    show_current_network      = TRUE,
    show_release_year_lines   = FALSE,
    marconi_colour            = "#404040"
  ) + nature_theme(base_size = NATURE_BASE_PT)
  pres_step2 <- presentation_scale_ggplot(pres_step2_base)
  pres_step2 <- pres_step2 + ggplot2::theme(
    plot.margin = ggplot2::margin(t = 5.5 * PRESENTATION_SCALE, r = 14 * PRESENTATION_SCALE,
                                   b = 5.5 * PRESENTATION_SCALE, l = 5.5 * PRESENTATION_SCALE, unit = "pt")
  )
  save_presentation_figure(pres_step2, file.path(SLIDE_DIR, "fig02_2_igbp_areas"),
                            aspect_w = 120, aspect_h = 120)

  ## Step 3: the FULL manuscript `combined` object (main panel + framed inset
  ## histogram + its own inset legend), reusing the exact manuscript
  ## composition code (same INSET_*/LEGEND_* npc fractions -- relative
  ## positions, unaffected by text-size scaling) with each constituent panel
  ## scaled individually BEFORE the inset_element() composition.
  pres_main   <- presentation_scale_ggplot(main_panel)
  pres_main   <- pres_main + ggplot2::theme(
    plot.margin = ggplot2::margin(t = 5.5 * PRESENTATION_SCALE, r = 14 * PRESENTATION_SCALE,
                                   b = 5.5 * PRESENTATION_SCALE, l = 5.5 * PRESENTATION_SCALE, unit = "pt")
  )
  ## The inset's own IGBP legend has 14 rows and sits inside a fixed NPC
  ## sub-box of the inset (same box the manuscript uses, at the manuscript's
  ## own relative size -- a presentation-scale inset just occupies more
  ## ABSOLUTE space on the bigger canvas, same as every other element, so
  ## the box itself is not resized). At the full PRESENTATION_SCALE (2.5x,
  ## ~17.5pt) 14 rows do not fit the box height, and the inset_panel's own
  ## bigger axis text/title ("Record length (years)", the "30" tick) reaches
  ## further into the same upper-right corner the legend occupies -- both
  ## found on first render. Both the inset panel's own text AND its legend
  ## are scaled instead to exactly PRESENTATION_MIN_PT (12pt) -- the same
  ## "dense/secondary text" treatment already used for the manuscript's
  ## small-text elements -- which clears both collisions within the
  ## unchanged box.
  legend_scale <- PRESENTATION_MIN_PT / NATURE_BASE_PT
  pres_inset  <- presentation_scale_ggplot(build_inset_panel(NATURE_BASE_PT), scale = legend_scale)
  pres_legend <- presentation_scale_ggplot(legend_panel(NATURE_BASE_PT), scale = legend_scale)
  pres_legend <- pres_legend + ggplot2::theme(
    legend.key.size      = grid::unit(NATURE_BASE_PT * 0.37 * legend_scale, "mm"),
    legend.key.spacing.y = grid::unit(NATURE_BASE_PT * 0.37 * 0.15 * legend_scale, "mm")
  )
  ## KNOWN MINOR RESIDUAL (reported, not fixed): the inset's own "30" x-axis
  ## tick (bottom-right of the inset bar chart) lightly touches the legend's
  ## bottom ("SNO") row at presentation scale. Tried raising the legend
  ## inset_element()'s "bottom" NPC bound to give the tick more clearance --
  ## confirmed by re-render + pixel-identical crop comparison that this has
  ## NO visible effect, so patchwork::inset_element() is not reflowing
  ## legend_panel()'s own rendered legend height to the requested box here;
  ## the legend's effective vertical extent is set elsewhere (its own
  ## natural/intrinsic size), not by LEGEND_BOTTOM. Left as the manuscript's
  ## own LEGEND_BOTTOM/INSET_BOTTOM values (unchanged) rather than leave a
  ## no-op "fix" in place. Both labels stay legible; not pursued further.
  pres_step3 <- pres_main +
    patchwork::inset_element(
      pres_inset, left = INSET_LEFT, bottom = INSET_BOTTOM, right = INSET_RIGHT, top = INSET_TOP,
      align_to = "panel"
    ) +
    patchwork::inset_element(
      pres_legend, left = LEGEND_LEFT, bottom = LEGEND_BOTTOM, right = LEGEND_RIGHT, top = LEGEND_TOP,
      align_to = "panel"
    )
  save_presentation_figure(pres_step3, file.path(SLIDE_DIR, "fig02_3_full_with_inset"),
                            aspect_w = 120, aspect_h = 120)

  msg("Presentation slides saved: fig02_1/2/3 -> ", SLIDE_DIR)
}

## =============================================================================
## Poster mode (AGU26, 10 December 2026) -- additive, gated by an env var;
## does not touch anything above. Round 3 (2026-11-30): 16 x 10 in. Earlier
## versions are kept on disk: the 5 November 20 x 15 in version
## (fig02_poster_cumulative_siteyears_igbp.*, commit 77d537f) and round 2
## (16 x 12 in, fig02_poster_cumulative_siteyears_igbp_r2.*, commit d887f73).
## Same data, gates, colours and IGBP order as the manuscript figure;
## differences: the Marconi/La Thuile/FLUXNET2015 labels sit inside the panel,
## right-aligned just left of each line's 2025 end and just above the line,
## on a white box; the y axis runs 0 to the first 500 break above the maximum
## cumulative total; the IGBP legend is a 5-column by 3-row block under the
## x axis (chosen over a 2-column block at the right because it leaves the
## wider main panel -- both widths are computed and printed below); the inset
## drops its "n=" threshold counts. Full task:
## logs/prompts/2026-11-30_agu26_poster_figures_round3.md.
## =============================================================================
poster_mode <- identical(Sys.getenv("FLUXNET_POSTER_MODE"), "1")
if (poster_mode) {
  msg("--- Poster mode: building AGU26 poster Figure 2 (round 4, 16 x 10 in) ---")
  ## Round 4 (logs/prompts/2026-12-02_agu26_poster_figures_round4.md) replaces the
  ## round-3 block (commit 92b825e): the inset frame is removed, and the
  ## Marconi / La Thuile / FLUXNET2015 labels move into the white space under the
  ## inset, each joined to its own line by a thin leader in its colour. All else
  ## as round 3. Round-3 files (..._r3.*) are kept on disk.
  POSTER_DIR  <- file.path("review", "figures", "poster_agu26")
  POSTER_STEM <- file.path(POSTER_DIR, "fig02_poster_cumulative_siteyears_igbp_r4")
  W_IN <- 16; H_IN <- 10
  LABEL_PT <- 30
  fs::dir_create(POSTER_DIR)

  ## ---- y axis: 0 to the smallest 500 break above the maximum cumulative total
  stack_total <- ggplot2::layer_data(main_panel, 1) |>
    dplyr::group_by(x) |>
    dplyr::summarise(total = max(ymax), .groups = "drop")
  Y_MAX_DATA <- max(stack_total$total)
  if (Y_MAX_DATA != main_total_siteyears) {
    stop("Poster Figure 2: the stacked-area maximum (", Y_MAX_DATA, ") differs from the site-year total (",
         main_total_siteyears, "). Not saving.", call. = FALSE)
  }
  Y_LIM <- (floor(Y_MAX_DATA / 500) + 1) * 500
  msg("y axis: maximum cumulative site-years = ", Y_MAX_DATA, "; upper limit = ", Y_LIM)

  ## ---- Comparison-line end points (the manuscript's in-panel labels, layer 3,
  ## are dropped and redrawn at the 2025 ends).
  end_labels <- ggplot2::layer_data(main_panel, 3) |>
    dplyr::select(dataset = label, colour)
  hist_line <- ggplot2::layer_data(main_panel, 2)
  line_end <- hist_line |>
    dplyr::group_by(colour) |>
    dplyr::filter(x == max(x)) |>
    dplyr::ungroup() |>
    dplyr::select(colour, end_year = x, end_n = y)
  end_labels <- dplyr::left_join(end_labels, line_end, by = "colour")
  if (any(end_labels$end_year != window$last_year)) {
    stop("Poster Figure 2: a comparison line does not end at the last data year. Not saving.", call. = FALSE)
  }

  ## ---- Main panel, legend at the bottom (5 x 3, row-wise in PAPER_IGBP_ORDER)
  igbp_guide <- function(nrow = NULL, ncol = NULL) {
    ggplot2::guides(fill = ggplot2::guide_legend(
      nrow = nrow, ncol = ncol, byrow = TRUE, title.position = "left",
      override.aes = list(alpha = 0.8)))
  }
  key_in <- 0.42
  legend_theme <- ggplot2::theme(
    legend.key.size      = grid::unit(key_in, "in"),
    legend.key.spacing.x = grid::unit(0.22, "in"),
    legend.key.spacing.y = grid::unit(0.08, "in"),
    legend.title         = ggplot2::element_text(size = 28, family = NATURE_FONT, colour = "grey10",
                                                 margin = ggplot2::margin(r = 18, unit = "pt")),
    legend.text          = ggplot2::element_text(size = 28, family = NATURE_FONT, colour = "grey10",
                                                 margin = ggplot2::margin(l = 8, unit = "pt")),
    legend.key           = ggplot2::element_rect(fill = "white", colour = NA),
    legend.margin        = ggplot2::margin(t = 6, unit = "pt")
  )
  poster_main <- agu_poster_scale_ggplot(main_panel)
  poster_main$layers <- poster_main$layers[-3]
  poster_main <- suppressMessages(poster_main +
    ggplot2::scale_y_continuous(limits = c(0, Y_LIM), breaks = seq(0, Y_LIM, by = 1000),
                                expand = ggplot2::expansion(0),
                                sec.axis = ggplot2::dup_axis(name = NULL, labels = NULL))) +
    ggplot2::coord_cartesian(clip = "off") +
    ggplot2::theme(plot.margin = ggplot2::margin(t = 20, r = 44, b = 10, l = 20, unit = "pt")) +
    legend_theme

  poster_main_bottom <- poster_main + igbp_guide(nrow = 3) +
    ggplot2::theme(legend.position = "bottom", legend.justification = "center")
  poster_main_right <- poster_main + igbp_guide(ncol = 2) +
    ggplot2::theme(legend.position = "right")
  panel_bottom <- agu_poster_panel_size_in(poster_main_bottom, W_IN, H_IN)
  panel_right  <- agu_poster_panel_size_in(poster_main_right,  W_IN, H_IN)
  msg(sprintf("Main panel at %g x %g in: legend 5x3 under the x axis -> %.2f x %.2f in; legend 2 columns at right -> %.2f x %.2f in",
              W_IN, H_IN, panel_bottom[["width"]], panel_bottom[["height"]], panel_right[["width"]], panel_right[["height"]]))
  LEGEND_LAYOUT <- if (panel_bottom[["width"]] >= panel_right[["width"]]) "bottom" else "right"
  poster_main <- if (LEGEND_LAYOUT == "bottom") poster_main_bottom else poster_main_right
  PANEL <- if (LEGEND_LAYOUT == "bottom") panel_bottom else panel_right
  msg("Legend layout chosen: ", LEGEND_LAYOUT)

  ## ---- Data -> inches within the panel
  x_lo3 <- window$first_year - 0.01 * (window$last_year - window$first_year)
  x_hi3 <- window$last_year  + 0.01 * (window$last_year - window$first_year)
  x_in <- function(year) (year - x_lo3) / (x_hi3 - x_lo3) * PANEL[["width"]]
  y_in <- function(n) n / Y_LIM * PANEL[["height"]]
  line_lwd_in <- max(ggplot2::layer_data(poster_main, 2)$linewidth) * ggplot2::.pt / 72   # linewidth (mm) -> pt -> in

  ## ---- Comparison-line labels under the inset (round 4) -----------------------
  ## Each label is bold, in its line's colour, with no box, in the white space
  ## between the inset's bottom edge and the curves. A thin vertical leader in the
  ## same colour runs from the label's bottom edge at the anchor year straight
  ## down to the label's own line.
  ## Anchor years are where the target line is at least LINE_SEP_IN from the other
  ## two comparison lines (so the leader visibly ends on its own line):
  ##   Marconi 2001.5 (96; the line runs inside the stacked areas from 2000 on, so
  ##   its leader crosses La Thuile, FLUXNET2015 and the top of the stacked areas),
  ##   FLUXNET2015 2003.5 (its leader crosses La Thuile, which lies above it there),
  ##   La Thuile 2006 (the topmost line; its leader crosses nothing).
  ## Labels form a staircase: Marconi lowest at left, FLUXNET2015 above it, La Thuile
  ## to the right; each sits LAB_GAP_IN above everything under its x span.
  text_size_in <- function(lbl) {
    tmp <- tempfile(fileext = ".png")
    ragg::agg_png(tmp, width = 4, height = 4, units = "in", res = 72)
    on.exit({ grDevices::dev.off(); unlink(tmp) })
    tg <- grid::textGrob(lbl, gp = grid::gpar(fontsize = LABEL_PT, fontface = "bold", fontfamily = NATURE_FONT))
    c(w = grid::convertWidth(grid::grobWidth(tg), "in", valueOnly = TRUE),
      h = grid::convertHeight(grid::grobHeight(tg), "in", valueOnly = TRUE))
  }
  INSET_X <- c(1992, 2012); INSET_Y <- c(2300, Y_LIM - 120)
  inset_npc <- c(left = (INSET_X[1] - x_lo3) / (x_hi3 - x_lo3), right = (INSET_X[2] - x_lo3) / (x_hi3 - x_lo3),
                 bottom = INSET_Y[1] / Y_LIM, top = INSET_Y[2] / Y_LIM)
  inset_box <- c(xmin = x_in(INSET_X[1]), xmax = x_in(INSET_X[2]), ymin = y_in(INSET_Y[1]), ymax = y_in(INSET_Y[2]))
  yr_per_in <- (x_hi3 - x_lo3) / PANEL[["width"]]; n_per_in <- Y_LIM / PANEL[["height"]]
  LAB_GAP_IN <- 0.20; LINE_SEP_IN <- 0.08; LEADER_LWD <- 0.9   # leader linewidth (mm), about half the comparison lines
  ANCHOR <- c(Marconi = 2001.5, FLUXNET2015 = 2003.5, `La Thuile` = 2006)
  ## box offsets from the anchor (in): left edge = anchor - frac * width
  ANCHOR_FRAC <- c(Marconi = 0.90, FLUXNET2015 = 0.85, `La Thuile` = 0.20)
  stopifnot(setequal(names(ANCHOR), end_labels$dataset))
  line_y <- function(cl, x) { d <- hist_line[hist_line$colour == cl, ]; stats::approx(d$x, d$y, xout = x, rule = 2)$y }
  stack_y <- function(x) stats::approx(stack_total$x, stack_total$total, xout = x, rule = 2)$y
  top_under <- function(x0, x1) {        # highest curve (stack or any comparison line) over [x0, x1], data units
    xs <- seq(x0, x1, length.out = 400)
    max(stack_y(xs), vapply(unique(hist_line$colour), function(cl) max(line_y(cl, xs)), numeric(1)))
  }
  end_labels$dataset <- as.character(end_labels$dataset)   # a factor in layer_data(); index by name
  labs4 <- end_labels |> dplyr::mutate(anchor = unname(ANCHOR[dataset]), frac = unname(ANCHOR_FRAC[dataset])) |>
    dplyr::rowwise() |> dplyr::mutate(tw = text_size_in(dataset)[["w"]], th = text_size_in(dataset)[["h"]]) |>
    dplyr::ungroup() |>
    dplyr::mutate(anchor_y = mapply(line_y, colour, anchor),
                  x0 = anchor - frac * tw * yr_per_in, x1 = x0 + tw * yr_per_in, y0 = NA_real_, y1 = NA_real_)
  ## anchor separation from the other two comparison lines
  sep_in <- vapply(seq_len(nrow(labs4)), function(i) {
    others <- setdiff(unique(hist_line$colour), labs4$colour[i])
    min(abs(vapply(others, function(cl) line_y(cl, labs4$anchor[i]), numeric(1)) - labs4$anchor_y[i])) / n_per_in
  }, numeric(1))
  ## place: Marconi, then FLUXNET2015 (above Marconi where they overlap in x), then La Thuile
  for (nm in c("Marconi", "FLUXNET2015", "La Thuile")) {
    i <- which(labs4$dataset == nm)
    floor_n <- top_under(labs4$x0[i], labs4$x1[i]) + LAB_GAP_IN * n_per_in
    placed <- which(!is.na(labs4$y0))
    for (j in placed) if (labs4$x0[i] < labs4$x1[j] && labs4$x0[j] < labs4$x1[i])
      floor_n <- max(floor_n, labs4$y1[j] + LAB_GAP_IN * n_per_in)
    labs4$y0[i] <- floor_n; labs4$y1[i] <- floor_n + labs4$th[i] * n_per_in
  }
  boxes <- labs4 |> dplyr::transmute(dataset, colour, anchor, anchor_y, xmin = x_in(x0), xmax = x_in(x1),
                                     ymin = y_in(y0), ymax = y_in(y1))
  label_df <- labs4 |> dplyr::transmute(dataset, colour, x = x0, y = y0)
  LEADER_GAP_IN <- 0.06   # leaders stop just below their label
  leader_df <- labs4 |> dplyr::transmute(dataset, colour, x = anchor, xend = anchor, y = y0 - LEADER_GAP_IN * n_per_in, yend = anchor_y)
  poster_main <- poster_main +
    ggplot2::geom_segment(data = leader_df, ggplot2::aes(x = x, xend = xend, y = y, yend = yend),
                          colour = leader_df$colour, linewidth = LEADER_LWD, lineend = "butt", inherit.aes = FALSE) +
    ggplot2::geom_text(data = label_df, ggplot2::aes(x = x, y = y, label = dataset), colour = label_df$colour,
                       hjust = 0, vjust = 0, size = LABEL_PT / ggplot2::.pt, fontface = "bold", family = NATURE_FONT,
                       inherit.aes = FALSE)

  ## ---- Geometry checks (inches within the panel) ---------------------------------
  overlap <- function(a, b) a[["xmin"]] < b[["xmax"]] && b[["xmin"]] < a[["xmax"]] &&
    a[["ymin"]] < b[["ymax"]] && b[["ymin"]] < a[["ymax"]]
  geom_fail <- character()
  for (i in seq_len(nrow(boxes))) {
    bi <- unlist(boxes[i, c("xmin", "xmax", "ymin", "ymax")])
    if (bi[["xmin"]] < 0 || bi[["xmax"]] > PANEL[["width"]] || bi[["ymin"]] < 0 || bi[["ymax"]] > PANEL[["height"]])
      geom_fail <- c(geom_fail, paste(boxes$dataset[i], "outside the panel"))
    if (bi[["ymax"]] > inset_box[["ymin"]] - LAB_GAP_IN / 2) geom_fail <- c(geom_fail, paste(boxes$dataset[i], "not below the inset"))
    if (overlap(bi, inset_box)) geom_fail <- c(geom_fail, paste(boxes$dataset[i], "overlaps the inset"))
    if (bi[["xmin"]] < inset_box[["xmin"]] || bi[["xmax"]] > inset_box[["xmax"]])
      geom_fail <- c(geom_fail, paste(boxes$dataset[i], "not under the inset's x span"))
    if (labs4$y0[i] <= top_under(labs4$x0[i], labs4$x1[i])) geom_fail <- c(geom_fail, paste(boxes$dataset[i], "touches a curve"))
    if (x_in(boxes$anchor[i]) <= bi[["xmin"]] || x_in(boxes$anchor[i]) >= bi[["xmax"]])
      geom_fail <- c(geom_fail, paste(boxes$dataset[i], "leader not under its label"))
    if (sep_in[i] < LINE_SEP_IN) geom_fail <- c(geom_fail, paste(boxes$dataset[i], "anchor too close to another line"))
    for (j in seq_len(nrow(boxes))) if (j != i) {
      bj <- unlist(boxes[j, c("xmin", "xmax", "ymin", "ymax")])
      if (j > i && overlap(bi, bj)) geom_fail <- c(geom_fail, paste(boxes$dataset[i], "overlaps", boxes$dataset[j]))
      ## leader i (vertical, from its label down to its line) must not pass through label j
      lx <- x_in(boxes$anchor[i])
      if (lx > bj[["xmin"]] && lx < bj[["xmax"]] && y_in(boxes$anchor_y[i]) < bj[["ymax"]] && bi[["ymin"]] > bj[["ymin"]])
        geom_fail <- c(geom_fail, paste(boxes$dataset[i], "leader passes through", boxes$dataset[j]))
      if (abs(x_in(boxes$anchor[i]) - x_in(boxes$anchor[j])) < 0.05) geom_fail <- c(geom_fail, "two leaders at the same x")
    }
    ## leaders are vertical and below their labels, so they cannot reach the inset
    if (y_in(labs4$y0[i]) > inset_box[["ymin"]]) geom_fail <- c(geom_fail, paste(boxes$dataset[i], "leader reaches the inset"))
  }
  ## Inset clear of stacked areas and comparison lines over its x span
  yrs_in <- seq(INSET_X[1], INSET_X[2], by = 0.05)
  stack_in <- stats::approx(stack_total$x, stack_total$total, xout = yrs_in, rule = 2)$y
  lines_in <- vapply(split(hist_line, hist_line$colour),
                     function(d) max(stats::approx(d$x, d$y, xout = yrs_in, rule = 2)$y), numeric(1))
  if (max(stack_in) >= INSET_Y[1]) geom_fail <- c(geom_fail, "inset overlaps the stacked areas")
  if (max(lines_in) >= INSET_Y[1]) geom_fail <- c(geom_fail, "inset overlaps a comparison line")
  ## What each leader crosses (reported, not a failure)
  crossings <- vapply(seq_len(nrow(labs4)), function(i) {
    x <- labs4$anchor[i]; lo <- labs4$anchor_y[i]; hi <- labs4$y0[i]
    others <- setdiff(unique(hist_line$colour), labs4$colour[i])
    crossed <- end_labels$dataset[match(others, end_labels$colour)][vapply(others, function(cl) { y <- line_y(cl, x); y > lo && y < hi }, TRUE)]
    if (stack_y(x) > lo) crossed <- c(crossed, sprintf("stacked areas (%.0f to %.0f)", lo, stack_y(x)))
    if (length(crossed)) paste(crossed, collapse = ", ") else "nothing"
  }, "")
  geom_summary <- sprintf(
    "panel %.2f x %.2f in; labels (in): %s; leaders: %s; inset %.2f-%.2f x %.2f-%.2f in, frame removed; max stacked total under inset %.0f (inset bottom %d); max comparison line under inset %.0f",
    PANEL[["width"]], PANEL[["height"]],
    paste(sprintf("%s x %.2f-%.2f y %.2f-%.2f", boxes$dataset, boxes$xmin, boxes$xmax, boxes$ymin, boxes$ymax), collapse = "; "),
    paste(sprintf("%s at %.1f from %.0f down to its line at %.0f (anchor %.2f in from the other lines; crosses %s)",
                  labs4$dataset, labs4$anchor, labs4$y0, labs4$anchor_y, sep_in, crossings), collapse = "; "),
    inset_box[["xmin"]], inset_box[["xmax"]], inset_box[["ymin"]], inset_box[["ymax"]],
    max(stack_in), INSET_Y[1], max(lines_in))
  msg("Geometry: ", geom_summary)
  if (length(geom_fail)) stop("Poster Figure 2 geometry check FAILED: ", paste(geom_fail, collapse = "; "), ". Not saving.", call. = FALSE)

  ## ---- Inset: same histogram as build_inset_panel(), without the "n=" labels
  poster_inset_base <- fig_record_length_histogram(
    site_meta = shuttle_meta, presence_df = presence_df, thresholds = c(5L, 10L, 20L),
    base_size = NATURE_BASE_PT, show_legend = FALSE, show_thresh_labels = FALSE,
    x_label = "Record length (years)", y_label = "Number of sites"
  )$plot +
    ggplot2::theme(
      plot.background  = ggplot2::element_rect(fill = "white", colour = NA),   # round 4: no frame
      panel.border     = ggplot2::element_blank(),
      plot.margin      = ggplot2::margin(t = 3, r = 3, b = 3, l = 3, unit = "pt"),
      axis.title       = ggplot2::element_text(size = NATURE_BASE_PT),
      axis.text        = ggplot2::element_text(size = NATURE_BASE_PT)
    )
  poster_inset <- agu_poster_scale_ggplot(poster_inset_base)
  poster_inset <- poster_inset + ggplot2::theme(plot.margin = ggplot2::margin(12, 18, 12, 12, "pt"))

  poster_combined <- poster_main +
    patchwork::inset_element(poster_inset, left = inset_npc[["left"]], bottom = inset_npc[["bottom"]],
                              right = inset_npc[["right"]], top = inset_npc[["top"]], align_to = "panel")

  ## ---- Same values as the paper ------------------------------------------
  val_area <- agu_poster_same_layer_data(main_panel, poster_main, 1, 1, c("x", "y", "ymin", "ymax", "fill"))
  val_line <- agu_poster_same_layer_data(main_panel, poster_main, 2, 2, c("x", "y", "colour"))
  paper_inset <- build_inset_panel(NATURE_BASE_PT)
  val_hist <- agu_poster_same_layer_data(paper_inset, poster_inset, 1, 1, c("x", "xmin", "xmax", "y", "ymin", "ymax", "fill"))
  val_vline <- agu_poster_same_layer_data(paper_inset, poster_inset, 2, 2, c("xintercept"))
  msg("Poster Figure 2 value checks vs manuscript objects: stacked areas=", val_area, ", comparison lines=",
      val_line, ", inset histogram=", val_hist, ", threshold lines=", val_vline,
      "; line end values: ", paste(sprintf("%s=%s (%s)", end_labels$dataset, end_labels$end_n, end_labels$end_year), collapse = ", "))
  if (!all(val_area, val_line, val_hist, val_vline)) {
    stop("Poster Figure 2 value check FAILED -- not saving.", call. = FALSE)
  }
  legend_guide <- ggplot2::get_guide_data(poster_main, "fill")
  legend_breaks <- legend_guide$.label
  if (!identical(as.character(legend_breaks), PAPER_IGBP_ORDER) ||
      !identical(unname(toupper(legend_guide$fill)), unname(toupper(PAPER_IGBP_COLOURS[PAPER_IGBP_ORDER])))) {
    stop("Poster Figure 2: legend order or colours differ from PAPER_IGBP_ORDER/COLOURS. Not saving.", call. = FALSE)
  }

  sizes_2 <- agu_poster_measure_by_role(poster_combined, W_IN, H_IN)
  size_summ_2 <- agu_poster_check_sizes(sizes_2, "Poster Figure 2")
  if (any(grepl("^n=", sizes_2$label))) stop("Poster Figure 2: an 'n=' count label is still drawn. Not saving.", call. = FALSE)
  ## agu_poster_measure_by_role() joins the labels of one text grob into one string, so match within strings
  if (!all(vapply(end_labels$dataset, function(l) any(grepl(l, sizes_2$label, fixed = TRUE)), TRUE))) {
    stop("Poster Figure 2: not every comparison-line label was drawn. Not saving.", call. = FALSE)
  }
  readr::write_csv(sizes_2, file.path(tempdir(), "fig02_r4_text_sizes.csv"))

  saved_poster <- save_agu_poster_figure(poster_combined, POSTER_STEM, width_in = W_IN, height_in = H_IN,
                                          pdf_device = "quartz")
  msg("Saved: ", saved_poster$png, ", ", saved_poster$pdf)

  poster_legend_lines <- c(
    "FIGURE LEGEND -- fig02_poster_cumulative_siteyears_igbp_r4.png (AGU26 poster version, round 4)",
    strrep("=", 60), "",
    "Not a numbered manuscript or SI figure. Built for the AGU 2026 poster (10 December 2026);",
    "see logs/prompts/2026-12-02_agu26_poster_figures_round4.md. Supersedes round 3",
    "(fig02_poster_cumulative_siteyears_igbp_r3.*), kept on disk with the earlier rounds.", "",
    "TITLE: Cumulative site-years of the FLUXNET Shuttle network through time, by IGBP",
    "land-cover class, with a record-length inset (poster version of manuscript Figure 2).", "",
    "DESCRIPTION:",
    "Same data, gates and processing as manuscript Figure 2 (same snapshot, same IGBP palette and",
    "order from R/plot_constants.R::PAPER_IGBP_ORDER/PAPER_IGBP_COLOURS). Marconi, La Thuile and",
    "FLUXNET2015 cumulative site-year lines are COMPARISON DATA ONLY, not primary data (CLAUDE.md",
    "Hard Rule 1); each is labelled in bold in its line's colour in the white space below the",
    "inset, joined to its own line by a thin vertical leader in the same colour. The Marconi and",
    "FLUXNET2015 leaders cross other comparison lines (and Marconi's the top of the stacked areas)",
    "on the way down; see GEOMETRY CHECK. The inset (no frame) is the record-length histogram (sites by years",
    "with data, stacked by IGBP class) with dashed lines at 5, 10 and 20 years. The IGBP legend",
    paste0("is a ", if (LEGEND_LAYOUT == "bottom") "5-column by 3-row block under the x axis" else "2-column block at the right",
           ". y axis 0 to ", format(Y_LIM, big.mark = ","), " site-years."),
    "No figure title, panel letter, or site/site-year counts are drawn in the image.", "",
    paste0("SAME VALUES AS THE PAPER (ggplot2::layer_data() vs the manuscript objects): stacked areas=", val_area,
           ", comparison lines=", val_line, ", inset histogram=", val_hist, ", threshold lines=", val_vline,
           ". Gate checks earlier in the script passed."), "",
    paste0("GEOMETRY CHECK (passed): ", geom_summary, "."), "",
    paste0("Measured text sizes (pt): ", paste(sprintf("%s %s-%s", size_summ_2$role, size_summ_2$min_pt, size_summ_2$max_pt), collapse = "; "), "."), "",
    paste0("DATA: ", SNAP_FILE), "",
    "SOURCE: scripts/generate_fig_cumulative_siteyears.R, FLUXNET_POSTER_MODE=1 block."
  )
  writeLines(poster_legend_lines, paste0(POSTER_STEM, ".legend.txt"))
  msg("Saved: ", paste0(POSTER_STEM, ".legend.txt"))

  write_output_metadata(
    saved_poster$png,
    input_sources = c(SNAP_FILE,
                       "data/snapshots/site_year_data_presence.csv",
                       "data/snapshots/sites_marconi_clean.csv", "data/snapshots/years_marconi.csv",
                       "data/snapshots/sites_la_thuile_clean.csv", "data/snapshots/years_la_thuile.csv",
                       "data/lists/LaThuileList.xlsx",
                       "data/snapshots/sites_fluxnet2015_clean.csv", "data/snapshots/years_fluxnet2015.csv"),
    notes = paste0("AGU26 poster version of Figure 2, round 4 (16x10in); not a manuscript/SI figure. Snapshot: ",
                    SNAP_FILE, " (the pin used by the paper's Figure 2). Value checks vs manuscript objects: areas=",
                    val_area, ", lines=", val_line, ", inset=", val_hist, ". Legend layout: ", LEGEND_LAYOUT,
                    "; y limit ", Y_LIM, ". Marconi/La Thuile/FLUXNET2015 are comparison data (Hard Rule 1). ",
                    "Round 4: inset frame removed; comparison-line labels below the inset with leaders. Supersedes ..._r3.* (round 3). See .legend.txt.")
  )

  msg("=== Poster mode: Figure 2 complete ===")
}

msg("=== Done ===")
