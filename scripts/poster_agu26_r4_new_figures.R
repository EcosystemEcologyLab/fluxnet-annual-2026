## scripts/poster_agu26_r4_new_figures.R
## AGU26 poster, round 4, steps 4 and 5 (logs/prompts/2026-12-02_agu26_poster_figures_round4.md).
##
## Poster-only figures; changes no paper figure, table or snapshot. Reads data
## already on disk; no downloads. Writes to review/figures/poster_agu26/:
##
##   fig_poster_nee_by_igbp_r4        (step 4) site-median annual NEE by IGBP class
##   fig_poster_quality_candA_r4      (step 5A) annual NEE_VUT_REF vs NEE_CUT_REF
##   fig_poster_quality_candB_r4      (step 5B) |VUT - CUT| vs u* half-range
##   fig_poster_quality_candC_r4      (step 5C) one site-year, cumulative daily NEE
## plus fig_poster_quality_candC_r4_candidates.csv (the site-year ranking for C).
##
## Sources:
##   Step 4: data/snapshots/site_flux_medians_shuttle.csv -- the paper's site-median
##     table (R/site_annual_fluxes.R::compute_site_annual_fluxes(); FLUXMET_YY;
##     QC_THRESHOLD_YY = 0.5; per-site VUT, CUT where the site has no VUT QC at all).
##     nep_median = -NEE, so NEE = -nep_median.
##   Step 5A/B: the inputs of the paper's Fig. 6
##     (scripts/generate_fig06_quality_uncertainty.R):
##     review/diagnostics/data_quality_uncertainty/table_stage3_site_year_vut_vs_cut.csv
##       (3,960 site-years where NEE_VUT_REF and NEE_CUT_REF each pass QC >= 0.5) and
##     .../table_stage2_site_year_nee_uncertainty.csv (ustar_term = (NEE_VUT_84 -
##       NEE_VUT_16)/2 for the VUT rows; annual QC of each of VUT and CUT).
##   Step 5C: those two tables to choose the site-year; the DuckDB `daily` table
##     (dataset = 'FLUXMET'; DD carbon is g C m-2 d-1, no conversion needed) for the
##     daily NEE_VUT_REF, NEE_CUT_REF, NEE_VUT_16, NEE_VUT_84;
##     data/snapshots/site_year_data_presence.csv for record length.
##
## Run from the repo root: Rscript scripts/poster_agu26_r4_new_figures.R

if (file.exists(".env")) dotenv::load_dot_env()
source("R/pipeline_config.R")
check_pipeline_config()
source("R/utils.R")
source("R/plot_constants.R")
source("R/nature_format.R")
source("R/poster_format.R")
suppressPackageStartupMessages({
  library(dplyr); library(readr); library(tidyr); library(ggplot2); library(DBI); library(duckdb)
})
msg <- function(...) message(format(Sys.time(), "[%Y-%m-%d %H:%M:%S]"), " ", ...)

OUT_DIR <- "review/figures/poster_agu26"
SCRIPT <- "scripts/poster_agu26_r4_new_figures.R"
W_IN <- 12.5; H_IN <- 6
AXIS_TITLE_PT <- 34; TICK_PT <- 28; LEGEND_PT <- 26; LABEL_PT <- 28
MEDIANS <- "data/snapshots/site_flux_medians_shuttle.csv"
DIAG <- "review/diagnostics/data_quality_uncertainty"
STAGE3 <- file.path(DIAG, "table_stage3_site_year_vut_vs_cut.csv")
STAGE2 <- file.path(DIAG, "table_stage2_site_year_nee_uncertainty.csv")
PRESENCE <- "data/snapshots/site_year_data_presence.csv"
DB <- file.path(FLUXNET_DATA_ROOT, "duckdb/fluxnet.duckdb")
VUT_CUT_COLOURS <- c(VUT = "#2C7BB6", CUT = "#D7301F")   # as the paper's Fig. 6 / S5 / S6
UNIT_YR <- "g C m⁻² yr⁻¹"
UNIT_CUM <- "g C m⁻²"
mm <- function(x) gsub("-", "−", x, fixed = TRUE)
CHECKS <- list()
chk <- function(name, ok) { CHECKS[[name]] <<- isTRUE(ok); if (!isTRUE(ok)) stop("Check failed: ", name, call. = FALSE) }

## Every text string drawn outside the axes (direct labels, annotations, legend).
drawn_text <- function(p) {
  tmp <- tempfile(fileext = ".png")
  ragg::agg_png(tmp, width = W_IN, height = H_IN, units = "in", res = 72)
  on.exit({ grDevices::dev.off(); unlink(tmp) }, add = TRUE)
  print(p); grid::grid.force()
  labs <- character()
  walk <- function(g, skip) {
    if (is.null(g)) return(invisible())
    if (inherits(g, "gtable")) {
      for (i in seq_along(g$grobs)) walk(g$grobs[[i]], skip || grepl("^axis-|^xlab|^ylab", g$layout$name[i]))
      return(invisible())
    }
    if (inherits(g, "text") && !skip) labs <<- c(labs, as.character(g$label))
    if (!is.null(g$children)) for (ch in g$children) walk(ch, skip)
  }
  walk(grid::grid.grab(warn = 0), FALSE)
  labs[nzchar(labs)]
}
finish <- function(p, stem, legend_lines, inputs, notes) {
  sizes <- agu_poster_measure_by_role(p, W_IN, H_IN)
  summ <- agu_poster_check_sizes(sizes, stem)
  saved <- save_agu_poster_figure(p, file.path(OUT_DIR, stem), width_in = W_IN, height_in = H_IN, pdf_device = "quartz")
  writeLines(c(legend_lines, "",
               paste0("Measured text sizes (pt): ", paste(sprintf("%s %s-%s", summ$role, summ$min_pt, summ$max_pt), collapse = "; "), "."),
               paste0("Print size: ", W_IN, " x ", H_IN, " in."), "",
               paste0("SOURCE: ", SCRIPT, ".")), file.path(OUT_DIR, paste0(stem, ".legend.txt")))
  write_output_metadata(saved$png, input_sources = c(inputs, SCRIPT), notes = notes)
  msg("Saved ", saved$png, " and .pdf")
  summ
}
## An annotation drawn left-aligned at fraction fx of the panel width must end
## inside the panel (0.1 in margin); panel width measured from the built plot.
ann_fits <- function(p, label, fx) {
  pw <- agu_poster_panel_size_in(p, W_IN, H_IN)[["width"]]
  tw <- max(systemfonts::string_width(strsplit(label, "\n")[[1]], family = AGU_POSTER_FONT, size = LABEL_PT, res = 72)) / 72
  fx * pw + tw <= pw - 0.1
}
## No data point under an annotation: the annotation's box (left-aligned at
## fraction fx, top at fraction fy of the panel, both in transformed units) must
## contain no (x, y) point. tx, ty: the axis transforms.
ann_clear <- function(p, label, fx, fy, x, y, xlim, ylim, tx = identity, ty = identity) {
  ps <- agu_poster_panel_size_in(p, W_IN, H_IN)
  lines <- strsplit(label, "\n")[[1]]
  tw <- max(systemfonts::string_width(lines, family = AGU_POSTER_FONT, size = LABEL_PT, res = 72)) / 72
  th <- length(lines) * LABEL_PT * 1.2 / 72
  px <- (tx(x) - tx(xlim[1])) / (tx(xlim[2]) - tx(xlim[1])); py <- (ty(y) - ty(ylim[1])) / (ty(ylim[2]) - ty(ylim[1]))
  hit <- px >= fx - 0.01 & px <= fx + tw / ps[["width"]] + 0.01 & py <= fy + 0.01 & py >= fy - th / ps[["height"]] - 0.01
  message(sprintf("ann_clear: panel %.2f x %.2f in; box x %.3f-%.3f, y %.3f-%.3f (npc); points inside: %d %s", ps[["width"]], ps[["height"]],
                  fx - 0.01, fx + tw / ps[["width"]] + 0.01, fy - th / ps[["height"]] - 0.01, fy + 0.01, sum(hit),
                  paste(sprintf("(%.0f, %.0f)", x[hit], y[hit]), collapse = " ")))
  !any(hit)
}
base_theme <- function(legend_pos = "none") {
  agu_poster_theme(axis_title_pt = AXIS_TITLE_PT, tick_pt = TICK_PT, legend_pt = LEGEND_PT) +
    theme(legend.position = legend_pos, plot.margin = margin(16, 24, 10, 12, "pt"))
}

## =============================================================================
## Step 4: site-median annual NEE by IGBP class
## =============================================================================
med <- read_csv(MEDIANS, show_col_types = FALSE)
med_meta <- jsonlite::fromJSON(paste0(MEDIANS, ".meta.json"))
chk("medians_table_one_row_per_site", !anyDuplicated(med$site_id))
nee_site <- med |> filter(!is.na(nep_median)) |>
  transmute(site_id, igbp = igbp_class, nee = -nep_median, source = nep_source, n_years = n_years_nee)
chk("every_site_class_in_paper_order", all(nee_site$igbp %in% PAPER_IGBP_ORDER))
chk("nee_source_is_VUT_or_CUT_per_site", all(nee_site$source %in% c("VUT", "CUT")))
lv4 <- PAPER_IGBP_ORDER[PAPER_IGBP_ORDER %in% nee_site$igbp]
nee_site <- nee_site |> mutate(igbp = factor(igbp, levels = lv4))
msg("Step 4: ", nrow(nee_site), " sites with a site-median NEE (", sum(nee_site$source == "VUT"), " VUT, ",
    sum(nee_site$source == "CUT"), " CUT) of ", nrow(med), " in the table; ", length(lv4), " IGBP classes")
set.seed(20261202)
p4 <- ggplot(nee_site, aes(x = igbp, y = nee)) +
  geom_hline(yintercept = 0, colour = "grey25", linewidth = nature_lwd(0.45 * AGU_POSTER_LINE_SCALE)) +
  geom_boxplot(aes(fill = igbp), colour = "grey20", outlier.shape = NA, width = 0.7, alpha = 0.85,
               linewidth = nature_lwd(0.45 * AGU_POSTER_LINE_SCALE)) +
  geom_jitter(width = 0.18, height = 0, size = 1.6, alpha = 0.55, colour = "grey15", shape = 16) +
  scale_fill_manual(values = PAPER_IGBP_COLOURS[lv4], guide = "none") +
  scale_y_continuous(labels = function(x) mm(format(x, big.mark = ",", trim = TRUE)), breaks = scales::breaks_pretty(6)) +
  labs(x = NULL, y = paste0("NEE (", UNIT_YR, ")\n← uptake   release →")) +
  scale_x_discrete(guide = guide_axis(n.dodge = 2)) +   # class codes on two staggered rows, no overlap
  base_theme() +
  theme(axis.title.y = element_text(size = 32, lineheight = 0.95))
p4_lab <- drawn_text(p4)
chk("step4_no_numbers_drawn_outside_axes", !any(grepl("[0-9]", p4_lab)))
b4 <- ggplot_build(p4)
chk("step4_points_equal_site_medians", isTRUE(all.equal(sort(b4$data[[3]]$y), sort(nee_site$nee))))
chk("step4_boxes_equal_class_quantiles", {
  q <- nee_site |> group_by(igbp) |> summarise(med = median(nee), .groups = "drop")
  isTRUE(all.equal(b4$data[[2]]$middle, q$med[match(levels(nee_site$igbp)[b4$data[[2]]$x], q$igbp)]))
})
chk("step4_box_colours_paper", identical(toupper(unique(b4$data[[2]]$fill)), toupper(unname(PAPER_IGBP_COLOURS[lv4]))))
cls_n <- nee_site |> count(igbp)
s4 <- finish(p4, "fig_poster_nee_by_igbp_r4", c(
  "FIGURE LEGEND -- fig_poster_nee_by_igbp_r4.png (AGU26 poster, round 4, 'what you get')", strrep("=", 60), "",
  "Not a numbered manuscript or SI figure. logs/prompts/2026-12-02_agu26_poster_figures_round4.md.", "",
  "Annual net ecosystem exchange (NEE) by IGBP class, one value per site: the median of the site's",
  "qualifying years, from the paper's site-median table (data/snapshots/site_flux_medians_shuttle.csv,",
  "nep_median with the sign reversed: NEE = -NEP). Each site uses NEE_VUT_REF, or NEE_CUT_REF if the",
  "site has no VUT QC values at all (per-site choice, never mixed within a site); a year qualifies",
  "when its annual NEE QC is at least QC_THRESHOLD_YY = 0.5. Negative NEE means net uptake by the",
  "ecosystem. Boxes: median and interquartile range per class, whiskers to 1.5 IQR, in the paper's",
  "IGBP order and colours (PAPER_IGBP_ORDER/PAPER_IGBP_COLOURS); dots: individual sites (jittered",
  "sideways). Horizontal line at zero. No counts are printed in the figure.", "",
  sprintf("Sites shown: %d (%d VUT, %d CUT) of the %d in the table (%d have no qualifying NEE year).",
          nrow(nee_site), sum(nee_site$source == "VUT"), sum(nee_site$source == "CUT"), nrow(med), nrow(med) - nrow(nee_site)),
  paste0("Sites per class: ", paste(sprintf("%s %d", cls_n$igbp, cls_n$n), collapse = ", "), "."),
  paste0("Snapshot of the site-median table: ", med_meta$snapshot_csv, " (", med_meta$yy_product, ").")),
  inputs = c(MEDIANS, med_meta$snapshot_csv),
  notes = "AGU26 poster round 4 step 4: site-median annual NEE (= -nep_median) by IGBP class from the paper's site_flux_medians_shuttle.csv.")

## =============================================================================
## Step 5: data
## =============================================================================
s3 <- read_csv(STAGE3, show_col_types = FALSE)
s2 <- read_csv(STAGE2, show_col_types = FALSE)
chk("stage3_is_the_3960_both_usable_site_years", nrow(s3) == 3960 && !anyDuplicated(s3[c("site_id", "year")]))
q_vut <- s2 |> filter(carbon_type == "VUT") |> select(site_id, year, ustar_term, qc_vut = QC)
q_cut <- s2 |> filter(carbon_type == "CUT") |> select(site_id, year, qc_cut = QC)
d5 <- s3 |> left_join(q_vut, by = c("site_id", "year")) |> left_join(q_cut, by = c("site_id", "year"))
chk("stage3_rows_pass_qc_both", all(d5$qc_vut >= QC_THRESHOLD_YY & d5$qc_cut >= QC_THRESHOLD_YY))
chk("abs_diff_is_abs_vut_minus_cut", isTRUE(all.equal(d5$abs_diff, abs(d5$NEE_VUT - d5$NEE_CUT), tolerance = 1e-9)))
## Recompute ustar_term from the annual table directly for the joined rows (check, not substitute).
con <- dbConnect(duckdb::duckdb(), DB, read_only = TRUE)
ann <- dbGetQuery(con, "select site_id, TIMESTAMP, NEE_VUT_16, NEE_VUT_84 from annual where dataset = 'FLUXMET'") |>
  mutate(year = as.integer(substr(as.character(TIMESTAMP), 1, 4)))
chk_u <- d5 |> filter(!is.na(ustar_term)) |> left_join(ann, by = c("site_id", "year"))
chk("ustar_term_equals_annual_84_minus_16_over_2",
    isTRUE(all.equal(chk_u$ustar_term, (chk_u$NEE_VUT_84 - chk_u$NEE_VUT_16) / 2, tolerance = 1e-6)))
MISSING_U <- d5 |> filter(is.na(ustar_term)) |> select(site_id, year)
msg("Step 5: ", nrow(d5), " site-years; ", nrow(MISSING_U), " without NEE_VUT_16/84 (skipped in B): ",
    paste(sprintf("%s %d", MISSING_U$site_id, MISSING_U$year), collapse = ", "))

## ---- Candidate A ----------------------------------------------------------
MED_ABS <- median(d5$abs_diff)
lab_A <- sprintf("Median absolute\ndifference,\nVUT vs CUT:\n%.1f %s", MED_ABS, UNIT_YR)
lim_A <- range(c(d5$NEE_VUT, d5$NEE_CUT)); lim_A <- c(floor(lim_A[1] / 500) * 500, ceiling(lim_A[2] / 500) * 500)
pA <- ggplot(d5, aes(x = NEE_CUT, y = NEE_VUT)) +
  geom_abline(slope = 1, intercept = 0, colour = "grey30", linewidth = nature_lwd(0.45 * AGU_POSTER_LINE_SCALE), linetype = "dashed") +
  geom_hex(bins = 60) +
  scale_fill_viridis_c(name = "Site-years", trans = "log10", option = "D", direction = -1,
                       breaks = c(1, 10, 100), labels = c("1", "10", "100")) +
  annotate("text", x = lim_A[1] + 0.02 * diff(lim_A), y = lim_A[2] - 0.04 * diff(lim_A), label = lab_A, lineheight = 0.95,
           hjust = 0, vjust = 1, size = LABEL_PT, size.unit = "pt", family = AGU_POSTER_FONT) +
  scale_x_continuous(labels = function(x) mm(format(x, big.mark = ",", trim = TRUE))) +
  scale_y_continuous(labels = function(x) mm(format(x, big.mark = ",", trim = TRUE))) +
  coord_cartesian(xlim = lim_A, ylim = lim_A, expand = FALSE) +   # same limits on both axes; coord limits so no hexagon is dropped
  labs(x = paste0("NEE_CUT_REF (", UNIT_YR, ")"), y = paste0("NEE_VUT_REF\n(", UNIT_YR, ")")) +
  base_theme("right") +
  theme(legend.key.height = unit(0.7, "in"), legend.key.width = unit(0.35, "in"))
A_lab <- drawn_text(pA)
chk("candA_annotation_inside_panel", ann_fits(pA, lab_A, 0.02))
chk("candA_annotation_clear_of_data", ann_clear(pA, lab_A, 0.02, 0.96, d5$NEE_CUT, d5$NEE_VUT, lim_A, lim_A))
chk("candA_printed_median_matches", lab_A %in% A_lab && sprintf("%.1f", MED_ABS) == sprintf("%.1f", median(abs(d5$NEE_VUT - d5$NEE_CUT))))
no_drop <- function(p) { w <- character(); withCallingHandlers(ggplot_build(p), warning = function(e) { w <<- c(w, conditionMessage(e)); invokeRestart("muffleWarning") }); !any(grepl("Removed", w)) }
chk("candA_hex_counts_sum_to_site_years", sum(ggplot_build(pA)$data[[2]]$count) == nrow(d5))
chk("candA_no_rows_dropped", no_drop(pA))
sA <- finish(pA, "fig_poster_quality_candA_r4", c(
  "FIGURE LEGEND -- fig_poster_quality_candA_r4.png (AGU26 poster, round 4, data-quality candidate A; exploratory)", strrep("=", 60), "",
  "Not a numbered manuscript or SI figure and does not change the paper's Fig. 6.", "",
  "Annual NEE from the two u*-filtering approaches, network-wide: NEE_VUT_REF (variable u* threshold)",
  "against NEE_CUT_REF (constant u* threshold) for every site-year where both pass the paper's",
  sprintf("quality threshold (annual QC >= %.2f on each, gated separately): %s site-years.", QC_THRESHOLD_YY, format(nrow(d5), big.mark = ",")),
  "Hexagons shaded by the number of site-years (log scale); dashed line 1:1. The printed value is the",
  sprintf("median absolute difference |NEE_VUT_REF - NEE_CUT_REF| = %.2f %s (shown to 1 decimal).", MED_ABS, "g C m-2 yr-1"), "",
  paste0("DATA: ", STAGE3, " (the input of the paper's Fig. 6 panel c).")),
  inputs = c(STAGE3, STAGE2),
  notes = sprintf("AGU26 poster round 4 data-quality candidate A (exploratory). n = %d site-years; median |VUT-CUT| = %.4f.", nrow(d5), MED_ABS))

## ---- Candidate B ----------------------------------------------------------
dB <- d5 |> filter(!is.na(ustar_term))
SHARE_BELOW <- mean(dB$abs_diff < dB$ustar_term)
N_ON <- sum(dB$abs_diff == dB$ustar_term)
lab_B <- sprintf("%.0f%% of site-years\nbelow the 1:1 line", 100 * SHARE_BELOW)
brk <- c(0, 10, 100, 1000)
pB <- ggplot(dB, aes(x = ustar_term, y = abs_diff)) +
  geom_hex(bins = 50) +
  geom_abline(slope = 1, intercept = 0, colour = "grey30", linewidth = nature_lwd(0.45 * AGU_POSTER_LINE_SCALE), linetype = "dashed") +
  scale_fill_viridis_c(name = "Site-years", trans = "log10", option = "D", direction = -1,
                       breaks = c(1, 10, 100), labels = c("1", "10", "100")) +
  scale_x_continuous(trans = scales::pseudo_log_trans(sigma = 1, base = 10), breaks = brk, labels = c("0", "10", "100", "1,000")) +
  scale_y_continuous(trans = scales::pseudo_log_trans(sigma = 1, base = 10), breaks = brk, labels = c("0", "10", "100", "1,000")) +
  annotate("text", x = 0.6, y = 3500, label = lab_B, hjust = 0, vjust = 1, lineheight = 0.95, size = LABEL_PT, size.unit = "pt", family = AGU_POSTER_FONT) +
  coord_cartesian(xlim = c(-0.05, 1100), ylim = c(-0.05, 4000), expand = FALSE) +   # y extended above the data (max 641) to hold the annotation; coord limits so no hexagon is dropped
  labs(x = paste0("u* uncertainty, (NEE_VUT_84 − NEE_VUT_16)/2\n(", UNIT_YR, ")"),
       y = paste0("Absolute difference,\nVUT − CUT\n(", UNIT_YR, ")")) +
  base_theme("right") +
  theme(legend.key.height = unit(0.7, "in"), legend.key.width = unit(0.35, "in"), axis.title.x = element_text(lineheight = 0.95))
B_lab <- drawn_text(pB)
chk("candB_printed_share_matches", lab_B %in% B_lab)
pl10 <- scales::pseudo_log_trans(sigma = 1, base = 10)$transform
fxB <- (pl10(0.6) - pl10(-0.05)) / (pl10(1100) - pl10(-0.05)); fyB <- (pl10(3500) - pl10(-0.05)) / (pl10(4000) - pl10(-0.05))
chk("candB_annotation_inside_panel", ann_fits(pB, lab_B, fxB))
chk("candB_annotation_clear_of_data", ann_clear(pB, lab_B, fxB, fyB, dB$ustar_term, dB$abs_diff, c(-0.05, 1100), c(-0.05, 4000), pl10, pl10))
chk("candB_all_points_inside_limits", max(dB$ustar_term) <= 1100 && max(dB$abs_diff) <= 4000)
chk("candB_hex_counts_sum_to_site_years", sum(ggplot_build(pB)$data[[1]]$count) == nrow(dB))
chk("candB_no_rows_dropped", no_drop(pB))
sB <- finish(pB, "fig_poster_quality_candB_r4", c(
  "FIGURE LEGEND -- fig_poster_quality_candB_r4.png (AGU26 poster, round 4, data-quality candidate B; exploratory)", strrep("=", 60), "",
  "Not a numbered manuscript or SI figure and does not change the paper's Fig. 6.", "",
  "Network-wide, for the site-years of candidate A: the absolute VUT/CUT difference, |NEE_VUT_REF -",
  "NEE_CUT_REF| (y), against the u* uncertainty of NEE_VUT, half the 16th-84th percentile range",
  "(NEE_VUT_84 - NEE_VUT_16)/2 (x; the paper's Fig. 6 'u*-threshold term'). Both axes pseudo-log",
  "(linear below 1, logarithmic above; zero is shown at 0, not dropped or replaced). Hexagons shaded",
  "by the number of site-years (log scale); dashed line 1:1.",
  sprintf("Site-years: %s (%d of the %s have no NEE_VUT_16/84 in the annual data and are skipped: %s).",
          format(nrow(dB), big.mark = ","), nrow(MISSING_U), format(nrow(d5), big.mark = ","),
          paste(sprintf("%s %d", MISSING_U$site_id, MISSING_U$year), collapse = ", ")),
  sprintf("Share below the 1:1 line (|VUT - CUT| < u* half-range): %.4f (printed as %.0f%%); %d site-years lie exactly on it; %d have |VUT - CUT| = 0.",
          SHARE_BELOW, 100 * SHARE_BELOW, N_ON, sum(dB$abs_diff == 0)), "",
  paste0("DATA: ", STAGE3, "; ", STAGE2, " (ustar_term, checked against the DuckDB annual table).")),
  inputs = c(STAGE3, STAGE2, DB),
  notes = sprintf("AGU26 poster round 4 data-quality candidate B (exploratory). n = %d; share below 1:1 = %.6f.", nrow(dB), SHARE_BELOW))

## ---- Candidate C: choose the site-year ---------------------------------------
FOREST <- c("ENF", "EBF", "DNF", "DBF", "MF")
LONG_YEARS <- 10; HIGH_QC <- 0.9
presence <- read_csv(PRESENCE, show_col_types = FALSE) |> mutate(has_data = as.logical(has_data))
rec_len <- presence |> group_by(site_id) |> summarise(record_years = sum(has_data), .groups = "drop")
net <- dB |> mutate(pr_diff = percent_rank(abs_diff), pr_u = percent_rank(ustar_term))
cand <- net |> left_join(rec_len, by = "site_id") |>
  filter(igbp %in% FOREST, record_years >= LONG_YEARS, qc_vut >= HIGH_QC, qc_cut >= HIGH_QC) |>
  mutate(distance = abs(pr_diff - 0.5) + abs(pr_u - 0.5)) |> arrange(distance)
msg("Step 5C: ", nrow(cand), " forest site-years with record >= ", LONG_YEARS, " years and both QC >= ", HIGH_QC,
    "; network medians |VUT-CUT| = ", round(median(dB$abs_diff), 3), ", u* half-range = ", round(median(dB$ustar_term), 3))
## Daily completeness of the four variables for the top candidates (skip, never substitute).
daily_for <- function(site, yr) {
  dbGetQuery(con, sprintf(paste("select TIMESTAMP, NEE_VUT_REF, NEE_CUT_REF, NEE_VUT_16, NEE_VUT_84 from daily",
                                "where dataset = 'FLUXMET' and site_id = '%s'"), site)) |>
    mutate(date = as.Date(TIMESTAMP)) |>   # DATE in the daily table
    filter(as.integer(format(date, "%Y")) == yr) |> arrange(date)
}
top <- head(cand, 10)
top$n_days <- NA_integer_; top$days_in_year <- NA_integer_; top$n_missing <- NA_integer_
for (i in seq_len(nrow(top))) {
  dd <- daily_for(top$site_id[i], top$year[i])
  top$n_days[i] <- nrow(dd)
  top$days_in_year[i] <- as.integer(as.Date(sprintf("%d-12-31", top$year[i])) - as.Date(sprintf("%d-01-01", top$year[i]))) + 1L
  top$n_missing[i] <- sum(!stats::complete.cases(dd[c("NEE_VUT_REF", "NEE_CUT_REF", "NEE_VUT_16", "NEE_VUT_84")]))
}
top <- top |> mutate(daily_complete = n_days == days_in_year & n_missing == 0)
readr::write_csv(top |> transmute(rank = row_number(), site_id, year, igbp, data_hub, record_years, qc_vut, qc_cut,
                                  NEE_VUT, NEE_CUT, abs_diff, ustar_term, pr_abs_diff = pr_diff, pr_ustar = pr_u,
                                  distance, n_days, days_in_year, n_missing, daily_complete),
                 file.path(OUT_DIR, "fig_poster_quality_candC_r4_candidates.csv"))
write_output_metadata(file.path(OUT_DIR, "fig_poster_quality_candC_r4_candidates.csv"), input_sources = c(STAGE3, STAGE2, PRESENCE, DB, SCRIPT),
  notes = paste("Site-year ranking for poster candidate C: forest IGBP (ENF, EBF, DNF, DBF, MF), record >= 10 years with data,",
                "annual QC >= 0.9 on both NEE_VUT_REF and NEE_CUT_REF; distance = |percentile rank of |VUT-CUT| - 0.5| +",
                "|percentile rank of u* half-range - 0.5| over the network's site-years (candidate B set). Top 10 by distance."))
print(as.data.frame(top |> select(site_id, year, igbp, record_years, qc_vut, qc_cut, abs_diff, ustar_term, distance, n_days, n_missing)))
pick <- top |> filter(daily_complete) |> slice(1)
chk("candC_a_candidate_has_complete_daily_data", nrow(pick) == 1)
skipped_C <- top |> filter(row_number() < which(top$site_id == pick$site_id & top$year == pick$year))
dC <- daily_for(pick$site_id, pick$year) |>
  mutate(VUT = cumsum(NEE_VUT_REF), CUT = cumsum(NEE_CUT_REF), lo = cumsum(NEE_VUT_16), hi = cumsum(NEE_VUT_84))
dbDisconnect(con, shutdown = TRUE)
## Daily sums vs the annual values (recorded, not required to match): ONEFlux
## selects the REF member and the percentiles separately at each temporal
## resolution, so a sum of daily REF/percentile values need not equal the annual
## REF/percentile value.
END_VUT <- dplyr::last(dC$VUT); END_CUT <- dplyr::last(dC$CUT)
END_LO <- dplyr::last(dC$lo); END_HI <- dplyr::last(dC$hi)
ann_pick <- ann |> filter(site_id == pick$site_id, year == pick$year)
chk("candC_annual_row_found", nrow(ann_pick) == 1)
CMP_C <- tibble::tibble(
  quantity = c("NEE_VUT_REF", "NEE_CUT_REF", "NEE_VUT_16", "NEE_VUT_84", "u* half-range (84-16)/2"),
  sum_of_daily = c(END_VUT, END_CUT, END_LO, END_HI, (END_HI - END_LO) / 2),
  annual = c(pick$NEE_VUT, pick$NEE_CUT, ann_pick$NEE_VUT_16, ann_pick$NEE_VUT_84, pick$ustar_term))
print(as.data.frame(CMP_C))
lab_C <- sprintf("%s, %d (%s)", pick$site_id, pick$year, pick$igbp)
long <- dC |> select(date, VUT, CUT) |> pivot_longer(c(VUT, CUT), names_to = "series", values_to = "cum") |>
  mutate(series = factor(series, levels = c("VUT", "CUT")))
end_lab <- tibble(series = factor(c("VUT", "CUT"), levels = c("VUT", "CUT")), date = max(dC$date), cum = c(END_VUT, END_CUT),
                  label = c("NEE_VUT_REF", "NEE_CUT_REF"))
pC <- ggplot() +
  geom_hline(yintercept = 0, colour = "grey60", linewidth = nature_lwd(0.3 * AGU_POSTER_LINE_SCALE)) +
  geom_ribbon(data = dC, aes(x = date, ymin = pmin(lo, hi), ymax = pmax(lo, hi), fill = "NEE_VUT_16 to\nNEE_VUT_84"), alpha = 0.3) +
  scale_fill_manual(values = c("NEE_VUT_16 to\nNEE_VUT_84" = VUT_CUT_COLOURS[["VUT"]]), name = NULL) +
  geom_line(data = long, aes(x = date, y = cum, colour = series, linetype = series), linewidth = 1.6) +
  scale_colour_manual(values = VUT_CUT_COLOURS, labels = c(VUT = "NEE_VUT_REF", CUT = "NEE_CUT_REF"), name = lab_C) +
  scale_linetype_manual(values = c(VUT = "solid", CUT = "22"), labels = c(VUT = "NEE_VUT_REF", CUT = "NEE_CUT_REF"), name = lab_C) +
  guides(colour = guide_legend(order = 1), linetype = guide_legend(order = 1), fill = guide_legend(order = 2)) +
  scale_x_date(date_breaks = "2 months", date_labels = "%b", expand = expansion(mult = c(0.01, 0.01))) +
  scale_y_continuous(labels = function(x) mm(format(x, big.mark = ",", trim = TRUE))) +
  labs(x = NULL, y = paste0("Cumulative NEE\n(", UNIT_CUM, ")")) +
  base_theme("inside") +
  theme(legend.position.inside = c(0.01, 0.02), legend.justification.inside = c(0, 0), legend.box.just = "left",
        legend.title = element_text(size = LEGEND_PT + 2, face = "bold"), legend.key.width = unit(0.8, "in"),
        legend.spacing.y = unit(2, "pt"), legend.background = element_rect(fill = "white", colour = NA))
C_lab <- drawn_text(pC)
## The inside legend must not cover the lines or the ribbon: its box (measured
## from the built gtable) in data units must lie below everything drawn over its x span.
legend_clear_C <- local({
  tmp <- tempfile(fileext = ".png"); ragg::agg_png(tmp, width = W_IN, height = H_IN, units = "in", res = 72)
  on.exit({ grDevices::dev.off(); unlink(tmp) }, add = TRUE)
  g <- ggplotGrob(pC); gb <- g$grobs[[which(grepl("^guide-box-inside", g$layout$name))]]
  lw <- grid::convertWidth(grid::grobWidth(gb), "in", TRUE); lh <- grid::convertHeight(grid::grobHeight(gb), "in", TRUE)
  ps <- agu_poster_panel_size_in(pC, W_IN, H_IN)
  b <- ggplot_build(pC); xr <- b$layout$panel_params[[1]]$x.range; yr <- b$layout$panel_params[[1]]$y.range
  x1 <- xr[1] + (0.01 + lw / ps[["width"]]) * diff(xr); y1 <- yr[1] + (0.02 + lh / ps[["height"]]) * diff(yr)
  under <- dC |> filter(as.numeric(date) <= x1)
  lowest <- min(c(under$lo, under$hi, under$VUT, under$CUT))
  message(sprintf("candC legend: %.2f x %.2f in; right edge %s, top %.0f; lowest drawn value over its span %.0f",
                  lw, lh, format(as.Date(x1, origin = "1970-01-01")), y1, lowest))
  y1 < lowest
})
chk("candC_legend_clear_of_lines_and_ribbon", legend_clear_C)
chk("candC_site_label_drawn", lab_C %in% C_lab)
chk("candC_no_other_numbers_drawn", all(!grepl("[0-9]", setdiff(C_lab, c(lab_C, "NEE_VUT_16 to\nNEE_VUT_84")))))
sC <- finish(pC, "fig_poster_quality_candC_r4", c(
  "FIGURE LEGEND -- fig_poster_quality_candC_r4.png (AGU26 poster, round 4, data-quality candidate C; exploratory)", strrep("=", 60), "",
  "Not a numbered manuscript or SI figure and does not change the paper's Fig. 6.", "",
  sprintf("One site-year, %s: cumulative daily NEE through the year. Lines: NEE_VUT_REF (solid) and", lab_C),
  "NEE_CUT_REF (dashed), summed from 1 January. Ribbon: the cumulative sums of the daily NEE_VUT_16",
  "and NEE_VUT_84 (16th and 84th percentiles of the u*-threshold ensemble), i.e. the u* range as the",
  "daily percentiles accumulate (not a percentile of the annual sum). Daily FLUXMET (DD) values in",
  "g C m-2 d-1, no conversion. Negative values mean net uptake.", "",
  "SITE-YEAR CHOICE (objective): forest IGBP class (ENF, EBF, DNF, DBF, MF); record of at least 10",
  "years with data (site_year_data_presence.csv); annual QC >= 0.9 on both NEE_VUT_REF and",
  "NEE_CUT_REF; then the smallest distance |percentile rank of |VUT - CUT| - 0.5| + |percentile rank",
  "of the u* half-range - 0.5|, ranks over the network's site-years (candidate B set); the daily data",
  "for all four variables must be complete for the year.",
  paste0("Three closest: ", paste(sprintf("%s %d (%s, |VUT-CUT| %.1f, u* half-range %.1f, distance %.3f)", top$site_id[1:3], top$year[1:3],
                                          top$igbp[1:3], top$abs_diff[1:3], top$ustar_term[1:3], top$distance[1:3]), collapse = "; "), "."),
  sprintf("Used: %s %d (rank %d)%s.", pick$site_id, pick$year, which(top$site_id == pick$site_id & top$year == pick$year),
          if (nrow(skipped_C)) paste0("; higher-ranked site-years skipped for incomplete daily data: ",
                                      paste(sprintf("%s %d", skipped_C$site_id, skipped_C$year), collapse = ", ")) else ""),
  "DAILY SUMS VS ANNUAL VALUES (g C m-2 yr-1): ONEFlux selects the REF member and the percentiles",
  "separately at each temporal resolution, so the year-end values here (sums of daily values) differ",
  "from the annual product used to choose the site-year:",
  paste0("  ", CMP_C$quantity, ": sum of daily ", sprintf("%.1f", CMP_C$sum_of_daily), ", annual ", sprintf("%.1f", CMP_C$annual)),
  "In particular the ribbon's year-end width (accumulated daily 16th-84th percentiles) is wider than the",
  "annual 16th-84th percentile range.", "",
  paste0("DATA: DuckDB daily table (FLUXMET), ", DB, "; ranking in fig_poster_quality_candC_r4_candidates.csv.")),
  inputs = c(DB, STAGE3, STAGE2, PRESENCE),
  notes = sprintf("AGU26 poster round 4 data-quality candidate C (exploratory). Site-year %s %d.", pick$site_id, pick$year))

## ---- Summary ---------------------------------------------------------------
cat("\n==== CHECKS ====\n"); print(unlist(CHECKS))
cat(sprintf("\nStep 4: %d sites (%d VUT, %d CUT), %d classes\n", nrow(nee_site), sum(nee_site$source == "VUT"), sum(nee_site$source == "CUT"), length(lv4)))
cat(sprintf("A: n = %d; median |VUT-CUT| = %.4f\n", nrow(d5), MED_ABS))
cat(sprintf("B: n = %d; share below = %.6f; on line = %d; zero diffs = %d; skipped = %d\n", nrow(dB), SHARE_BELOW, N_ON, sum(dB$abs_diff == 0), nrow(MISSING_U)))
cat(sprintf("C: %s %d; end VUT %.2f CUT %.2f\n", pick$site_id, pick$year, END_VUT, END_CUT))
for (s in list(s4, sA, sB, sC)) print(s)
