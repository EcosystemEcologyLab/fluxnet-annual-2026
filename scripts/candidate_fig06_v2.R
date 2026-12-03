## scripts/candidate_fig06_v2.R
##
## EXPLORATORY candidate redesign of paper Fig. 6 (data quality: gap-filling,
## u* threshold, VUT/CUT). Per logs/prompts/2026-12-02_fig06_v2_candidate.md.
## Does NOT replace or modify the current Fig. 6
## (scripts/generate_fig06_quality_uncertainty.R,
## review/figures/draft_manuscript_v1/). Writes only to
## review/figures/candidates/fig06_v2/.
##
## Inputs (all already on disk; no downloads, no dq_stage*.R re-run):
##   review/diagnostics/data_quality_uncertainty/table_stage3_site_year_vut_vs_cut.csv
##     the 3,960 site-years where NEE_VUT_REF and NEE_CUT_REF each pass annual
##     QC >= 0.5 (QC_THRESHOLD_YY); NEE_VUT, NEE_CUT, joint terms,
##     smaller_than_joint (|VUT - CUT| < sqrt(JOINTUNC_VUT^2 + JOINTUNC_CUT^2)).
##   .../table_stage2_site_year_nee_uncertainty.csv
##     ustar_term = (NEE_VUT_84 - NEE_VUT_16)/2 for the VUT rows; annual QC.
##   DuckDB annual table (dataset = 'FLUXMET'), read-only: per-row annual QC for
##     panel a (as the current Fig. 6a); NEE_VUT_REF_NIGHT_QC for panel d; and
##     NEE_VUT_REF/NEE_CUT_REF/NEE_VUT_16/NEE_VUT_84 for an independent re-check.
##   DuckDB daily table (dataset = 'FLUXMET'), read-only: daily
##     NEE_VUT_REF_NIGHT_QC, for a check of the annual night QC only.
##   data/snapshots/site_year_data_presence.csv: cross-check of site-year keys.
## Snapshot: fluxnet_shuttle_snapshot_20260920T102211.csv.
##
## Run from the repo root: Rscript scripts/candidate_fig06_v2.R

if (file.exists(".env")) dotenv::load_dot_env()
source("R/pipeline_config.R")
check_pipeline_config()
source("R/utils.R")
source("R/nature_format.R")
suppressPackageStartupMessages({
  library(DBI); library(duckdb); library(dplyr); library(readr); library(tidyr)
  library(ggplot2); library(patchwork); library(fs); library(scales)
})
msg <- function(...) message(format(Sys.time(), "[%Y-%m-%d %H:%M:%S]"), " ", ...)
msg("=== Fig. 6 v2 candidate ===")

SCRIPT   <- "scripts/candidate_fig06_v2.R"
DIAG     <- "review/diagnostics/data_quality_uncertainty"
STAGE2   <- file.path(DIAG, "table_stage2_site_year_nee_uncertainty.csv")
STAGE3   <- file.path(DIAG, "table_stage3_site_year_vut_vs_cut.csv")
PRESENCE <- "data/snapshots/site_year_data_presence.csv"
SNAPSHOT <- "data/snapshots/fluxnet_shuttle_snapshot_20260920T102211.csv"
DB       <- file.path(FLUXNET_DATA_ROOT, "duckdb/fluxnet.duckdb")
OUT_DIR  <- "review/figures/candidates/fig06_v2"
fs::dir_create(OUT_DIR)
STEM     <- "fig06_v2_quality_ustar"
W_MM <- NATURE_WIDTH_DOUBLE_MM; H_MM <- 150   # current Fig. 6 is 183 x 78 mm (1 row); 2 rows here
POSTER_SHARE_BELOW_1 <- 0.822548               # review/figures/poster_agu26/report_2026-12-02_r4.md
R_XMAX <- 4                                    # panel c display range (linear axis)

CHECKS <- list()
chk <- function(name, ok) {
  CHECKS[[name]] <<- isTRUE(ok)
  msg(if (isTRUE(ok)) "PASS " else "FAIL ", name)
  if (!isTRUE(ok)) stop("Check failed: ", name, call. = FALSE)
}
um <- function(x) gsub("-", "−", x, fixed = TRUE)    # Unicode minus for drawn text
pct <- function(x, d = 1) sprintf(paste0("%.", d, "f%%"), 100 * x)
fmt_n <- function(x) format(x, big.mark = ",", trim = TRUE)

VUT_CUT_COLOURS  <- c(VUT = "#2C7BB6", CUT = "#D7301F")
FOUR_VAR_COLOURS <- c(NEE_VUT = "#2C7BB6", NEE_CUT = "#D7301F", LE = "#1B9E77", H = "#E6AB02")
VAR_LABELS <- c(NEE_VUT = "NEE (VUT)", NEE_CUT = "NEE (CUT)", LE = "LE", H = "H")
tv_theme <- function() {
  theme_classic(base_size = 7) +
    theme(panel.border = element_rect(colour = "black", fill = NA, linewidth = 0.8),
          panel.background = element_blank(),
          axis.text = element_text(colour = "black"),
          axis.ticks = element_line(colour = "black"),
          axis.ticks.length = grid::unit(-3, "pt")) +
    nature_theme()
}
ANN_PT <- 6
ann_size <- ANN_PT / .pt

## =============================================================================
## Data
## =============================================================================
s3 <- read_csv(STAGE3, show_col_types = FALSE)
s2 <- read_csv(STAGE2, show_col_types = FALSE)
chk("stage3_has_3960_rows", nrow(s3) == 3960L)
chk("stage3_unique_site_year", !anyDuplicated(s3[c("site_id", "year")]))

con <- dbConnect(duckdb::duckdb(), DB, read_only = TRUE)
ann <- dbGetQuery(con, "
  SELECT site_id, TIMESTAMP AS yr, NEE_VUT_REF, NEE_CUT_REF, NEE_VUT_16, NEE_VUT_84,
         NEE_VUT_REF_QC, NEE_CUT_REF_QC, LE_F_MDS_QC, H_F_MDS_QC, NEE_VUT_REF_NIGHT_QC
  FROM annual WHERE dataset = 'FLUXMET'") |> rename(year = yr) |> mutate(year = as.integer(year))
night_daily <- dbGetQuery(con, "
  SELECT site_id, CAST(year(TIMESTAMP) AS INTEGER) AS year,
         avg(NEE_VUT_REF_NIGHT_QC) AS night_qc_daily_mean,
         sum(CASE WHEN NIGHT_D = 0 THEN 1 ELSE 0 END) AS n_days_no_night
  FROM daily WHERE dataset = 'FLUXMET' GROUP BY 1, 2")
dbDisconnect(con, shutdown = TRUE)
chk("annual_fluxmet_6336_rows", nrow(ann) == 6336L)

## Site-year table for b-d: stage3 + ustar_term (stage2 VUT rows) + annual night QC
uv <- s2 |> filter(carbon_type == "VUT") |> select(site_id, year, ustar_term, qc_vut = QC)
uc <- s2 |> filter(carbon_type == "CUT") |> select(site_id, year, qc_cut = QC)
sy <- s3 |>
  left_join(uv, by = c("site_id", "year")) |>
  left_join(uc, by = c("site_id", "year")) |>
  left_join(ann |> select(site_id, year, NEE_VUT_REF, NEE_CUT_REF, NEE_VUT_16, NEE_VUT_84,
                          NEE_VUT_REF_NIGHT_QC), by = c("site_id", "year")) |>
  left_join(night_daily, by = c("site_id", "year")) |>
  mutate(signed_diff = NEE_VUT - NEE_CUT,
         r = abs_diff / ustar_term,
         exceeds_joint = !smaller_than_joint)
chk("every_site_year_has_both_qc_pass", all(sy$qc_vut >= QC_THRESHOLD_YY & sy$qc_cut >= QC_THRESHOLD_YY))
## Independent re-check against the DuckDB annual table
chk("stage3_NEE_VUT_equals_annual", isTRUE(all.equal(sy$NEE_VUT, sy$NEE_VUT_REF, tolerance = 1e-6)))
chk("stage3_NEE_CUT_equals_annual", isTRUE(all.equal(sy$NEE_CUT, sy$NEE_CUT_REF, tolerance = 1e-6)))
chk("abs_diff_is_abs_vut_minus_cut", isTRUE(all.equal(sy$abs_diff, abs(sy$NEE_VUT - sy$NEE_CUT), tolerance = 1e-9)))
chk("ustar_term_equals_annual_84_16",
    isTRUE(all.equal(sy$ustar_term, (sy$NEE_VUT_84 - sy$NEE_VUT_16) / 2, tolerance = 1e-6)))
pres <- read_csv(PRESENCE, show_col_types = FALSE)
pres_key <- intersect(c("site_id", "year"), names(pres))
if (length(pres_key) == 2L) {
  chk("all_site_years_in_presence_table",
      nrow(anti_join(sy |> distinct(site_id, year), pres |> distinct(site_id, year), by = c("site_id", "year"))) == 0)
} else {
  msg("site_year_data_presence.csv has no site_id/year columns; key cross-check skipped")
}

no_ustar <- sy |> filter(is.na(ustar_term))
chk("four_site_years_lack_16_84", nrow(no_ustar) == 4L)
chk("no_zero_ustar_term", all(sy$ustar_term[!is.na(sy$ustar_term)] > 0))
syr <- sy |> filter(!is.na(ustar_term))
N_R <- nrow(syr)

## =============================================================================
## Statistics
## =============================================================================
st <- list()
st$n_both <- nrow(sy)
st$median_abs_diff <- median(sy$abs_diff)
st$median_signed_diff <- median(sy$signed_diff)
st$n_r <- N_R
st$share_r_below_1 <- mean(syr$r < 1)
st$n_r_below_1 <- sum(syr$r < 1)
st$n_r_eq_1 <- sum(syr$r == 1)
st$n_r_above_1 <- sum(syr$r > 1)
st$share_r_above_1 <- mean(syr$r > 1)
st$n_r_beyond_xmax <- sum(syr$r > R_XMAX)
st$halfnormal_below_1 <- 2 * pnorm(1) - 1
chk("share_below_1_matches_poster_82.25", abs(st$share_r_below_1 - POSTER_SHARE_BELOW_1) < 5e-7)
## Joint-uncertainty test on the same N_R site-years (paper: 152 of 3,960 = 3.8%)
st$n_joint_avail <- sum(!is.na(syr$exceeds_joint))
st$n_exceeds_joint <- sum(syr$exceeds_joint, na.rm = TRUE)
st$n_joint_na <- sum(is.na(syr$exceeds_joint))
st$share_exceeds_joint_of_nr <- st$n_exceeds_joint / N_R
st$share_exceeds_joint_of_avail <- st$n_exceeds_joint / st$n_joint_avail
st$paper_n_exceeds_3960 <- sum(sy$exceeds_joint, na.rm = TRUE)

## ---- Panel d variable: annual nighttime QC ------------------------------------
## NEE_VUT_REF_NIGHT_QC exists in FLUXMET_YY (annual table). Values outside
## [0, 1] are invalid and excluded from panel d (listed in the report).
night_bad_all <- ann |> filter(!is.na(NEE_VUT_REF_NIGHT_QC), NEE_VUT_REF_NIGHT_QC < 0 | NEE_VUT_REF_NIGHT_QC > 1)
night_bad <- syr |> filter(is.na(NEE_VUT_REF_NIGHT_QC) | NEE_VUT_REF_NIGHT_QC < 0 | NEE_VUT_REF_NIGHT_QC > 1)
chk("night_qc_never_NA_in_r_set", all(!is.na(syr$NEE_VUT_REF_NIGHT_QC)))
valid_annual <- ann |> filter(NEE_VUT_REF_NIGHT_QC >= 0, NEE_VUT_REF_NIGHT_QC <= 1) |>
  inner_join(night_daily, by = c("site_id", "year"))
st$night_check_n <- nrow(valid_annual)
st$night_check_median_absdiff <- median(abs(valid_annual$NEE_VUT_REF_NIGHT_QC - valid_annual$night_qc_daily_mean), na.rm = TRUE)
st$night_check_cor <- cor(valid_annual$NEE_VUT_REF_NIGHT_QC, valid_annual$night_qc_daily_mean, use = "complete.obs")
st$night_bad_rows_annual <- nrow(night_bad_all)
st$night_bad_sites_annual <- n_distinct(night_bad_all$site_id)
st$night_bad_in_r_set <- nrow(night_bad)
st$night_bad_with_no_night_days <- sum(night_bad$n_days_no_night > 0)

BIN_BREAKS <- c(-Inf, 0.7, 0.8, 0.9, Inf)
BIN_LABELS <- c("<0.7", "0.7–0.8", "0.8–0.9", "0.9–1.0")
sd_ <- syr |> filter(NEE_VUT_REF_NIGHT_QC >= 0, NEE_VUT_REF_NIGHT_QC <= 1) |>
  mutate(bin = cut(NEE_VUT_REF_NIGHT_QC, BIN_BREAKS, labels = BIN_LABELS, right = FALSE))
chk("every_valid_site_year_binned", !anyNA(sd_$bin))
st$n_d <- nrow(sd_)
st$n_d_below_05 <- sum(sd_$NEE_VUT_REF_NIGHT_QC < 0.5)
st$min_night_qc_d <- min(sd_$NEE_VUT_REF_NIGHT_QC)
bins <- sd_ |> group_by(bin) |>
  summarise(n = n(), n_r_above_1 = sum(r > 1), share_r_above_1 = mean(r > 1),
            ustar_q25 = quantile(ustar_term, 0.25), ustar_median = median(ustar_term),
            ustar_q75 = quantile(ustar_term, 0.75), ustar_min = min(ustar_term), ustar_max = max(ustar_term),
            .groups = "drop")
chk("bin_counts_sum", sum(bins$n) == st$n_d)
## Same, binned by annual NEE_VUT_REF_QC (the prompt's fallback), reported only
bins_qc <- syr |> mutate(bin = cut(qc_vut, c(0.5, 0.7, 0.8, 0.9, 1.0), include.lowest = TRUE, right = FALSE)) |>
  group_by(bin) |> summarise(n = n(), n_r_above_1 = sum(r > 1), share_r_above_1 = mean(r > 1),
                             ustar_median = median(ustar_term), .groups = "drop")
chk("bins_qc_sum", sum(bins_qc$n) == N_R)

## ---- r > 1 by IGBP, hub, site ------------------------------------------------
by_igbp <- syr |> group_by(igbp) |> summarise(n_site_years = n(), n_r_above_1 = sum(r > 1),
                                              share_r_above_1 = mean(r > 1), .groups = "drop") |>
  arrange(desc(share_r_above_1))
by_hub <- syr |> group_by(data_hub) |> summarise(n_site_years = n(), n_r_above_1 = sum(r > 1),
                                                 share_r_above_1 = mean(r > 1), .groups = "drop") |>
  arrange(desc(share_r_above_1))
by_site <- syr |> group_by(site_id, igbp, data_hub) |>
  summarise(n_years = n(), n_years_r_above_1 = sum(r > 1), share_years_r_above_1 = mean(r > 1),
            median_r = median(r), .groups = "drop") |>
  arrange(desc(share_years_r_above_1), desc(n_years_r_above_1), site_id)
top20 <- by_site |> slice_head(n = 20) |> mutate(rank = row_number(), .before = 1)
chk("igbp_counts_sum", sum(by_igbp$n_site_years) == N_R && sum(by_igbp$n_r_above_1) == st$n_r_above_1)
chk("hub_counts_sum", sum(by_hub$n_site_years) == N_R && sum(by_hub$n_r_above_1) == st$n_r_above_1)
st$top20_cutoff_share <- top20$share_years_r_above_1[20]
st$n_sites_tied_at_cutoff <- sum(by_site$share_years_r_above_1 == st$top20_cutoff_share)
st$n_sites_all_years_r_above_1 <- sum(by_site$share_years_r_above_1 == 1)

## =============================================================================
## Panels
## =============================================================================
## (a) as the current Fig. 6a
qc_long <- ann |> select(NEE_VUT = NEE_VUT_REF_QC, NEE_CUT = NEE_CUT_REF_QC, LE = LE_F_MDS_QC, H = H_F_MDS_QC) |>
  pivot_longer(everything(), names_to = "variable", values_to = "qc") |> filter(!is.na(qc)) |>
  mutate(variable = factor(variable, levels = c("NEE_VUT", "NEE_CUT", "LE", "H")))
below_half <- qc_long |> group_by(variable) |> summarise(n_below = sum(qc < 0.5), n = n(), .groups = "drop")
chk("panel_a_counts_as_current_fig6",
    identical(as.integer(below_half$n), c(4033L, 4352L, 4509L, 4638L)) &&
      identical(as.integer(below_half$n_below), c(16L, 32L, 8L, 7L)))
p_a <- ggplot(qc_long, aes(x = qc, colour = variable)) +
  geom_vline(xintercept = QC_THRESHOLD_YY, colour = "grey60", linewidth = nature_lwd(0.4), linetype = "22") +
  stat_ecdf(geom = "step", linewidth = nature_lwd(1.0)) +
  scale_colour_manual(values = FOUR_VAR_COLOURS, labels = VAR_LABELS, name = NULL) +
  scale_x_continuous(breaks = c(0.5, 0.75, 1)) +
  coord_cartesian(xlim = c(0.5, 1)) +
  scale_y_continuous(limits = c(0, 1), breaks = c(0, 0.5, 1)) +
  labs(x = "Annual QC flag (fraction measured or\ngood-quality gap-filled)", y = "Cumulative share") +
  tv_theme() +
  theme(legend.position = "inside", legend.position.inside = c(0.04, 0.97), legend.justification = c(0, 1),
        legend.background = element_rect(fill = "white", colour = NA), legend.key.size = grid::unit(6, "pt"),
        legend.key.spacing.y = grid::unit(2, "pt"), legend.text = element_text(size = 6))

## (b) VUT vs CUT density, linear axes, 1:1
lims_b <- range(c(sy$NEE_VUT, sy$NEE_CUT))
lims_b <- c(floor(lims_b[1] / 500) * 500, ceiling(lims_b[2] / 500) * 500)
lab_b <- sprintf("n = %s site-years\nMedian absolute difference = %.1f\nMedian VUT \u2212 CUT = %s",
                 fmt_n(st$n_both), st$median_abs_diff, um(sprintf("%.2f", st$median_signed_diff)))
p_b <- ggplot(sy, aes(NEE_CUT, NEE_VUT)) +
  geom_abline(slope = 1, intercept = 0, colour = "grey40", linewidth = nature_lwd(0.4), linetype = "22") +
  geom_hex(bins = 70) +
  scale_fill_viridis_c(trans = "log10", option = "mako", direction = -1, name = "Site-years",
                       breaks = c(1, 10, 100), labels = c("1", "10", "100")) +
  annotate("text", x = lims_b[1] + 0.03 * diff(lims_b), y = lims_b[2] - 0.03 * diff(lims_b), label = lab_b,
           hjust = 0, vjust = 1, size = ann_size, family = NATURE_FONT, lineheight = 0.95) +
  scale_x_continuous(labels = function(x) um(format(x, big.mark = ",", trim = TRUE))) +
  scale_y_continuous(labels = function(x) um(format(x, big.mark = ",", trim = TRUE))) +
  coord_equal(xlim = lims_b, ylim = lims_b, expand = FALSE) +
  labs(x = expression("NEE"["CUT"]*" (g C "*m^{-2}*" "*yr^{-1}*")"),
       y = expression("NEE"["VUT"]*" (g C "*m^{-2}*" "*yr^{-1}*")")) +
  tv_theme() +
  theme(legend.position = "inside", legend.position.inside = c(0.98, 0.03), legend.justification = c(1, 0),
        legend.key.width = grid::unit(4, "pt"), legend.key.height = grid::unit(7, "pt"),
        legend.title = element_text(size = 6), legend.text = element_text(size = 5),
        legend.background = element_rect(fill = "white", colour = NA))

## (c) ECDF of r with half-normal reference
hn <- tibble(x = seq(0, R_XMAX * 1.1, length.out = 400), y = 2 * pnorm(x) - 1)
lab_c1 <- sprintf("%s below 1", pct(st$share_r_below_1))
lab_c2 <- sprintf("Half-normal |z|: %s below 1", pct(st$halfnormal_below_1))
lab_c3 <- sprintf("n = %s site-years", fmt_n(st$n_r))
p_c <- ggplot() +
  geom_vline(xintercept = 1, colour = "grey40", linewidth = nature_lwd(0.4), linetype = "22") +
  geom_line(data = hn, aes(x, y), colour = "grey55", linewidth = nature_lwd(0.8)) +
  stat_ecdf(data = syr, aes(r), geom = "step", colour = VUT_CUT_COLOURS[["VUT"]], linewidth = nature_lwd(1.0)) +
  annotate("point", x = 1, y = st$share_r_below_1, colour = VUT_CUT_COLOURS[["VUT"]], size = 1.2) +
  annotate("text", x = 0.93, y = st$share_r_below_1 + 0.04, label = lab_c1, hjust = 1, vjust = 0,
           size = ann_size, family = NATURE_FONT, colour = VUT_CUT_COLOURS[["VUT"]]) +
  annotate("point", x = 1, y = st$halfnormal_below_1, colour = "grey45", size = 1.2) +
  annotate("text", x = 1.12, y = st$halfnormal_below_1 - 0.03, label = lab_c2, hjust = 0, vjust = 1,
           size = ann_size, family = NATURE_FONT, colour = "grey35") +
  annotate("text", x = R_XMAX * 0.97, y = 0.05, label = lab_c3, hjust = 1, vjust = 0,
           size = ann_size, family = NATURE_FONT) +
  scale_x_continuous(breaks = 0:R_XMAX) +
  scale_y_continuous(breaks = c(0, 0.5, 1)) +
  coord_cartesian(xlim = c(0, R_XMAX), ylim = c(0, 1), expand = TRUE) +
  labs(x = expression("|NEE"["VUT"]*" "*"−"*" NEE"["CUT"]*"| / u* half-range"),
       y = "Cumulative share") +
  tv_theme()

## (d) by annual nighttime QC: (i) share r > 1, (ii) u* half-range
bins <- bins |> mutate(bin_lab = factor(sprintf("%s\nn = %s", bin, fmt_n(n)),
                                        levels = sprintf("%s\nn = %s", bin, fmt_n(n))))
sd_ <- sd_ |> left_join(bins |> select(bin, bin_lab), by = "bin")
ymax_d1 <- ceiling(max(bins$share_r_above_1) * 10 + 0.5) / 10
p_d1 <- ggplot(bins, aes(bin_lab, share_r_above_1)) +
  geom_col(width = 0.6, fill = VUT_CUT_COLOURS[["VUT"]], alpha = 0.85) +
  geom_text(aes(label = pct(share_r_above_1)), vjust = -0.4, size = ann_size, family = NATURE_FONT) +
  scale_y_continuous(labels = function(x) paste0(100 * x, "%"), limits = c(0, ymax_d1),
                     breaks = scales::breaks_pretty(3), expand = c(0, 0)) +
  labs(x = NULL, y = "Site-years\nwith r > 1") +
  tv_theme() + theme(axis.text.x = element_blank())
p_d2 <- ggplot(sd_, aes(bin_lab, ustar_term)) +
  geom_boxplot(width = 0.6, fill = "grey85", colour = "grey20", outlier.size = 0.25, outlier.alpha = 0.4,
               linewidth = nature_lwd(0.4)) +
  scale_y_log10(labels = nature_minus_labels(drop0trailing = TRUE, big.mark = ","),
                breaks = c(0.1, 1, 10, 100, 1000)) +
  labs(x = "Annual nighttime QC flag (NEE_VUT_REF_NIGHT_QC)",
       y = expression(atop("u* half-range", "(g C "*m^{-2}*" "*yr^{-1}*")"))) +
  tv_theme() + theme(axis.text.x = element_text(lineheight = 0.9))

tag <- function(p, l) p + labs(tag = l) + theme(plot.tag = element_text(face = "bold", size = 8, family = NATURE_FONT))
fig <- (tag(p_a, "a") | tag(p_b, "b")) / (tag(p_c, "c") | (tag(p_d1, "d") / p_d2 + plot_layout(heights = c(1, 1.4)))) +
  plot_layout(heights = c(1, 1))

## =============================================================================
## Check every number drawn in the figure against the statistics / source tables
## =============================================================================
drawn <- c(lab_b, lab_c1, lab_c2, lab_c3, pct(bins$share_r_above_1), as.character(bins$bin_lab))
expected <- list(
  n_both = fmt_n(nrow(s3)),
  median_abs = sprintf("%.1f", median(abs(s3$NEE_VUT - s3$NEE_CUT))),
  median_signed = um(sprintf("%.2f", median(s3$NEE_VUT - s3$NEE_CUT))),
  share_below1 = pct(mean(abs(syr$NEE_VUT_REF - syr$NEE_CUT_REF) / ((syr$NEE_VUT_84 - syr$NEE_VUT_16) / 2) < 1)),
  halfnormal = pct(2 * pnorm(1) - 1),
  n_r = fmt_n(sum(!is.na(syr$NEE_VUT_84) & !is.na(syr$NEE_VUT_16)))
)
chk("drawn_b_n", grepl(paste0("n = ", expected$n_both, " "), lab_b, fixed = TRUE))
chk("drawn_b_median_abs", grepl(paste0("= ", expected$median_abs, "\n"), lab_b, fixed = TRUE))
chk("drawn_b_median_signed", endsWith(lab_b, paste0("= ", expected$median_signed)))
chk("drawn_c_share_below_1", startsWith(lab_c1, expected$share_below1))
chk("drawn_c_halfnormal_68.3", grepl(expected$halfnormal, lab_c2, fixed = TRUE) && expected$halfnormal == "68.3%")
chk("drawn_c_n", grepl(expected$n_r, lab_c3, fixed = TRUE))
## Panel d recomputed from the annual table directly (not via `bins`)
d_re <- ann |> inner_join(syr |> select(site_id, year), by = c("site_id", "year")) |>
  filter(NEE_VUT_REF_NIGHT_QC >= 0, NEE_VUT_REF_NIGHT_QC <= 1) |>
  mutate(rr = abs(NEE_VUT_REF - NEE_CUT_REF) / ((NEE_VUT_84 - NEE_VUT_16) / 2),
         b = cut(NEE_VUT_REF_NIGHT_QC, BIN_BREAKS, labels = BIN_LABELS, right = FALSE)) |>
  group_by(b) |> summarise(n = n(), s = mean(rr > 1), .groups = "drop")
chk("drawn_d_counts", identical(as.character(bins$bin_lab), sprintf("%s\nn = %s", d_re$b, fmt_n(d_re$n))))
chk("drawn_d_shares", identical(pct(bins$share_r_above_1), pct(d_re$s)))
## Every text grob actually rendered (outside axes) is one of the checked strings
built_text <- function(p) {
  tmp <- tempfile(fileext = ".png")
  ragg::agg_png(tmp, width = W_MM, height = H_MM, units = "mm", res = 72)
  on.exit({ grDevices::dev.off(); unlink(tmp) }, add = TRUE)
  print(p); grid::grid.force()
  labs <- character()
  walk <- function(g, skip) {
    if (is.null(g)) return(invisible())
    if (inherits(g, "gtable")) {
      for (i in seq_along(g$grobs)) walk(g$grobs[[i]], skip || grepl("^axis-[lrt]|^xlab|^ylab|^guide|^tag", g$layout$name[i]))
      return(invisible())
    }
    if (inherits(g, "text") && !skip) labs <<- c(labs, as.character(g$label))
    if (!is.null(g$children)) for (ch in g$children) walk(ch, skip)
  }
  walk(grid::grid.grab(warn = 0), FALSE)
  unique(labs[nzchar(labs)])
}
rendered <- built_text(fig)
num_rendered <- rendered[grepl("[0-9]", rendered)]
axis_ticks <- num_rendered[grepl("^[−0-9.,%]+$", num_rendered)]
unchecked <- setdiff(num_rendered, c(drawn, axis_ticks))
msg("Rendered text with digits not in the checked set: ", if (length(unchecked)) paste(unchecked, collapse = " | ") else "none")
chk("every_rendered_number_is_checked", length(unchecked) == 0)

## =============================================================================
## Save figure, legend, meta, tables
## =============================================================================
png_path <- file.path(OUT_DIR, paste0(STEM, ".png"))
pdf_path <- file.path(OUT_DIR, paste0(STEM, ".pdf"))
ggsave(png_path, fig, width = W_MM, height = H_MM, units = "mm", dpi = 600, device = ragg::agg_png, bg = "white")
ggsave(pdf_path, fig, width = W_MM, height = H_MM, units = "mm",
       device = function(filename, ...) grDevices::quartz(type = "pdf", file = filename, ...), bg = "white")
msg("Saved ", png_path, " and .pdf")

inputs <- c(SNAPSHOT, STAGE2, STAGE3, PRESENCE,
            paste0(DB, " (annual, daily; dataset = 'FLUXMET'; read-only)"), SCRIPT)
write_tab <- function(df, name, note = "") {
  p <- file.path(OUT_DIR, paste0(name, ".csv"))
  write_csv(df, p)
  write_output_metadata(p, input_sources = inputs, notes = paste("Exploratory Fig. 6 v2 candidate table.", note))
  p
}
write_tab(syr |> select(site_id, year, igbp, data_hub, NEE_VUT, NEE_CUT, signed_diff, abs_diff, ustar_term, r,
                        joint_VUT, joint_CUT, diff_joint, exceeds_joint, qc_vut, qc_cut, NEE_VUT_REF_NIGHT_QC),
          "fig06_v2_site_year_r", "One row per site-year with NEE_VUT_16/84 (3,956 of 3,960).")
write_tab(bins |> select(-bin_lab), "fig06_v2_panel_d_bins_night_qc",
          "Panel d: bins of annual NEE_VUT_REF_NIGHT_QC; site-years with night QC outside [0,1] excluded.")
write_tab(bins_qc, "fig06_v2_bins_annual_qc_not_drawn", "Same as panel d, binned by annual NEE_VUT_REF_QC; reported, not drawn.")
write_tab(by_igbp, "fig06_v2_r_above_1_by_igbp")
write_tab(by_hub, "fig06_v2_r_above_1_by_hub", "Hub = data_hub column of stage3 table.")
write_tab(top20, "fig06_v2_top20_sites_r_above_1",
          "Ranked by share of years with r > 1, then number of such years, then site_id.")
write_tab(night_bad |> select(site_id, year, igbp, data_hub, NEE_VUT_REF_NIGHT_QC, night_qc_daily_mean, n_days_no_night),
          "fig06_v2_night_qc_invalid", "Annual NEE_VUT_REF_NIGHT_QC outside [0,1]; excluded from panel d.")
write_tab(no_ustar |> select(site_id, year, igbp, data_hub), "fig06_v2_no_ustar_16_84",
          "Both-pass site-years without NEE_VUT_16/84; excluded from panels c, d.")
st_df <- tibble(statistic = names(st), value = vapply(st, function(v) format(v, digits = 10), ""))
write_tab(st_df, "fig06_v2_summary_numbers")
write_tab(tibble(check = names(CHECKS), passed = unlist(CHECKS)), "fig06_v2_checks")

legend <- c(
  "FIGURE LEGEND -- fig06_v2_quality_ustar.png (EXPLORATORY CANDIDATE, not the paper's Fig. 6)",
  "============================================================",
  "",
  "Figure 6 (candidate v2). Gap-filling, u* threshold and VUT/CUT in annual NEE.",
  "",
  sprintf("(a) ECDFs of the annual QC flag fraction for NEE_VUT_REF, NEE_CUT_REF, LE and H across all FLUXMET annual rows (as the current Fig. 6a); x axis 0.5-1.0, dashed line at the 0.5 threshold. Below 0.5 and not drawn: %s.",
          paste(sprintf("%s %d of %s", VAR_LABELS[as.character(below_half$variable)], below_half$n_below, fmt_n(below_half$n)), collapse = ", ")),
  sprintf("(b) Annual NEE_VUT_REF against NEE_CUT_REF for the %s site-years where both pass annual QC >= 0.5; hexagons shaded by site-years (log scale), linear axes, dashed 1:1 line. Median |VUT - CUT| = %.2f and median (VUT - CUT) = %.2f g C m-2 yr-1.",
          fmt_n(st$n_both), st$median_abs_diff, st$median_signed_diff),
  sprintf("(c) ECDF of r = |NEE_VUT_REF - NEE_CUT_REF| / ((NEE_VUT_84 - NEE_VUT_16)/2) for %s of those site-years (%d without NEE_VUT_16/84 excluded: %s). Grey curve: ECDF of |z| for a standard normal (half-normal; %s below 1). Dashed line at r = 1. %s of site-years have r < 1 (%s), %s have r > 1. Linear x axis shown to r = %d; %d site-years (maximum r = %.1f) lie beyond it and are counted in the curve.",
          fmt_n(st$n_r), nrow(no_ustar), paste(sprintf("%s %d", no_ustar$site_id, no_ustar$year), collapse = ", "),
          pct(st$halfnormal_below_1), pct(st$share_r_below_1, 2), fmt_n(st$n_r_below_1), fmt_n(st$n_r_above_1),
          R_XMAX, st$n_r_beyond_xmax, max(syr$r)),
  sprintf("(d) Site-years from (c) binned by the annual nighttime QC flag of NEE_VUT_REF (NEE_VUT_REF_NIGHT_QC, FLUXMET_YY). Top: share with r > 1. Bottom: u* half-range (NEE_VUT_84 - NEE_VUT_16)/2, log axis; boxes median and IQR, whiskers 1.5 x IQR. Bin counts under the bins (total %s). %d site-years at %d sites with NEE_VUT_REF_NIGHT_QC outside 0-1 in the annual file are excluded. The lowest bin includes %d site-years below 0.5 (minimum %.3f).",
          fmt_n(st$n_d), st$night_bad_in_r_set, n_distinct(night_bad$site_id), st$n_d_below_05, st$min_night_qc_d),
  sprintf("Joint-uncertainty test on the same %s site-years: %d exceed sqrt(JOINTUNC_VUT^2 + JOINTUNC_CUT^2) (%s of %s; %s of the %s with both joint terms; %d lack a joint term).",
          fmt_n(st$n_r), st$n_exceeds_joint, pct(st$share_exceeds_joint_of_nr, 2), fmt_n(st$n_r),
          pct(st$share_exceeds_joint_of_avail, 2), fmt_n(st$n_joint_avail), st$n_joint_na),
  "",
  "DATA: review/diagnostics/data_quality_uncertainty/table_stage3_site_year_vut_vs_cut.csv and table_stage2_site_year_nee_uncertainty.csv (unchanged); DuckDB annual table (FLUXMET), read-only.",
  "SNAPSHOT: fluxnet_shuttle_snapshot_20260920T102211.csv. QC threshold 0.5 (QC_THRESHOLD_YY).",
  sprintf("DIMENSIONS: %d x %d mm, 600 dpi PNG + Quartz PDF, Helvetica, white background.", W_MM, H_MM),
  sprintf("CHECKS: %d programmatic checks passed (fig06_v2_checks.csv), including every number drawn in the figure.", length(CHECKS)),
  paste0("SOURCE: ", SCRIPT, ".")
)
writeLines(legend, file.path(OUT_DIR, paste0(STEM, ".legend.txt")))
write_output_metadata(png_path, input_sources = inputs,
                      notes = "Exploratory candidate redesign of Fig. 6; does not replace review/figures/draft_manuscript_v1/fig_06_quality_uncertainty. Panel d excludes site-years whose annual NEE_VUT_REF_NIGHT_QC is outside [0,1].")
writeLines(capture.output(sessionInfo()), "outputs/session_info.txt")

## Console summary for the report
print(st_df, n = Inf)
print(bins |> select(-bin_lab)); print(bins_qc); print(by_igbp, n = Inf); print(by_hub, n = Inf)
print(top20, n = Inf, width = Inf); print(night_bad |> count(site_id))
msg("Done. ", length(CHECKS), " checks passed.")
