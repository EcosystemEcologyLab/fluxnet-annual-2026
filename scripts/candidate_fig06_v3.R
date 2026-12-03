## scripts/candidate_fig06_v3.R
##
## EXPLORATORY Fig. 6 redesign, round v3. Per logs/prompts/2026-12-02_fig06_v3_candidates.md.
## Builds on scripts/candidate_fig06_v2.R. Does NOT modify the current Fig. 6, its script,
## review/figures/draft_manuscript_v1/ or the v2 files. Writes only to
## review/figures/candidates/fig06_v3/.
##
## Inputs (read-only, no downloads):
##   DuckDB annual, monthly, daily tables (dataset = 'FLUXMET').
##   data/snapshots/fluxnet_shuttle_snapshot_20260920T102211.csv (IGBP class per site).
##   review/diagnostics/data_quality_uncertainty/table_stage3_site_year_vut_vs_cut.csv and
##     table_stage2_site_year_nee_uncertainty.csv: used ONLY as independent cross-checks of
##     the numbers drawn in figures 1 and 2 (the figures themselves are built from DuckDB).
##
## Quality rule: QC >= 0.5 at each resolution (QC_THRESHOLD_YY/MM/DD, all 0.5). NEE VUT and
## GPP/RECO (VUT): NEE_VUT_REF_QC; NEE CUT: NEE_CUT_REF_QC; LE, LE_CORR: LE_F_MDS_QC; H, H_CORR:
## H_F_MDS_QC. Native units: carbon YY g C m-2 yr-1, MM/DD g C m-2 d-1; LE and H W m-2 (mean
## over the period).
##
## Run from the repo root: Rscript scripts/candidate_fig06_v3.R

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
msg("=== Fig. 6 v3 candidates ===")

SCRIPT   <- "scripts/candidate_fig06_v3.R"
SNAPSHOT <- "data/snapshots/fluxnet_shuttle_snapshot_20260920T102211.csv"
DIAG     <- "review/diagnostics/data_quality_uncertainty"
STAGE2   <- file.path(DIAG, "table_stage2_site_year_nee_uncertainty.csv")
STAGE3   <- file.path(DIAG, "table_stage3_site_year_vut_vs_cut.csv")
DB       <- file.path(FLUXNET_DATA_ROOT, "duckdb/fluxnet.duckdb")
OUT_DIR  <- "review/figures/candidates/fig06_v3"
TAB_DIR  <- file.path(OUT_DIR, "tables")
fs::dir_create(TAB_DIR)
QC_MIN <- 0.5
stopifnot(QC_THRESHOLD_YY == QC_MIN, QC_THRESHOLD_MM == QC_MIN, QC_THRESHOLD_DD == QC_MIN)
INPUTS <- c(SNAPSHOT, paste0(DB, " (annual, monthly, daily; dataset = 'FLUXMET'; read-only)"), SCRIPT)

CHECKS <- list()
chk <- function(name, ok) {
  CHECKS[[name]] <<- isTRUE(ok)
  msg(if (isTRUE(ok)) "PASS " else "FAIL ", name)
  if (!isTRUE(ok)) stop("Check failed: ", name, call. = FALSE)
}
um <- function(x) gsub("-", "−", x, fixed = TRUE)
lab_num <- function(x) um(format(x, big.mark = ",", trim = TRUE, scientific = FALSE, drop0trailing = TRUE))
fmt_n <- function(x) format(x, big.mark = ",", trim = TRUE)
U_YR  <- "g C m⁻² yr⁻¹"
U_D   <- "g C m⁻² d⁻¹"
U_W   <- "W m⁻²"
ANN_PT <- 6; ann_size <- ANN_PT / .pt; SMALL_SIZE <- 5 / .pt
VUT_BLUE <- "#2C7BB6"
TERM_COLOURS <- c(random = "#1B9E77", ustar = "#2C7BB6", partitioning = "#D95F02", closure = "#7570B3")
TERM_LABELS  <- c(random = "Random (RANDUNC)", ustar = "u* threshold ((X_84 − X_16)/2)",
                  partitioning = "Partitioning (abs(NT − DT))", closure = "Energy closure (abs(CORR − F_MDS))")

paper_theme <- function() {
  theme_classic(base_size = 7) +
    theme(panel.border = element_rect(colour = "black", fill = NA, linewidth = 0.8),
          panel.background = element_blank(),
          axis.text = element_text(colour = "black"),
          axis.ticks = element_line(colour = "black"),
          axis.ticks.length = grid::unit(-3, "pt"),
          strip.background = element_blank(),
          strip.text = element_text(size = 6, face = "bold")) +
    nature_theme()
}
## Two-line axis titles: plain language, then technical name and units
ax <- function(plain, tech) paste0(plain, "\n(", tech, ")")

## Every text string rendered inside the panels / strips (axes, legends and titles skipped)
rendered_text <- function(p, w_mm, h_mm) {
  tmp <- tempfile(fileext = ".png")
  ragg::agg_png(tmp, width = w_mm, height = h_mm, units = "mm", res = 600)
  on.exit({ grDevices::dev.off(); unlink(tmp) }, add = TRUE)
  print(p); grid::grid.force()
  labs <- character()
  walk <- function(g, skip) {
    if (is.null(g)) return(invisible())
    if (inherits(g, "gtable")) {
      for (i in seq_along(g$grobs)) walk(g$grobs[[i]], skip || grepl("^axis-|^xlab|^ylab|^guide|^tag|^title", g$layout$name[i]))
      return(invisible())
    }
    if (inherits(g, "text") && !skip) labs <<- c(labs, as.character(g$label))
    if (!is.null(g$children)) for (ch in g$children) walk(ch, skip)
  }
  walk(grid::grid.grab(warn = 0), FALSE)
  unique(labs[nzchar(labs)])
}
## Every rendered string containing a digit must be one of the checked strings
check_rendered <- function(stem, p, w_mm, h_mm, checked) {
  r <- rendered_text(p, w_mm, h_mm)
  num <- r[grepl("[0-9]", r)]
  unchecked <- setdiff(num, checked)
  msg(stem, ": rendered strings with digits: ", length(num), "; unchecked: ",
      if (length(unchecked)) paste(unchecked, collapse = " | ") else "none")
  chk(paste0(stem, "_every_rendered_number_checked"), length(unchecked) == 0)
}
save_fig <- function(p, stem, w_mm, h_mm, legend_lines, notes = "") {
  png_path <- file.path(OUT_DIR, paste0(stem, ".png"))
  pdf_path <- file.path(OUT_DIR, paste0(stem, ".pdf"))
  ## Devices opened directly: ggsave(device = ragg::agg_png, dpi = 600) under ggplot2 4.0.3 /
  ## ragg 1.5.2 lays text out at the wrong scale (tick labels drawn over axis titles); opening
  ## ragg::agg_png(res = 600) directly does not. See report.
  ragg::agg_png(png_path, width = w_mm, height = h_mm, units = "mm", res = 600, background = "white")
  print(p); grDevices::dev.off()
  grDevices::quartz(type = "pdf", file = pdf_path, width = w_mm / 25.4, height = h_mm / 25.4, bg = "white")
  print(p); grDevices::dev.off()
  writeLines(c(paste0("FIGURE LEGEND -- ", stem, ".png (EXPLORATORY CANDIDATE, Fig. 6 v3; not the paper's Fig. 6)"),
               strrep("=", 60), "", legend_lines, "",
               "SNAPSHOT: fluxnet_shuttle_snapshot_20260920T102211.csv. QC >= 0.5 (see QC rule above / report).",
               sprintf("DIMENSIONS: %s x %s mm, 600 dpi PNG + Quartz PDF, Helvetica, white background.", w_mm, h_mm),
               paste0("SOURCE: ", SCRIPT, ".")),
             file.path(OUT_DIR, paste0(stem, ".legend.txt")))
  write_output_metadata(png_path, input_sources = INPUTS,
                        notes = paste("Exploratory Fig. 6 v3 candidate; does not replace the paper's Fig. 6.", notes))
  msg("Saved ", png_path)
  png_path
}
write_tab <- function(df, name, note = "") {
  p <- file.path(TAB_DIR, paste0(name, ".csv"))
  write_csv(df, p)
  write_output_metadata(p, input_sources = INPUTS, notes = paste("Exploratory Fig. 6 v3 table.", note))
  p
}

## =============================================================================
## Data
## =============================================================================
snap <- read_csv(SNAPSHOT, show_col_types = FALSE) |> distinct(site_id, igbp)
chk("snapshot_one_igbp_per_site", !anyDuplicated(snap$site_id))
con <- dbConnect(duckdb::duckdb(), DB, read_only = TRUE)
ann <- dbGetQuery(con, "SELECT * FROM annual WHERE dataset = 'FLUXMET'") |>
  mutate(year = as.integer(TIMESTAMP)) |> left_join(snap, by = "site_id")
chk("annual_6336_rows", nrow(ann) == 6336L)
chk("every_annual_site_has_igbp", !anyNA(ann$igbp))

## ---- Variable availability (annual) ------------------------------------------
avail_spec <- tribble(
  ~variable,              ~qc,
  "NEE_VUT_REF", "NEE_VUT_REF_QC", "NEE_VUT_REF_RANDUNC", "NEE_VUT_REF_QC", "NEE_VUT_REF_JOINTUNC", "NEE_VUT_REF_QC",
  "NEE_VUT_16", "NEE_VUT_REF_QC", "NEE_VUT_84", "NEE_VUT_REF_QC",
  "NEE_CUT_REF", "NEE_CUT_REF_QC", "NEE_CUT_REF_RANDUNC", "NEE_CUT_REF_QC", "NEE_CUT_REF_JOINTUNC", "NEE_CUT_REF_QC",
  "NEE_CUT_16", "NEE_CUT_REF_QC", "NEE_CUT_84", "NEE_CUT_REF_QC",
  "GPP_NT_VUT_REF", "NEE_VUT_REF_QC", "GPP_NT_VUT_16", "NEE_VUT_REF_QC", "GPP_NT_VUT_84", "NEE_VUT_REF_QC",
  "GPP_DT_VUT_REF", "NEE_VUT_REF_QC", "GPP_DT_VUT_16", "NEE_VUT_REF_QC", "GPP_DT_VUT_84", "NEE_VUT_REF_QC",
  "RECO_NT_VUT_REF", "NEE_VUT_REF_QC", "RECO_NT_VUT_16", "NEE_VUT_REF_QC", "RECO_NT_VUT_84", "NEE_VUT_REF_QC",
  "RECO_DT_VUT_REF", "NEE_VUT_REF_QC", "RECO_DT_VUT_16", "NEE_VUT_REF_QC", "RECO_DT_VUT_84", "NEE_VUT_REF_QC",
  "LE_F_MDS", "LE_F_MDS_QC", "LE_CORR", "LE_F_MDS_QC", "LE_CORR_25", "LE_F_MDS_QC", "LE_CORR_75", "LE_F_MDS_QC",
  "LE_RANDUNC", "LE_F_MDS_QC",
  "H_F_MDS", "H_F_MDS_QC", "H_CORR", "H_F_MDS_QC", "H_CORR_25", "H_F_MDS_QC", "H_CORR_75", "H_F_MDS_QC",
  "H_RANDUNC", "H_F_MDS_QC")
gpp_reco_randunc <- grep("^(GPP|RECO)_.*RANDUNC", names(ann), value = TRUE)
avail <- avail_spec |> rowwise() |> mutate(
  exists = variable %in% names(ann),
  n_non_missing = if (exists) sum(!is.na(ann[[variable]])) else NA_integer_,
  n_site_years_pass_qc = if (exists) sum(!is.na(ann[[variable]]) & !is.na(ann[[qc]]) & ann[[qc]] >= QC_MIN) else NA_integer_,
  n_sites_pass_qc = if (exists) n_distinct(ann$site_id[!is.na(ann[[variable]]) & !is.na(ann[[qc]]) & ann[[qc]] >= QC_MIN]) else NA_integer_,
  min = if (exists) min(ann[[variable]], na.rm = TRUE) else NA_real_,
  max = if (exists) max(ann[[variable]], na.rm = TRUE) else NA_real_) |> ungroup()
other_gpp_reco_unc <- grep("^(GPP|RECO)_(NT|DT)_VUT_(SE|RANDUNC|JOINTUNC)", names(ann), value = TRUE)
write_tab(avail, "fig06v3_variable_availability",
          paste0("Annual FLUXMET. GPP/RECO random-uncertainty columns present: ",
                 if (length(gpp_reco_randunc)) paste(gpp_reco_randunc, collapse = ", ") else "none",
                 ". Other GPP/RECO VUT spread columns present: ", paste(other_gpp_reco_unc, collapse = ", "), "."))
print(as.data.frame(avail))
## Out-of-range NIGHT/DAY QC rows (v2 finding): not used by any v3 figure
nd_cols <- grep("_(NIGHT|DAY)_QC$", names(ann), value = TRUE)
nd_bad <- ann[rowSums(sapply(nd_cols, function(c) !is.na(ann[[c]]) & (ann[[c]] < 0 | ann[[c]] > 1))) > 0, c("site_id", "year")]
v2_bad <- ann |> filter(NEE_VUT_REF_NIGHT_QC < 0 | NEE_VUT_REF_NIGHT_QC > 1) |> select(site_id, year)
chk("v2_out_of_range_rows_58", nrow(v2_bad) == 58L)

## Product definitions (annual column names; same names at MM/DD)
products <- tribble(
  ~product,   ~group,   ~flux,             ~qc,              ~randunc,               ~p16,             ~p84,             ~nt,              ~dt,              ~uncorr,
  "NEE VUT",  "carbon", "NEE_VUT_REF",     "NEE_VUT_REF_QC", "NEE_VUT_REF_RANDUNC",  "NEE_VUT_16",     "NEE_VUT_84",     NA,               NA,               NA,
  "NEE CUT",  "carbon", "NEE_CUT_REF",     "NEE_CUT_REF_QC", "NEE_CUT_REF_RANDUNC",  "NEE_CUT_16",     "NEE_CUT_84",     NA,               NA,               NA,
  "GPP NT",   "carbon", "GPP_NT_VUT_REF",  "NEE_VUT_REF_QC", NA,                     "GPP_NT_VUT_16",  "GPP_NT_VUT_84",  "GPP_NT_VUT_REF", "GPP_DT_VUT_REF", NA,
  "GPP DT",   "carbon", "GPP_DT_VUT_REF",  "NEE_VUT_REF_QC", NA,                     "GPP_DT_VUT_16",  "GPP_DT_VUT_84",  "GPP_NT_VUT_REF", "GPP_DT_VUT_REF", NA,
  "RECO NT",  "carbon", "RECO_NT_VUT_REF", "NEE_VUT_REF_QC", NA,                     "RECO_NT_VUT_16", "RECO_NT_VUT_84", "RECO_NT_VUT_REF","RECO_DT_VUT_REF", NA,
  "RECO DT",  "carbon", "RECO_DT_VUT_REF", "NEE_VUT_REF_QC", NA,                     "RECO_DT_VUT_16", "RECO_DT_VUT_84", "RECO_NT_VUT_REF","RECO_DT_VUT_REF", NA,
  "LE",       "energy", "LE_F_MDS",        "LE_F_MDS_QC",    "LE_RANDUNC",           NA,               NA,               NA,               NA,               NA,
  "LE_CORR",  "energy", "LE_CORR",         "LE_F_MDS_QC",    NA,                     NA,               NA,               NA,               NA,               "LE_F_MDS",
  "H",        "energy", "H_F_MDS",         "H_F_MDS_QC",     "H_RANDUNC",            NA,               NA,               NA,               NA,               NA,
  "H_CORR",   "energy", "H_CORR",          "H_F_MDS_QC",     NA,                     NA,               NA,               NA,               NA,               "H_F_MDS")
chk("all_product_columns_exist",
    all(na.omit(unlist(products[, c("flux", "qc", "randunc", "p16", "p84", "nt", "dt", "uncorr")])) %in% names(ann)))

## Long table of annual terms, one row per product x site-year x term
terms_long <- bind_rows(lapply(seq_len(nrow(products)), function(i) {
  pr <- products[i, ]
  d <- ann |> filter(!is.na(.data[[pr$qc]]), .data[[pr$qc]] >= QC_MIN, !is.na(.data[[pr$flux]]))
  base <- tibble(product = pr$product, group = pr$group, site_id = d$site_id, year = d$year, igbp = d$igbp,
                 qc = d[[pr$qc]], flux = d[[pr$flux]])
  out <- list()
  if (!is.na(pr$randunc)) out$random <- base |> mutate(term = "random", value = d[[pr$randunc]], term_var = pr$randunc)
  if (!is.na(pr$p16)) out$ustar <- base |> mutate(term = "ustar", value = (d[[pr$p84]] - d[[pr$p16]]) / 2,
                                                  term_var = sprintf("(%s - %s)/2", pr$p84, pr$p16))
  if (!is.na(pr$nt)) out$partitioning <- base |> mutate(term = "partitioning", value = abs(d[[pr$nt]] - d[[pr$dt]]),
                                                        term_var = sprintf("abs(%s - %s)", pr$nt, pr$dt))
  if (!is.na(pr$uncorr)) out$closure <- base |> mutate(term = "closure", value = abs(d[[pr$flux]] - d[[pr$uncorr]]),
                                                       term_var = sprintf("abs(%s - %s)", pr$flux, pr$uncorr))
  bind_rows(out)
})) |> filter(!is.na(value))
chk("no_negative_terms", all(terms_long$value >= 0))

## =============================================================================
## Figure 1: VUT vs CUT
## =============================================================================
both <- ann |> filter(NEE_VUT_REF_QC >= QC_MIN, NEE_CUT_REF_QC >= QC_MIN, !is.na(NEE_VUT_REF), !is.na(NEE_CUT_REF)) |>
  mutate(diff = NEE_VUT_REF - NEE_CUT_REF, abs_diff = abs(diff))
s3 <- read_csv(STAGE3, show_col_types = FALSE)
chk("fig1_3960_site_years", nrow(both) == 3960L)
chk("fig1_same_site_years_as_stage3", nrow(anti_join(both, s3, by = c("site_id", "year"))) == 0)
f1 <- list(n = nrow(both), med_abs = median(both$abs_diff), med_signed = median(both$diff))
lab1 <- sprintf("n = %s site-years\nMedian absolute difference\n%.1f %s", fmt_n(f1$n), f1$med_abs, U_YR)
chk("fig1_label_n_vs_stage3", grepl(paste0("n = ", fmt_n(nrow(s3)), " "), lab1, fixed = TRUE))
chk("fig1_label_median_vs_stage3", grepl(sprintf("\n%.1f ", median(s3$abs_diff)), lab1, fixed = TRUE))
lims1 <- c(-2500, 2500)
chk("fig1_all_points_in_limits", all(abs(c(both$NEE_VUT_REF, both$NEE_CUT_REF)) <= 2500))
p1 <- ggplot(both, aes(NEE_CUT_REF, NEE_VUT_REF)) +
  geom_abline(slope = 1, intercept = 0, colour = "grey40", linewidth = nature_lwd(0.4), linetype = "22") +
  geom_hex(bins = 60) +
  annotate("text", x = 1900, y = 2150, label = "1:1 line", angle = 45, size = ann_size, family = NATURE_FONT,
           colour = "grey30", vjust = -0.3) +
  annotate("text", x = -2400, y = 2400, label = lab1, hjust = 0, vjust = 1, size = ann_size,
           family = NATURE_FONT, lineheight = 0.95) +
  scale_fill_viridis_c(trans = "log10", option = "mako", direction = -1, name = "Site-years",
                       breaks = c(1, 10, 100), labels = c("1", "10", "100")) +
  scale_x_continuous(labels = lab_num, breaks = seq(-2000, 2000, 1000)) +
  scale_y_continuous(labels = lab_num, breaks = seq(-2000, 2000, 1000)) +
  coord_equal(xlim = lims1, ylim = lims1, expand = FALSE) +
  labs(x = ax("Annual carbon exchange, threshold fixed across years", paste0("NEE_CUT_REF, ", U_YR)),
       y = ax("Annual carbon exchange, threshold set each year", paste0("NEE_VUT_REF, ", U_YR))) +
  paper_theme() +
  theme(legend.position = "inside", legend.position.inside = c(0.98, 0.03), legend.justification = c(1, 0),
        legend.key.width = grid::unit(4, "pt"), legend.key.height = grid::unit(7, "pt"),
        legend.title = element_text(size = 6), legend.text = element_text(size = 5),
        legend.background = element_rect(fill = "white", colour = NA))
W1 <- NATURE_WIDTH_SINGLE_MM; H1 <- 92
check_rendered("fig1", p1, W1, H1, c(lab1, "1:1 line"))
save_fig(p1, "fig06v3_vut_cut", W1, H1, c(
  "Annual NEE with the u* threshold set each year (NEE_VUT_REF) against the threshold fixed across years (NEE_CUT_REF).",
  sprintf("Site-years where both pass annual QC >= 0.5 (NEE_VUT_REF_QC and NEE_CUT_REF_QC): n = %s at %d sites. Hexagons shaded by site-years (log scale); linear axes; dashed 1:1 line.",
          fmt_n(f1$n), n_distinct(both$site_id)),
  sprintf("Median absolute difference abs(VUT - CUT) = %.2f %s; median signed difference VUT - CUT = %.2f %s.",
          f1$med_abs, U_YR, f1$med_signed, U_YR)))

## =============================================================================
## Figure 2: ratio r
## =============================================================================
rr <- both |> filter(!is.na(NEE_VUT_16), !is.na(NEE_VUT_84)) |>
  mutate(ustar_half = (NEE_VUT_84 - NEE_VUT_16) / 2, r = abs_diff / ustar_half)
chk("fig2_3956", nrow(rr) == 3956L)
f2 <- list(n = nrow(rr), below = mean(rr$r < 1), hn = 2 * pnorm(1) - 1, n_beyond = sum(rr$r > 4), max_r = max(rr$r))
## independent path: v2 tables
s2v <- read_csv(STAGE2, show_col_types = FALSE) |> filter(carbon_type == "VUT")
indep <- s3 |> inner_join(s2v |> select(site_id, year, ustar_term), by = c("site_id", "year")) |> filter(!is.na(ustar_term))
lab2_line <- sprintf("Left of this line: VUT and CUT\ndiffer by less than the u*\nuncertainty, %d%% of site-years", round(100 * f2$below))
lab2_ref  <- sprintf("Expected if differences\nwere random, %d%%", round(100 * f2$hn))
lab2_n    <- sprintf("n = %s site-years", fmt_n(f2$n))
chk("fig2_82pct_vs_v2_tables", round(100 * mean(indep$abs_diff / indep$ustar_term < 1)) == 82 && grepl("82%", lab2_line, fixed = TRUE))
chk("fig2_68pct", grepl("68%", lab2_ref, fixed = TRUE))
chk("fig2_n_vs_v2_tables", lab2_n == sprintf("n = %s site-years", fmt_n(nrow(indep))))
hn <- tibble(x = seq(0, 4.4, length.out = 400), y = 2 * pnorm(x) - 1)
p2 <- ggplot() +
  geom_vline(xintercept = 1, colour = "grey30", linewidth = nature_lwd(0.5), linetype = "22") +
  geom_line(data = hn, aes(x, y), colour = "grey55", linewidth = nature_lwd(0.8)) +
  stat_ecdf(data = rr, aes(r), geom = "step", colour = VUT_BLUE, linewidth = nature_lwd(1.0)) +
  annotate("point", x = 1, y = f2$below, colour = VUT_BLUE, size = 1.1) +
  annotate("point", x = 1, y = f2$hn, colour = "grey45", size = 1.1) +
  annotate("text", x = 1.1, y = 0.42, label = lab2_line, hjust = 0, vjust = 1, size = ann_size,
           family = NATURE_FONT, lineheight = 0.95) +
  annotate("segment", x = 1.08, xend = 0.82, y = 0.36, yend = 0.36, colour = "grey30",
           linewidth = nature_lwd(0.4), arrow = grid::arrow(length = grid::unit(2, "pt"), type = "closed")) +
  annotate("text", x = 1.1, y = f2$hn - 0.04, label = lab2_ref, hjust = 0, vjust = 1, size = ann_size,
           family = NATURE_FONT, colour = "grey35", lineheight = 0.95) +
  annotate("text", x = 3.95, y = 0.04, label = lab2_n, hjust = 1, vjust = 0, size = ann_size, family = NATURE_FONT) +
  scale_x_continuous(breaks = 0:4) +
  scale_y_continuous(breaks = c(0, 0.5, 1), labels = lab_num) +
  coord_cartesian(xlim = c(0, 4), ylim = c(0, 1)) +
  labs(x = ax("VUT–CUT difference relative to the u* uncertainty",
              "abs(NEE_VUT_REF − NEE_CUT_REF) / u* half-range"),
       y = ax("Share of site-years at or below x", "empirical cumulative fraction")) +
  paper_theme()
W2 <- NATURE_WIDTH_SINGLE_MM; H2 <- 80
check_rendered("fig2", p2, W2, H2, c(lab2_line, lab2_ref, lab2_n))
save_fig(p2, "fig06v3_ratio", W2, H2, c(
  "u* half-range = (NEE_VUT_84 - NEE_VUT_16)/2, the half-width of the 16th-84th percentile range of the u*-threshold ensemble.",
  sprintf("ECDF (blue) of r = abs(NEE_VUT_REF - NEE_CUT_REF) / ((NEE_VUT_84 - NEE_VUT_16)/2) for the %s site-years of fig06v3_vut_cut that have NEE_VUT_16/84 (4 do not: FI-Qvd 2019, JP-SMF 2012, US-Elm 2017, US-Jo1 2021).", fmt_n(f2$n)),
  sprintf("Grey: ECDF of abs(z) for a standard normal (half-normal), %.1f%% below 1. Dashed line at r = 1; %.2f%% of site-years have r < 1.", 100 * f2$hn, 100 * f2$below),
  sprintf("Linear x axis to r = 4; %d site-years (maximum r = %.1f) lie beyond it and are counted in the curve.", f2$n_beyond, f2$max_r)))

## =============================================================================
## Figure 3: uncertainty budget
## =============================================================================
budget <- terms_long |> group_by(group, product, term, term_var) |>
  summarise(n = n(), n_sites = n_distinct(site_id), median = median(value),
            q25 = quantile(value, 0.25), q75 = quantile(value, 0.75), .groups = "drop")
rel <- terms_long |> filter(flux != 0) |> mutate(rel = value / abs(flux)) |>
  group_by(group, product, term, term_var) |>
  summarise(n_rel = n(), rel_median = median(rel), rel_q25 = quantile(rel, 0.25), rel_q75 = quantile(rel, 0.75),
            .groups = "drop")
budget <- budget |> left_join(rel, by = c("group", "product", "term", "term_var"))
write_tab(budget, "fig06v3_budget", "Annual terms (native units) and term / abs(site-year flux).")
prod_levels <- products$product
bplot <- budget |> mutate(product = factor(product, levels = rev(prod_levels)),
                          term = factor(term, levels = names(TERM_COLOURS)))
GROUP_LABS <- c(carbon = paste0("Carbon (", U_YR, ")"), energy = paste0("Energy (", U_W, ", annual mean)"))
p3 <- ggplot(bplot, aes(y = product, x = median, colour = term)) +
  geom_errorbarh(aes(xmin = q25, xmax = q75), height = 0, linewidth = nature_lwd(0.8),
                 position = position_dodge(width = 0.6)) +
  geom_point(size = 1.3, position = position_dodge(width = 0.6)) +
  scale_colour_manual(values = TERM_COLOURS, labels = TERM_LABELS, limits = names(TERM_COLOURS), name = NULL) +
  scale_x_log10(labels = lab_num) +
  facet_wrap(~ group, scales = "free", labeller = as_labeller(GROUP_LABS)) +
  labs(x = ax("Uncertainty term, median and IQR (log scale)", "units in each panel title"),
       y = ax("Annual product", "FLUXNET variable")) +
  paper_theme() +
  theme(legend.position = "bottom", legend.text = element_text(size = 6), legend.key.width = grid::unit(10, "pt"),
        strip.text = element_text(size = 6.5, face = "bold"), panel.spacing = grid::unit(10, "pt")) +
  guides(colour = guide_legend(nrow = 2))
p3a <- ggplot(bplot |> filter(group == "carbon"), aes(y = product, x = median, colour = term)) +
  geom_errorbarh(aes(xmin = q25, xmax = q75), height = 0) + geom_point() + scale_x_log10()
## Check the plotted points equal the table
pb <- ggplot_build(p3a)$data[[2]]
chk("fig3_carbon_points_equal_table",
    isTRUE(all.equal(sort(pb$x), sort(log10(budget$median[budget$group == "carbon"])), tolerance = 1e-9)))
W3 <- NATURE_WIDTH_DOUBLE_MM; H3 <- 85
check_rendered("fig3", p3, W3, H3, character())
save_fig(p3, "fig06v3_budget", W3, H3, c(
  "Uncertainty budget of annual products, native annual units. Dot: median over site-years; bar: interquartile range. Log x axis (terms span about three orders of magnitude).",
  "Left: carbon, g C m-2 yr-1. Right: energy, W m-2 (annual mean flux; the native FLUXMET_YY unit for LE and H).",
  "Terms: random = *_RANDUNC (NEE VUT, NEE CUT, LE, H only; no GPP or RECO random-uncertainty variable exists); u* threshold = (X_84 - X_16)/2 (NEE, GPP, RECO); partitioning = abs(NT - DT) (same values in the GPP NT and GPP DT rows, and in the RECO NT and RECO DT rows); closure = abs(X_CORR - X_F_MDS) (LE_CORR, H_CORR). LE_CORR_25/75 and H_CORR_25/75 do not exist in the annual product and are not shown.",
  "QC: annual QC >= 0.5 of NEE_VUT_REF_QC (NEE VUT, GPP, RECO), NEE_CUT_REF_QC (NEE CUT), LE_F_MDS_QC (LE, LE_CORR), H_F_MDS_QC (H, H_CORR).",
  paste0("n per term: ", paste(sprintf("%s %s %s", budget$product, budget$term, fmt_n(budget$n)), collapse = "; "), ".")))

## =============================================================================
## Figure 4: selection curves
## =============================================================================
sel_spec <- tribble(
  ~product,  ~qc,              ~term,  ~unit,
  "NEE VUT", "NEE_VUT_REF_QC", "NEE_VUT_REF_JOINTUNC", U_YR,
  "NEE CUT", "NEE_CUT_REF_QC", "NEE_CUT_REF_JOINTUNC", U_YR,
  "GPP NT",  "NEE_VUT_REF_QC", "(GPP_NT_VUT_84 - GPP_NT_VUT_16)/2", U_YR,
  "GPP DT",  "NEE_VUT_REF_QC", "(GPP_DT_VUT_84 - GPP_DT_VUT_16)/2", U_YR,
  "RECO NT", "NEE_VUT_REF_QC", "(RECO_NT_VUT_84 - RECO_NT_VUT_16)/2", U_YR,
  "RECO DT", "NEE_VUT_REF_QC", "(RECO_DT_VUT_84 - RECO_DT_VUT_16)/2", U_YR,
  "LE",      "LE_F_MDS_QC",    "LE_RANDUNC", U_W,
  "H",       "H_F_MDS_QC",     "H_RANDUNC", U_W)
SEL_BREAKS <- c(-Inf, 0.5, 0.6, 0.7, 0.8, 0.9, Inf)
SEL_LABELS <- c("<0.5", "0.5–0.6", "0.6–0.7", "0.7–0.8", "0.8–0.9", "0.9–1.0")
eval_term <- function(df, expr) with(df, eval(parse(text = expr)))
sel_sy <- bind_rows(lapply(seq_len(nrow(sel_spec)), function(i) {
  s <- sel_spec[i, ]
  flux_col <- products$flux[products$product == s$product]
  d <- ann |> filter(!is.na(.data[[s$qc]]), !is.na(.data[[flux_col]]))
  tibble(product = s$product, site_id = d$site_id, year = d$year, qc = d[[s$qc]], value = eval_term(d, s$term))
})) |> filter(!is.na(value)) |>
  mutate(bin = cut(qc, SEL_BREAKS, labels = SEL_LABELS, right = FALSE))
chk("fig4_qc_max_le_1", all(sel_sy$qc <= 1))
sel <- sel_sy |> group_by(product, bin) |>
  summarise(n = n(), median = median(value), q25 = quantile(value, 0.25), q75 = quantile(value, 0.75), .groups = "drop") |>
  left_join(sel_spec |> select(product, term, unit), by = "product")
## independent recount of n per bin in DuckDB SQL
sql_n <- bind_rows(lapply(seq_len(nrow(sel_spec)), function(i) {
  s <- sel_spec[i, ]; flux_col <- products$flux[products$product == s$product]
  term_sql <- s$term
  dbGetQuery(con, sprintf("
    SELECT CASE WHEN %1$s < 0.5 THEN 1 WHEN %1$s < 0.6 THEN 2 WHEN %1$s < 0.7 THEN 3 WHEN %1$s < 0.8 THEN 4
                WHEN %1$s < 0.9 THEN 5 ELSE 6 END AS b, count(*) AS n, median(%2$s) AS med
    FROM annual WHERE dataset = 'FLUXMET' AND %1$s IS NOT NULL AND %3$s IS NOT NULL AND (%2$s) IS NOT NULL
    GROUP BY 1 ORDER BY 1", s$qc, term_sql, flux_col)) |> mutate(product = s$product, bin = SEL_LABELS[b])
}))
cmp <- sel |> mutate(bin = as.character(bin)) |> inner_join(sql_n, by = c("product", "bin"))
chk("fig4_bin_counts_match_sql", nrow(cmp) == nrow(sel) && all(cmp$n.x == cmp$n.y))
chk("fig4_bin_medians_match_sql", isTRUE(all.equal(cmp$median, cmp$med, tolerance = 1e-6)))
write_tab(sel, "fig06v3_selection_bins", "Main uncertainty term by annual QC bin; <0.5 is excluded in the paper.")

## Break judgement (rule fixed before looking at the plot): for the five bins >= 0.5, step
## ratio = median(lower-QC bin) / median(next higher-QC bin). "Fastest rise" = largest step ratio.
## A break is "clear" only if (1) the largest step's (ratio - 1) is at least twice the second
## largest, (2) the IQRs of the two bins on either side do not overlap, and (3) both bins have
## n >= 30.
steps <- sel |> filter(bin != "<0.5") |> arrange(product, desc(bin)) |> group_by(product) |>
  mutate(higher_bin = lag(as.character(bin)), higher_median = lag(median), higher_q25 = lag(q25), higher_q75 = lag(q75),
         higher_n = lag(n), step_ratio = median / higher_median) |>
  filter(!is.na(step_ratio)) |> ungroup() |> rename(lower_bin = bin)
breaks_judged <- steps |> group_by(product) |> arrange(desc(step_ratio), .by_group = TRUE) |>
  summarise(fastest_step = sprintf("%s -> %s", first(higher_bin), first(as.character(lower_bin))),
            largest_ratio = first(step_ratio), second_ratio = nth(step_ratio, 2),
            crit1_twice_second = (first(step_ratio) - 1) >= 2 * (nth(step_ratio, 2) - 1),
            crit2_iqr_separate = first(q25) > first(higher_q75) | first(q75) < first(higher_q25),
            crit3_n30 = first(n) >= 30 & first(higher_n) >= 30, .groups = "drop") |>
  mutate(largest_ratio_positive = largest_ratio > 1,
         clear_break = crit1_twice_second & crit2_iqr_separate & crit3_n30 & largest_ratio_positive)
write_tab(steps, "fig06v3_selection_steps", "Step ratios between adjacent QC bins (lower-QC median / higher-QC median).")
write_tab(breaks_judged, "fig06v3_selection_break_judgement", "Break rule: see report.")
print(as.data.frame(breaks_judged))

sel_plot <- sel |> mutate(x = match(as.character(bin), SEL_LABELS) + ifelse(bin == "<0.5", 0, 0.5),
                          excluded = bin == "<0.5",
                          product = factor(product, levels = sel_spec$product),
                          n_lab = fmt_n(n))
strip_lab <- setNames(sprintf("%s: %s\n(%s)", sel_spec$product,
                              gsub(" - ", " − ", sel_spec$term, fixed = TRUE), sel_spec$unit), sel_spec$product)
strip_lab <- gsub("(GPP|RECO)_(NT|DT)_VUT_84 − \\1_\\2_VUT_16", "\\1_\\2_VUT_84 − _16", strip_lab)
thr_x <- 2
first_panel <- tibble(product = factor(sel_spec$product[1], levels = sel_spec$product))
clear_products <- breaks_judged$product[breaks_judged$clear_break]
p4 <- ggplot(sel_plot, aes(x = x, y = median)) +
  geom_vline(xintercept = thr_x, colour = "grey30", linewidth = nature_lwd(0.5), linetype = "22") +
  geom_linerange(aes(ymin = q25, ymax = q75, colour = excluded), linewidth = nature_lwd(0.8)) +
  geom_line(data = ~ filter(.x, !excluded), colour = VUT_BLUE, linewidth = nature_lwd(0.6)) +
  geom_point(aes(colour = excluded), size = 1.1) +
  geom_text(aes(y = -Inf, label = n_lab), vjust = -0.5, size = SMALL_SIZE, family = NATURE_FONT, colour = "grey25") +
  geom_text(data = first_panel, aes(x = thr_x + 0.18, y = Inf), label = "threshold used\nin this paper",
            inherit.aes = FALSE, hjust = 0, vjust = 1.3, size = SMALL_SIZE, family = NATURE_FONT, lineheight = 0.9) +
  geom_text(data = first_panel, aes(x = 1, y = Inf), label = "excluded\nin this\npaper", inherit.aes = FALSE,
            hjust = 0.5, vjust = 1.3, size = SMALL_SIZE, family = NATURE_FONT, colour = "grey45", lineheight = 0.9) +
  scale_colour_manual(values = c(`FALSE` = VUT_BLUE, `TRUE` = "grey60"), guide = "none") +
  scale_x_continuous(breaks = c(1, 2.5:6.5), labels = SEL_LABELS, limits = c(0.2, 7)) +
  scale_y_continuous(labels = lab_num, expand = expansion(mult = c(0.22, 0.30))) +
  facet_wrap(~ product, ncol = 4, scales = "free_y", labeller = as_labeller(strip_lab)) +
  labs(x = ax("Share of the year measured or well gap-filled", "annual QC flag of the product, binned"),
       y = ax("Main uncertainty term, median and IQR", "variable and units in each panel title")) +
  paper_theme() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1, size = 5), strip.text = element_text(size = 5.5, face = "bold"),
        panel.spacing = grid::unit(4, "pt"), axis.ticks.length = grid::unit(2, "pt"))
W4 <- NATURE_WIDTH_DOUBLE_MM; H4 <- 120
checked4 <- c(sel_plot$n_lab, strip_lab)
chk("fig4_n_labels_match_sql", setequal(sel_plot$n_lab, fmt_n(sql_n$n)))
check_rendered("fig4", p4, W4, H4, checked4)
save_fig(p4, "fig06v3_selection", W4, H4, c(
  "Selection curves: the main annual uncertainty term of each product by its annual QC flag. Points: median; vertical bars: interquartile range; numbers: site-years per bin.",
  "Main term: NEE VUT/CUT NEE_*_REF_JOINTUNC; GPP and RECO (VUT) u* half-range (X_84 - X_16)/2; LE and H *_RANDUNC. Units in panel titles (g C m-2 yr-1; W m-2 annual mean).",
  "QC flag: NEE_VUT_REF_QC (NEE VUT, GPP, RECO), NEE_CUT_REF_QC (NEE CUT), LE_F_MDS_QC, H_F_MDS_QC. Bins left-closed (e.g. 0.5-0.6 = [0.5, 0.6)); the last bin is [0.9, 1.0].",
  "Grey: site-years with QC < 0.5, excluded in this paper. Dashed line: QC = 0.5, the threshold used in this paper. Each panel has its own y scale.",
  if (length(clear_products)) paste0("A break meeting the report's rule was found for: ", paste(clear_products, collapse = ", "), ".")
  else "No product met the report's rule for a clear break, so none is marked."),
  notes = "Break rule documented in the report and tables/fig06v3_selection_break_judgement.csv.")

## =============================================================================
## Figure 5: partitioning
## =============================================================================
part_pair <- function(nt, dt) {
  ann |> filter(NEE_VUT_REF_QC >= QC_MIN, !is.na(.data[[nt]]), !is.na(.data[[dt]])) |>
    transmute(site_id, year, igbp, nt = .data[[nt]], dt = .data[[dt]], abs_diff = abs(nt - dt))
}
gpp <- part_pair("GPP_NT_VUT_REF", "GPP_DT_VUT_REF"); reco <- part_pair("RECO_NT_VUT_REF", "RECO_DT_VUT_REF")
f5 <- list(n_gpp = nrow(gpp), n_reco = nrow(reco), med_gpp = median(gpp$abs_diff), med_reco = median(reco$abs_diff))
sql5 <- dbGetQuery(con, "
  SELECT count(*) FILTER (WHERE GPP_NT_VUT_REF IS NOT NULL AND GPP_DT_VUT_REF IS NOT NULL) AS n_gpp,
         median(abs(GPP_NT_VUT_REF - GPP_DT_VUT_REF)) AS med_gpp,
         count(*) FILTER (WHERE RECO_NT_VUT_REF IS NOT NULL AND RECO_DT_VUT_REF IS NOT NULL) AS n_reco,
         median(abs(RECO_NT_VUT_REF - RECO_DT_VUT_REF)) AS med_reco
  FROM annual WHERE dataset = 'FLUXMET' AND NEE_VUT_REF_QC >= 0.5")
lab5g <- sprintf("n = %s site-years\nMedian absolute difference\n%.0f %s", fmt_n(f5$n_gpp), f5$med_gpp, U_YR)
lab5r <- sprintf("n = %s site-years\nMedian absolute difference\n%.0f %s", fmt_n(f5$n_reco), f5$med_reco, U_YR)
chk("fig5_gpp_label_vs_sql", lab5g == sprintf("n = %s site-years\nMedian absolute difference\n%.0f %s", fmt_n(sql5$n_gpp), sql5$med_gpp, U_YR))
chk("fig5_reco_label_vs_sql", lab5r == sprintf("n = %s site-years\nMedian absolute difference\n%.0f %s", fmt_n(sql5$n_reco), sql5$med_reco, U_YR))
hexpanel <- function(d, lab, var, plain) {
  lim <- c(min(-250, floor(min(c(d$nt, d$dt)) / 500) * 500), ceiling(max(c(d$nt, d$dt)) / 500) * 500)
  ggplot(d, aes(dt, nt)) +
    geom_abline(slope = 1, intercept = 0, colour = "grey40", linewidth = nature_lwd(0.4), linetype = "22") +
    geom_hex(bins = 50) +
    annotate("text", x = lim[2] - 0.12 * diff(lim), y = lim[2] - 0.08 * diff(lim), label = "1:1 line", angle = 45,
             size = ann_size, family = NATURE_FONT, colour = "grey30", vjust = -0.3) +
    annotate("text", x = lim[1] + 0.03 * diff(lim), y = lim[2] - 0.03 * diff(lim), label = lab, hjust = 0, vjust = 1,
             size = ann_size, family = NATURE_FONT, lineheight = 0.95) +
    scale_fill_viridis_c(trans = "log10", option = "mako", direction = -1, name = "Site-years",
                         breaks = c(1, 10, 100), labels = c("1", "10", "100"), limits = c(1, HEX5_MAX)) +
    scale_x_continuous(labels = lab_num) + scale_y_continuous(labels = lab_num) +
    coord_equal(xlim = lim, ylim = lim, expand = FALSE) +
    labs(x = ax(paste0(plain, ", daytime method"), paste0(var, "_DT_VUT_REF, ", U_YR)),
         y = ax(paste0(plain, ", nighttime method"), paste0(var, "_NT_VUT_REF, ", U_YR))) +
    paper_theme()
}
HEX5_MAX <- 100
p5a <- hexpanel(gpp, lab5g, "GPP", "Annual photosynthesis")
p5b <- hexpanel(reco, lab5r, "RECO", "Annual respiration")
negs <- bind_rows(gpp |> transmute(igbp, method = "NT", neg = nt < 0), gpp |> transmute(igbp, method = "DT", neg = dt < 0)) |>
  group_by(igbp, method) |> summarise(n = n(), n_neg = sum(neg), share_neg = mean(neg), .groups = "drop")
write_tab(negs, "fig06v3_negative_gpp_by_igbp", "Site-years with negative annual GPP (VUT_REF), by IGBP and method; same set as fig. 5a.")
negs_plot <- negs |> mutate(igbp = factor(igbp, levels = rev(sort(unique(igbp)))), method = factor(method, levels = c("NT", "DT")))
p5c <- ggplot(negs_plot, aes(y = igbp, x = share_neg, fill = method)) +
  geom_col(position = position_dodge(width = 0.75), width = 0.7) +
  scale_fill_manual(values = c(NT = "#1B9E77", DT = "#D95F02"), name = NULL) +
  scale_x_continuous(labels = function(x) paste0(lab_num(100 * x), "%"), expand = expansion(mult = c(0, 0.08)),
                     breaks = scales::breaks_pretty(3)) +
  labs(x = ax("Share of site-years with GPP < 0", "GPP_NT/DT_VUT_REF < 0"),
       y = ax("Vegetation type", "IGBP class")) +
  paper_theme() +
  theme(legend.position = "inside", legend.position.inside = c(0.97, 0.03), legend.justification = c(1, 0),
        legend.key.size = grid::unit(6, "pt"), legend.text = element_text(size = 6))
p5 <- (p5a | p5b | p5c) + plot_layout(widths = c(1, 1, 0.7), guides = "keep") + plot_annotation(tag_levels = "a") &
  theme(plot.tag = element_text(face = "bold", size = 8, family = NATURE_FONT))
p5[[1]] <- p5[[1]] + theme(legend.position = "inside", legend.position.inside = c(0.98, 0.03), legend.justification = c(1, 0),
                           legend.key.width = grid::unit(4, "pt"), legend.key.height = grid::unit(6, "pt"),
                           legend.title = element_text(size = 6), legend.text = element_text(size = 5))
p5[[2]] <- p5[[2]] + theme(legend.position = "none")
hexmax <- max(ggplot_build(p5a)$data[[2]]$count, ggplot_build(p5b)$data[[2]]$count)
msg("fig5 largest hexagon count: ", hexmax)
chk("fig5_hex_counts_within_shared_scale", hexmax <= HEX5_MAX)
W5 <- NATURE_WIDTH_DOUBLE_MM; H5 <- 78
check_rendered("fig5", p5, W5, H5, c(lab5g, lab5r, "1:1 line"))
save_fig(p5, "fig06v3_partitioning", W5, H5, c(
  "Flux partitioning, annual, VUT_REF. (a) GPP nighttime method (NT) against daytime method (DT); (b) the same for RECO. Hexagons shaded by site-years (log scale; one scale for a and b, key in a), linear axes, dashed 1:1 line. QC: NEE_VUT_REF_QC >= 0.5 (the NEE product the partitioned fluxes derive from).",
  sprintf("(a) n = %s site-years, median abs(GPP_NT - GPP_DT) = %.1f %s. (b) n = %s, median abs(RECO_NT - RECO_DT) = %.1f %s.",
          fmt_n(f5$n_gpp), f5$med_gpp, U_YR, fmt_n(f5$n_reco), f5$med_reco, U_YR),
  sprintf("(c) Share of the site-years of (a) with negative annual GPP, by IGBP class and method. Negative site-years: NT %d, DT %d.",
          sum(gpp$nt < 0), sum(gpp$dt < 0))))

## =============================================================================
## Timescale and decision table (annual, monthly, daily)
## =============================================================================
RES <- tibble(time_step = c("daily", "monthly", "annual"), table = c("daily", "monthly", "annual"),
              year_sql = c("year(TIMESTAMP)", "year(TIMESTAMP)", "TIMESTAMP"),
              carbon_unit = c(U_D, U_D, U_YR))
dec_spec <- tribble(
  ~product, ~flux, ~qc, ~unc_var, ~unc_sql,
  "NEE VUT", "NEE_VUT_REF", "NEE_VUT_REF_QC", "NEE_VUT_REF_JOINTUNC", "NEE_VUT_REF_JOINTUNC",
  "NEE CUT", "NEE_CUT_REF", "NEE_CUT_REF_QC", "NEE_CUT_REF_JOINTUNC", "NEE_CUT_REF_JOINTUNC",
  "GPP NT", "GPP_NT_VUT_REF", "NEE_VUT_REF_QC", "(GPP_NT_VUT_84 - GPP_NT_VUT_16)/2", "(GPP_NT_VUT_84 - GPP_NT_VUT_16)/2",
  "GPP DT", "GPP_DT_VUT_REF", "NEE_VUT_REF_QC", "(GPP_DT_VUT_84 - GPP_DT_VUT_16)/2", "(GPP_DT_VUT_84 - GPP_DT_VUT_16)/2",
  "RECO NT", "RECO_NT_VUT_REF", "NEE_VUT_REF_QC", "(RECO_NT_VUT_84 - RECO_NT_VUT_16)/2", "(RECO_NT_VUT_84 - RECO_NT_VUT_16)/2",
  "RECO DT", "RECO_DT_VUT_REF", "NEE_VUT_REF_QC", "(RECO_DT_VUT_84 - RECO_DT_VUT_16)/2", "(RECO_DT_VUT_84 - RECO_DT_VUT_16)/2",
  "LE", "LE_F_MDS", "LE_F_MDS_QC", "LE_RANDUNC", "LE_RANDUNC",
  "LE_CORR", "LE_CORR", "LE_F_MDS_QC", "abs(LE_CORR - LE_F_MDS)", "abs(LE_CORR - LE_F_MDS)",
  "H", "H_F_MDS", "H_F_MDS_QC", "H_RANDUNC", "H_RANDUNC",
  "H_CORR", "H_CORR", "H_F_MDS_QC", "abs(H_CORR - H_F_MDS)", "abs(H_CORR - H_F_MDS)",
  ## extra rows used by the timescale figure only
  "NEE VUT (random)", "NEE_VUT_REF", "NEE_VUT_REF_QC", "NEE_VUT_REF_RANDUNC", "NEE_VUT_REF_RANDUNC")
## One SQL per product x resolution. Records: QC >= 0.5 and flux non-missing.
## rel_record = unc / abs(flux) per record (records with flux != 0).
## rel_site_mean = unc / m_s, where m_s = mean abs(flux) over all of site s's records at that
##   time step that pass QC and have both flux and unc; median over all those records.
dec_query <- function(sp, res) {
  sql <- sprintf("
    WITH f AS (
      SELECT site_id, %5$s AS yr, %2$s AS flux, %3$s AS qc, (%4$s) AS unc
      FROM %1$s WHERE dataset = 'FLUXMET' AND %3$s >= 0.5 AND %2$s IS NOT NULL),
    u AS (SELECT * FROM f WHERE unc IS NOT NULL),
    m AS (SELECT site_id, avg(abs(flux)) AS m_abs FROM u GROUP BY 1)
    SELECT
      (SELECT count(DISTINCT site_id) FROM f) AS n_sites,
      (SELECT count(*) FROM (SELECT DISTINCT site_id, yr FROM f)) AS n_site_years,
      (SELECT count(*) FROM f) AS n_records,
      (SELECT median(qc) FROM f) AS median_qc,
      (SELECT count(*) FROM u) AS n_records_with_unc,
      (SELECT median(unc) FROM u) AS median_unc,
      (SELECT median(unc / abs(flux)) FROM u WHERE flux <> 0) AS median_rel_unc_record,
      (SELECT median(u.unc / m.m_abs) FROM u JOIN m USING (site_id) WHERE m.m_abs > 0) AS median_rel_unc_site_mean",
    res$table, sp$flux, sp$qc, sp$unc_sql, res$year_sql)
  dbGetQuery(con, sql)
}
dec <- bind_rows(lapply(seq_len(nrow(dec_spec)), function(i) bind_rows(lapply(seq_len(nrow(RES)), function(j) {
  sp <- dec_spec[i, ]; rs <- RES[j, ]
  q <- dec_query(sp, rs)
  unit <- if (sp$product %in% c("LE", "LE_CORR", "H", "H_CORR")) U_W else rs$carbon_unit
  tibble(product = sp$product, time_step = rs$time_step, flux_variable = sp$flux, qc_variable = sp$qc,
         uncertainty_variable = sp$unc_var, units = unit) |> bind_cols(q)
}))))
## annual rows agree with the R-side long table
a_chk <- terms_long |> filter(product == "NEE VUT", term == "random")
chk("decision_annual_nee_random_median_matches_R",
    isTRUE(all.equal(dec$median_unc[dec$product == "NEE VUT (random)" & dec$time_step == "annual"], median(a_chk$value))))
dec_main <- dec |> filter(product != "NEE VUT (random)")
write_csv(dec_main, file.path(TAB_DIR, "fig06v3_decision_table.csv"))
write_output_metadata(file.path(TAB_DIR, "fig06v3_decision_table.csv"), input_sources = INPUTS,
                      notes = paste("One row per product and time step. Records pass QC >= 0.5 at that time step and have the flux.",
                                    "n_site_years = distinct site x calendar year among those records.",
                                    "median_rel_unc_record = median of unc/abs(flux) per record (flux != 0).",
                                    "median_rel_unc_site_mean = median over records of unc / (site mean abs(flux) at that time step).",
                                    "Units: carbon daily and monthly g C m-2 d-1, annual g C m-2 yr-1; LE, H W m-2 (period mean)."))
print(as.data.frame(dec), digits = 4)

## Figure 6: timescale
ts_spec <- tribble(~line, ~product, ~var,
  "NEE random", "NEE VUT (random)", "NEE_VUT_REF_RANDUNC",
  "NEE joint", "NEE VUT", "NEE_VUT_REF_JOINTUNC",
  "LE random", "LE", "LE_RANDUNC",
  "H random", "H", "H_RANDUNC")
ts <- ts_spec |> inner_join(dec |> select(product, time_step, value = median_rel_unc_site_mean, n = n_records_with_unc),
                            by = "product") |>
  mutate(time_step = factor(time_step, levels = c("daily", "monthly", "annual")), x = as.integer(time_step))
write_tab(ts, "fig06v3_timescale", "median over records of unc / (site mean abs(flux) at that time step).")
ts_cols <- c(`NEE random` = "#6BAED6", `NEE joint` = "#08519C", `LE random` = "#1B9E77", `H random` = "#E6AB02")
ts_end <- ts |> filter(time_step == "annual")
p6 <- ggplot(ts, aes(x, value, colour = line)) +
  geom_line(linewidth = nature_lwd(0.9)) + geom_point(size = 1.2) +
  geom_text(data = ts_end, aes(label = line), hjust = 0, nudge_x = 0.1, size = ann_size, family = NATURE_FONT,
            show.legend = FALSE) +
  scale_colour_manual(values = ts_cols, guide = "none") +
  scale_x_continuous(breaks = 1:3, labels = c("Daily", "Monthly", "Annual"), expand = expansion(add = c(0.25, 1.0))) +
  scale_y_log10(labels = lab_num) +
  labs(x = ax("Time step", "FLUXMET DD, MM, YY"),
       y = ax("Uncertainty relative to the site's mean flux", "RANDUNC or JOINTUNC / site mean abs(flux), log")) +
  paper_theme()
W6 <- NATURE_WIDTH_SINGLE_MM; H6 <- 80
check_rendered("fig6", p6, W6, H6, character())
## direct labels may not overlap: >= 8 % of the log-y range apart
yr6 <- diff(log10(range(ts$value)))
gaps <- diff(sort(log10(ts_end$value)))
msg("fig6 annual label gaps (fraction of log range): ", paste(round(gaps / yr6, 3), collapse = ", "))
save_fig(p6, "fig06v3_timescale", W6, H6, c(
  "Median uncertainty relative to the site's mean absolute flux at each time step (daily, monthly, annual; FLUXMET DD, MM, YY).",
  "Ratio: for each site s and time step, records are those with QC >= 0.5 at that time step (NEE_VUT_REF_QC for NEE; LE_F_MDS_QC, H_F_MDS_QC) and with both the flux and its uncertainty. m_s = mean of abs(flux) over those records of site s. For each record, ratio = uncertainty / m_s; the line shows the median over all records of all sites. Uncertainty and flux are in the same units at each time step, so the ratio is unitless.",
  "Lines: NEE random = NEE_VUT_REF_RANDUNC; NEE joint = NEE_VUT_REF_JOINTUNC; LE random = LE_RANDUNC; H random = H_RANDUNC. Log y axis.",
  paste0("Values: ", paste(sprintf("%s %s %.4f (n = %s)", ts$line, ts$time_step, ts$value, fmt_n(ts$n)), collapse = "; "), ".")))

dbDisconnect(con, shutdown = TRUE)

## =============================================================================
## Contact sheet
## =============================================================================
stems <- c("fig06v3_vut_cut", "fig06v3_ratio", "fig06v3_budget", "fig06v3_selection", "fig06v3_partitioning", "fig06v3_timescale")
cs_path <- file.path(OUT_DIR, "contact_sheet_fig06_v3.png")
ragg::agg_png(cs_path, width = 360, height = 300, units = "mm", res = 200, background = "white")
grid::grid.newpage()
lay <- grid::grid.layout(3, 2)
grid::pushViewport(grid::viewport(layout = lay))
for (k in seq_along(stems)) {
  img <- png::readPNG(file.path(OUT_DIR, paste0(stems[k], ".png")))
  grid::pushViewport(grid::viewport(layout.pos.row = (k - 1) %/% 2 + 1, layout.pos.col = (k - 1) %% 2 + 1))
  grid::grid.text(stems[k], y = grid::unit(1, "npc") - grid::unit(3, "mm"), gp = grid::gpar(fontsize = 9, fontface = "bold", fontfamily = NATURE_FONT))
  ## fit inside the cell (180 x 100 mm; 95 % of width, 88 % of height) keeping the aspect ratio
  img_ar <- dim(img)[2] / dim(img)[1]
  if (img_ar * 0.88 * 100 <= 0.95 * 180) {
    grid::grid.raster(img, y = grid::unit(0.47, "npc"), height = grid::unit(0.88, "npc"), interpolate = TRUE)
  } else {
    grid::grid.raster(img, y = grid::unit(0.47, "npc"), width = grid::unit(0.95, "npc"), interpolate = TRUE)
  }
  grid::popViewport()
}
grid::popViewport(); grDevices::dev.off()
write_output_metadata(cs_path, input_sources = c(file.path(OUT_DIR, paste0(stems, ".png")), SCRIPT),
                      notes = "Contact sheet of the six Fig. 6 v3 candidate figures (thumbnails).")

## Remaining tables
write_tab(nd_bad |> distinct(), "fig06v3_night_day_qc_out_of_range_rows",
          "Annual rows with any *_NIGHT_QC or *_DAY_QC outside [0,1]. No v3 figure uses these fields, so none is excluded.")
membership <- tibble(
  set = c("fig1_vut_cut", "fig2_ratio", "fig5_gpp", "fig5_reco"),
  n_rows_with_v2_out_of_range_night_qc = c(
    nrow(semi_join(both, v2_bad, by = c("site_id", "year"))), nrow(semi_join(rr, v2_bad, by = c("site_id", "year"))),
    nrow(semi_join(gpp, v2_bad, by = c("site_id", "year"))), nrow(semi_join(reco, v2_bad, by = c("site_id", "year")))))
write_tab(membership, "fig06v3_v2_bad_rows_in_sets", "How many of the 58 v2 rows are in each figure set (kept: fields not used).")
print(membership)
write_tab(tibble(check = names(CHECKS), passed = unlist(CHECKS)), "fig06v3_checks")
writeLines(capture.output(sessionInfo()), "outputs/session_info.txt")
st <- tibble(stat = c("fig1_n", "fig1_med_abs", "fig1_med_signed", "fig2_n", "fig2_below1", "fig2_n_beyond4", "fig2_max_r",
                      "fig5_n_gpp", "fig5_med_gpp", "fig5_n_reco", "fig5_med_reco", "nd_bad_rows", "nd_bad_sites"),
             value = c(f1$n, f1$med_abs, f1$med_signed, f2$n, f2$below, f2$n_beyond, f2$max_r,
                       f5$n_gpp, f5$med_gpp, f5$n_reco, f5$med_reco, nrow(distinct(nd_bad)), n_distinct(nd_bad$site_id)))
write_tab(st, "fig06v3_summary_numbers")
print(as.data.frame(st)); print(as.data.frame(budget), digits = 4); print(as.data.frame(sel), digits = 4); print(negs |> filter(n_neg > 0))
msg("Done. ", length(CHECKS), " checks passed.")
