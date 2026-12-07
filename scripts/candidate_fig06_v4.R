## scripts/candidate_fig06_v4.R
##
## EXPLORATORY Fig. 6 ratio panel, round v4. Per logs/prompts/2026-12-07_fig06_v4_ratio_versions.md.
## Builds on scripts/candidate_fig06_v3.R (figure fig06v3_ratio). Does NOT modify v3, the paper's
## Fig. 6 or any paper figure. Writes only to review/figures/candidates/fig06_v4/.
##
## Inputs (read-only, no downloads):
##   DuckDB annual table (dataset = 'FLUXMET').
##   data/snapshots/fluxnet_shuttle_snapshot_20260920T102211.csv (recorded as the snapshot; site
##     list only, as in v3).
##
## Ratios per site-year (native annual units, g C m-2 yr-1, cancel):
##   NEE:        abs(NEE_VUT_REF - NEE_CUT_REF) / ((NEE_VUT_84 - NEE_VUT_16)/2)
##               QC: NEE_VUT_REF_QC >= 0.5 and NEE_CUT_REF_QC >= 0.5 (as v3).
##   X in {GPP, RECO}, P in {VUT, CUT}:
##               abs(X_DT_P_REF - X_NT_P_REF) / D, where
##               mean denominator (A-D): D = mean((X_NT_P_84 - X_NT_P_16)/2, (X_DT_P_84 - X_DT_P_16)/2)
##               max denominator  (E):   D = max of the same two half-ranges
##               QC: NEE_P_REF_QC >= 0.5 (the NEE product the partitioned fluxes derive from).
## x axis: linear, cut at the smallest value in ROUND_CUTS leaving <= 2% of site-years beyond it
## (r > cut) on every line drawn in that version.
##
## Run from the repo root: Rscript scripts/candidate_fig06_v4.R

if (file.exists(".env")) dotenv::load_dot_env()
source("R/pipeline_config.R")
check_pipeline_config()
source("R/utils.R")
source("R/nature_format.R")
suppressPackageStartupMessages({
  library(DBI); library(duckdb); library(dplyr); library(readr); library(tidyr)
  library(ggplot2); library(patchwork); library(fs)
})
msg <- function(...) message(format(Sys.time(), "[%Y-%m-%d %H:%M:%S]"), " ", ...)
msg("=== Fig. 6 v4 ratio versions ===")

SCRIPT   <- "scripts/candidate_fig06_v4.R"
SNAPSHOT <- "data/snapshots/fluxnet_shuttle_snapshot_20260920T102211.csv"
DB       <- file.path(FLUXNET_DATA_ROOT, "duckdb/fluxnet.duckdb")
OUT_DIR  <- "review/figures/candidates/fig06_v4"
TAB_DIR  <- file.path(OUT_DIR, "tables")
fs::dir_create(TAB_DIR)
QC_MIN <- 0.5
stopifnot(QC_THRESHOLD_YY == QC_MIN)
MAX_BEYOND <- 0.02
ROUND_CUTS <- c(2, 3, 4, 5, 6, 8, 10, 12, 15, 20, 25, 30, 40, 50, 60, 80, 100)
INPUTS <- c(SNAPSHOT, paste0(DB, " (annual; dataset = 'FLUXMET'; read-only)"), SCRIPT)

CHECKS <- list()
chk <- function(name, ok) {
  CHECKS[[name]] <<- isTRUE(ok)
  msg(if (isTRUE(ok)) "PASS " else "FAIL ", name)
  if (!isTRUE(ok)) stop("Check failed: ", name, call. = FALSE)
}
um <- function(x) gsub("-", "−", x, fixed = TRUE)
lab_num <- function(x) um(format(x, big.mark = ",", trim = TRUE, scientific = FALSE, drop0trailing = TRUE))
fmt_n <- function(x) format(x, big.mark = ",", trim = TRUE)
pct <- function(x) sprintf("%d%%", round(100 * x))
ANN_PT <- 6; ann_size <- ANN_PT / .pt
FLUX_COL <- c(NEE = "#2C7BB6", GPP = "#1B9E77", RECO = "#D95F02")
LINES <- tibble(
  line   = c("NEE", "GPP VUT", "GPP CUT", "RECO VUT", "RECO CUT"),
  flux   = c("NEE", "GPP", "GPP", "RECO", "RECO"),
  ptype  = c(NA, "VUT", "CUT", "VUT", "CUT"),
  key    = c("NEE (VUT vs CUT)", "GPP VUT (DT vs NT)", "GPP CUT (DT vs NT)", "RECO VUT (DT vs NT)", "RECO CUT (DT vs NT)"),
  colour = FLUX_COL[c("NEE", "GPP", "GPP", "RECO", "RECO")],
  lty    = c("solid", "solid", "22", "solid", "22"))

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
ax <- function(plain, tech) paste0(plain, "\n(", tech, ")")

## Same render-text walker as v3: every in-panel string with a digit must be a checked string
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
check_rendered <- function(stem, p, w_mm, h_mm, checked) {
  r <- rendered_text(p, w_mm, h_mm)
  num <- r[grepl("[0-9]", r)]
  unchecked <- setdiff(num, checked)
  missing <- setdiff(checked[grepl("[0-9]", checked)], num)
  msg(stem, ": rendered strings with digits: ", length(num), "; unchecked: ",
      if (length(unchecked)) paste(unchecked, collapse = " | ") else "none",
      "; checked but not found: ", if (length(missing)) paste(missing, collapse = " | ") else "none")
  chk(paste0(stem, "_every_rendered_number_checked"), length(unchecked) == 0)
  chk(paste0(stem, "_every_checked_number_rendered"), length(missing) == 0)
}
save_fig <- function(p, stem, w_mm, h_mm, legend_lines, notes = "") {
  png_path <- file.path(OUT_DIR, paste0(stem, ".png"))
  pdf_path <- file.path(OUT_DIR, paste0(stem, ".pdf"))
  ## Devices opened directly (not ggsave), as in v3: see v3 report on the 600 dpi layout issue.
  ragg::agg_png(png_path, width = w_mm, height = h_mm, units = "mm", res = 600, background = "white")
  print(p); grDevices::dev.off()
  grDevices::quartz(type = "pdf", file = pdf_path, width = w_mm / 25.4, height = h_mm / 25.4, bg = "white")
  print(p); grDevices::dev.off()
  writeLines(c(paste0("FIGURE LEGEND -- ", stem, ".png (EXPLORATORY CANDIDATE, Fig. 6 v4; not the paper's Fig. 6)"),
               strrep("=", 60), "", legend_lines, "",
               "Reference: a random draw would give about 68% below 1 (abs(z) < 1 for a standard normal; not drawn).",
               "SNAPSHOT: fluxnet_shuttle_snapshot_20260920T102211.csv. Annual FLUXMET; QC >= 0.5 as stated above.",
               sprintf("DIMENSIONS: %s x %s mm, 600 dpi PNG + Quartz PDF, Helvetica, white background.", w_mm, h_mm),
               paste0("SOURCE: ", SCRIPT, ".")),
             file.path(OUT_DIR, paste0(stem, ".legend.txt")))
  write_output_metadata(png_path, input_sources = INPUTS,
                        notes = paste("Exploratory Fig. 6 v4 ratio candidate; does not replace the paper's Fig. 6.", notes))
  msg("Saved ", png_path)
  png_path
}
write_tab <- function(df, name, note = "") {
  p <- file.path(TAB_DIR, paste0(name, ".csv"))
  write_csv(df, p)
  write_output_metadata(p, input_sources = INPUTS, notes = paste("Exploratory Fig. 6 v4 table.", note))
  p
}

## =============================================================================
## Data
## =============================================================================
con <- dbConnect(duckdb::duckdb(), DB, read_only = TRUE)
ann <- dbGetQuery(con, "SELECT * FROM annual WHERE dataset = 'FLUXMET'") |> mutate(year = as.integer(TIMESTAMP))
chk("annual_6336_rows", nrow(ann) == 6336L)

## ---- CUT / VUT partitioning availability -----------------------------------
avail <- expand_grid(flux = c("GPP", "RECO"), method = c("NT", "DT"), ptype = c("VUT", "CUT"),
                     stat = c("REF", "16", "84")) |>
  mutate(variable = sprintf("%s_%s_%s_%s", flux, method, ptype, stat), qc = sprintf("NEE_%s_REF_QC", ptype)) |>
  rowwise() |>
  mutate(exists = variable %in% names(ann),
         n_non_missing = if (exists) sum(!is.na(ann[[variable]])) else NA_integer_,
         n_site_years_pass_qc = if (exists) sum(!is.na(ann[[variable]]) & !is.na(ann[[qc]]) & ann[[qc]] >= QC_MIN) else NA_integer_,
         n_sites_pass_qc = if (exists) n_distinct(ann$site_id[!is.na(ann[[variable]]) & !is.na(ann[[qc]]) & ann[[qc]] >= QC_MIN]) else NA_integer_) |>
  ungroup() |> select(variable, qc, exists, n_non_missing, n_site_years_pass_qc, n_sites_pass_qc)
write_tab(avail, "fig06v4_partitioning_availability", "Annual FLUXMET; QC = NEE_<VUT|CUT>_REF_QC >= 0.5.")
print(as.data.frame(avail))
CUT_OK <- all(avail$exists[grepl("_CUT_", avail$variable)])
msg("CUT partitioning variables all present: ", CUT_OK)
if (!CUT_OK) LINES <- LINES |> filter(is.na(ptype) | ptype == "VUT")

## ---- Ratios -------------------------------------------------------------------
nee <- ann |> filter(!is.na(NEE_VUT_REF_QC), !is.na(NEE_CUT_REF_QC), NEE_VUT_REF_QC >= QC_MIN, NEE_CUT_REF_QC >= QC_MIN,
                     !is.na(NEE_VUT_REF), !is.na(NEE_CUT_REF), !is.na(NEE_VUT_16), !is.na(NEE_VUT_84)) |>
  transmute(site_id, year, num = abs(NEE_VUT_REF - NEE_CUT_REF), den = (NEE_VUT_84 - NEE_VUT_16) / 2)
chk("nee_3956_as_v3", nrow(nee) == 3956L)
part_ratio <- function(flux, ptype) {
  v <- function(m, s) sprintf("%s_%s_%s_%s", flux, m, ptype, s)
  qc <- sprintf("NEE_%s_REF_QC", ptype)
  d <- ann |> filter(!is.na(.data[[qc]]), .data[[qc]] >= QC_MIN)
  for (col in c(v("NT", "REF"), v("DT", "REF"), v("NT", "16"), v("NT", "84"), v("DT", "16"), v("DT", "84")))
    d <- d |> filter(!is.na(.data[[col]]))
  tibble(site_id = d$site_id, year = d$year,
         num = abs(d[[v("DT", "REF")]] - d[[v("NT", "REF")]]),
         half_nt = (d[[v("NT", "84")]] - d[[v("NT", "16")]]) / 2,
         half_dt = (d[[v("DT", "84")]] - d[[v("DT", "16")]]) / 2)
}
raw <- list(NEE = nee |> mutate(half_nt = NA_real_, half_dt = NA_real_, den_max = den) |> rename(den_mean = den))
for (i in which(!is.na(LINES$ptype))) {
  raw[[LINES$line[i]]] <- part_ratio(LINES$flux[i], LINES$ptype[i]) |>
    mutate(den_mean = (half_nt + half_dt) / 2, den_max = pmax(half_nt, half_dt))
}
ratios <- bind_rows(raw, .id = "line") |>
  mutate(r_mean = num / den_mean, r_max = num / den_max)
## Denominator diagnostics: zero or negative half-ranges
den_diag <- ratios |> group_by(line) |>
  summarise(n = n(), n_den_mean_le0 = sum(den_mean <= 0), n_den_max_le0 = sum(den_max <= 0),
            n_half_nt_lt0 = sum(half_nt < 0, na.rm = TRUE), n_half_dt_lt0 = sum(half_dt < 0, na.rm = TRUE),
            n_half_nt_eq0 = sum(half_nt == 0, na.rm = TRUE), n_half_dt_eq0 = sum(half_dt == 0, na.rm = TRUE),
            n_r_mean_nonfinite = sum(!is.finite(r_mean)), n_r_max_nonfinite = sum(!is.finite(r_max)),
            n_num_eq0 = sum(num == 0), .groups = "drop")
write_tab(den_diag, "fig06v4_denominator_diagnostics", "Counts of zero/negative half-ranges and non-finite ratios per line.")
print(as.data.frame(den_diag))
## Site-years whose denominator is <= 0 have no defined ratio: excluded from the line and reported.
excl <- bind_rows(
  ratios |> filter(den_mean <= 0) |> transmute(line, site_id, year, denominator = "mean", num, half_nt, half_dt, den = den_mean),
  ratios |> filter(den_max <= 0)  |> transmute(line, site_id, year, denominator = "max",  num, half_nt, half_dt, den = den_max))
write_tab(excl, "fig06v4_excluded_den_le0", "Site-years excluded from a line because the u* half-range denominator is <= 0.")
## Logged with log_exclusion() to a figure-local log (not outputs/exclusion_log.csv, which 04_qc.R owns);
## cleared at the start of each run.
EXCL_LOG <- file.path(TAB_DIR, "fig06v4_exclusion_log.csv")
if (file.exists(EXCL_LOG)) file.remove(EXCL_LOG)
for (k in seq_len(nrow(excl)))
  log_exclusion(excl$site_id[k], paste0("ratio_", excl$line[k], "_", excl$denominator[k]), as.character(excl$year[k]),
                "u* half-range denominator <= 0; ratio undefined", "denominator > 0", SCRIPT, log_path = EXCL_LOG)
if (!file.exists(EXCL_LOG)) write_csv(tibble(site_id = character(), variable = character(), timestamp = character(),
                                             reason = character(), threshold = character(), excluded_by = character()), EXCL_LOG)

long <- bind_rows(
  ratios |> filter(den_mean > 0) |> transmute(line, site_id, year, denominator = "mean", r = r_mean),
  ratios |> filter(den_max > 0)  |> transmute(line, site_id, year, denominator = "max",  r = r_max))
chk("all_ratios_finite_nonneg", all(is.finite(long$r) & long$r >= 0))
chk("nee_same_under_both_denominators",
    isTRUE(all.equal(long$r[long$line == "NEE" & long$denominator == "mean"], long$r[long$line == "NEE" & long$denominator == "max"])))

stats <- long |> group_by(line, denominator) |>
  summarise(n = n(), n_sites = n_distinct(site_id), share_below_1 = mean(r < 1), median_r = median(r),
            q90 = quantile(r, 0.9), q98 = quantile(r, 0.98), max_r = max(r), .groups = "drop") |>
  mutate(line = factor(line, levels = LINES$line)) |> arrange(denominator, line) |> mutate(line = as.character(line))
print(as.data.frame(stats), digits = 4)

## ---- Independent path: DuckDB SQL -------------------------------------------
sql_line <- function(line, flux, ptype, den) {
  if (line == "NEE") {
    from <- "FROM annual WHERE dataset = 'FLUXMET' AND NEE_VUT_REF_QC >= 0.5 AND NEE_CUT_REF_QC >= 0.5
             AND NEE_VUT_REF IS NOT NULL AND NEE_CUT_REF IS NOT NULL AND NEE_VUT_16 IS NOT NULL AND NEE_VUT_84 IS NOT NULL"
    rexpr <- "abs(NEE_VUT_REF - NEE_CUT_REF) / ((NEE_VUT_84 - NEE_VUT_16) / 2)"
    dexpr <- "((NEE_VUT_84 - NEE_VUT_16) / 2)"
  } else {
    v <- function(m, s) sprintf("%s_%s_%s_%s", flux, m, ptype, s)
    hn <- sprintf("((%s - %s) / 2)", v("NT", "84"), v("NT", "16")); hd <- sprintf("((%s - %s) / 2)", v("DT", "84"), v("DT", "16"))
    dexpr <- if (den == "mean") sprintf("((%s + %s) / 2)", hn, hd) else sprintf("greatest(%s, %s)", hn, hd)
    rexpr <- sprintf("abs(%s - %s) / %s", v("DT", "REF"), v("NT", "REF"), dexpr)
    from <- sprintf("FROM annual WHERE dataset = 'FLUXMET' AND NEE_%s_REF_QC >= 0.5 AND %s", ptype,
                    paste(sprintf("%s IS NOT NULL", c(v("NT", "REF"), v("DT", "REF"), v("NT", "16"), v("NT", "84"), v("DT", "16"), v("DT", "84"))),
                          collapse = " AND "))
  }
  dbGetQuery(con, sprintf("SELECT count(*) AS n, avg(CASE WHEN r < 1 THEN 1.0 ELSE 0.0 END) AS share_below_1,
                                  median(r) AS median_r, list(r) AS rs
                           FROM (SELECT %s AS r %s AND %s > 0)", rexpr, from, dexpr)) |>
    mutate(line = line, denominator = den)
}
sql_stats <- bind_rows(lapply(c("mean", "max"), function(den) bind_rows(lapply(seq_len(nrow(LINES)), function(i)
  sql_line(LINES$line[i], LINES$flux[i], LINES$ptype[i], den)))))
cmp <- stats |> inner_join(sql_stats |> select(-rs), by = c("line", "denominator"), suffix = c("", "_sql"))
chk("sql_same_lines", nrow(cmp) == nrow(stats) && nrow(cmp) == nrow(sql_stats))
chk("sql_n_match", all(cmp$n == cmp$n_sql))
chk("sql_share_below_1_match", isTRUE(all.equal(cmp$share_below_1, cmp$share_below_1_sql, tolerance = 1e-12)))
chk("sql_median_match", isTRUE(all.equal(cmp$median_r, cmp$median_r_sql, tolerance = 1e-9)))
sql_r <- function(line, den) unlist(sql_stats$rs[sql_stats$line == line & sql_stats$denominator == den])
## NEE reproduces v3's figure (82% below 1)
chk("nee_share_matches_v3_82pct", pct(stats$share_below_1[stats$line == "NEE" & stats$denominator == "mean"]) == "82%")

## =============================================================================
## Axis cuts
## =============================================================================
choose_cut <- function(lines, den) {
  sh <- function(cut) max(sapply(lines, function(l) mean(long$r[long$line == l & long$denominator == den] > cut)))
  ok <- ROUND_CUTS[vapply(ROUND_CUTS, function(c) sh(c) <= MAX_BEYOND, logical(1))]
  if (!length(ok)) stop("No round cut leaves <= 2% beyond for lines: ", paste(lines, collapse = ", "))
  min(ok)
}
## Beyond-cut counts: from R and, independently, from the SQL-returned ratio vectors
beyond <- function(lines, den, cut) {
  k <- cut   # scalar; computed outside tibble() so the `cut` column cannot shadow it
  n_all <- vapply(lines, function(l) sum(long$line == l & long$denominator == den), integer(1))
  n_b   <- vapply(lines, function(l) sum(long$r[long$line == l & long$denominator == den] > k), integer(1))
  n_bs  <- vapply(lines, function(l) sum(sql_r(l, den) > k), integer(1))
  tibble(line = lines, denominator = den, cut = k, n = n_all, n_beyond = n_b, n_beyond_sql = n_bs) |>
  mutate(share_beyond = n_beyond / n)
}

VERSIONS <- list(
  A = list(lines = LINES$line, den = "mean"),
  B = list(lines = LINES$line, den = "mean"),
  C = list(lines = intersect(c("NEE", "GPP VUT", "GPP CUT"), LINES$line), den = "mean"),
  D = list(lines = intersect(c("NEE", "RECO VUT", "RECO CUT"), LINES$line), den = "mean"),
  E = list(lines = LINES$line, den = "max"))
options(warn = 1)
for (v in names(VERSIONS)) VERSIONS[[v]]$cut <- choose_cut(VERSIONS[[v]]$lines, VERSIONS[[v]]$den)
cuts <- bind_rows(lapply(names(VERSIONS), function(v) beyond(VERSIONS[[v]]$lines, VERSIONS[[v]]$den, VERSIONS[[v]]$cut) |>
                           mutate(version = v, .before = 1)))
chk("beyond_counts_match_sql", all(cuts$n_beyond == cuts$n_beyond_sql))
chk("beyond_share_le_2pct", all(cuts$share_beyond <= MAX_BEYOND))
## the next smaller round value would leave > 2% on at least one line (cut is the smallest)
for (v in names(VERSIONS)) {
  prev <- rev(ROUND_CUTS[ROUND_CUTS < VERSIONS[[v]]$cut])[1]
  if (!is.na(prev)) chk(paste0("version_", v, "_cut_is_smallest"),
                        any(beyond(VERSIONS[[v]]$lines, VERSIONS[[v]]$den, prev)$share_beyond > MAX_BEYOND))
}
print(as.data.frame(cuts))
write_tab(stats, "fig06v4_line_stats", "Per line and denominator: n, share r < 1, median r, quantiles. NEE identical under both.")
write_tab(cuts, "fig06v4_axis_cuts", "Per version: x-axis cut (smallest round value with <= 2% beyond on every line) and r > cut counts.")

## =============================================================================
## Plot builder
## =============================================================================
## Labels for shares below 1: left of the r = 1 line at each line's ECDF value, spread to avoid overlap
## Labels sit just right of r = 1, top of text at the line's share (minus a small offset), pushed
## downward to avoid overlap. Each ECDF lies at or above its share for r > 1, so text below the
## share does not cross its own line.
spread_down <- function(y, gap) {
  o <- order(y, decreasing = TRUE); ys <- y[o] - 0.015
  for (k in seq_along(ys)[-1]) ys[k] <- min(ys[k], ys[k - 1] - gap)
  out <- y; out[o] <- ys; out
}
ratio_panel <- function(lines, den, cut, ref_line = NULL, xlab_tech) {
  d <- long |> filter(line %in% lines, denominator == den) |> mutate(line = factor(line, levels = LINES$line))
  L <- LINES |> filter(line %in% lines)
  st <- stats |> filter(line %in% lines, denominator == den) |> mutate(line = factor(line, levels = LINES$line)) |> arrange(line)
  bc <- cuts_for(lines, den, cut)
  share_lab <- tibble(line = st$line, y_pt = st$share_below_1,
                      y = spread_down(st$share_below_1, 0.065),
                      label = sprintf("%s %s", as.character(st$line), pct(st$share_below_1)))
  beyond_lab <- bc |> mutate(line = factor(line, levels = LINES$line)) |> arrange(line) |>
    mutate(y = 0.04 + 0.075 * (rev(seq_len(n())) - 1),
           label = sprintf("%s > %s: %s", as.character(line), lab_num(cut), fmt_n(n_beyond)))
  lw <- setNames(ifelse(L$line %in% ref_line, nature_lwd(0.5), nature_lwd(1.0)), L$line)
  p <- ggplot(d, aes(r, colour = line, linetype = line, linewidth = line)) +
    geom_vline(xintercept = 1, colour = "grey30", linewidth = nature_lwd(0.5), linetype = "22") +
    annotate("text", x = 1, y = 0.52, label = "r = 1", angle = 90, hjust = 0.5, vjust = 1.5, size = ann_size,
             family = NATURE_FONT, colour = "grey30") +
    stat_ecdf(geom = "step", pad = FALSE) +
    geom_point(data = share_lab, aes(x = 1, y = y_pt, colour = line), inherit.aes = FALSE, size = 0.9,
               show.legend = FALSE) +
    geom_text(data = share_lab, aes(x = 1 + 0.02 * cut, y = y, label = label, colour = line), inherit.aes = FALSE,
              hjust = 0, vjust = 1, size = ann_size, family = NATURE_FONT, show.legend = FALSE) +
    geom_text(data = beyond_lab, aes(x = cut * 0.985, y = y, label = label, colour = line), inherit.aes = FALSE,
              hjust = 1, vjust = 0, size = ann_size, family = NATURE_FONT, show.legend = FALSE) +
    scale_colour_manual(values = setNames(L$colour, L$line), labels = setNames(L$key, L$line), name = NULL, drop = TRUE) +
    scale_linetype_manual(values = setNames(L$lty, L$line), labels = setNames(L$key, L$line), name = NULL) +
    scale_linewidth_manual(values = lw, labels = setNames(L$key, L$line), name = NULL) +
    scale_x_continuous(breaks = pretty_breaks_cut(cut), labels = lab_num, expand = c(0, 0)) +
    scale_y_continuous(breaks = c(0, 0.5, 1), labels = lab_num) +
    coord_cartesian(xlim = c(0, cut), ylim = c(0, 1)) +
    labs(x = ax("Difference relative to the u* uncertainty", xlab_tech),
         y = ax("Share of site-years at or below x", "empirical cumulative fraction")) +
    paper_theme() +
    theme(legend.position = "bottom", legend.key.width = grid::unit(14, "pt"), legend.text = element_text(size = 6),
          legend.margin = margin(0, 0, 0, 0), legend.key.height = grid::unit(7, "pt"),
          legend.key.spacing.y = grid::unit(0, "pt")) +
    guides(colour = guide_legend(ncol = 2, byrow = FALSE), linetype = guide_legend(ncol = 2, byrow = FALSE),
           linewidth = guide_legend(ncol = 2, byrow = FALSE))
  list(p = p, checked = c("r = 1", share_lab$label, beyond_lab$label), share_lab = share_lab, beyond_lab = beyond_lab)
}
cuts_for <- function(lines, den, cut) cuts |> filter(line %in% lines, denominator == den, cut == !!cut) |> distinct(line, .keep_all = TRUE)
pretty_breaks_cut <- function(cut) {
  step <- if (cut <= 5) 1 else if (cut <= 10) 2 else if (cut <= 25) 5 else 10
  seq(0, cut, by = step)
}
## Check that each printed label equals one built from the independent SQL numbers
check_labels <- function(stem, built, den, cut) {
  sql_share <- sql_stats |> filter(denominator == den, line %in% built$share_lab$line)
  exp_share <- sprintf("%s %s", sql_share$line, pct(sql_share$share_below_1))
  chk(paste0(stem, "_share_labels_match_sql"), setequal(built$share_lab$label, exp_share))
  exp_beyond <- vapply(as.character(built$beyond_lab$line),
                       function(l) sprintf("%s > %s: %s", l, lab_num(cut), fmt_n(sum(sql_r(l, den) > cut))), character(1))
  chk(paste0(stem, "_beyond_labels_match_sql"), setequal(built$beyond_lab$label, exp_beyond))
}

XT_ALL  <- "r = abs(VUT − CUT) or abs(DT − NT) / u* half-range"
XT_PART <- "r = abs(DT − NT) / mean of NT and DT u* half-ranges"
XT_PART_MAX <- "r = abs(VUT − CUT) or abs(DT − NT) / larger u* half-range"
XT_NEE  <- "r = abs(NEE_VUT_REF − NEE_CUT_REF) / u* half-range"

line_text <- function(lines, den) {
  st <- stats |> filter(line %in% lines, denominator == den)
  paste0(sprintf("%s: n = %s site-years at %d sites, r < 1 for %.2f%%, median r = %.2f",
                 st$line, fmt_n(st$n), st$n_sites, 100 * st$share_below_1, st$median_r), collapse = "; ")
}
cut_text <- function(v) {
  b <- cuts |> filter(version == v)
  sprintf("Linear x axis cut at r = %s, the smallest of %s leaving at most 2%% of site-years beyond it on every line drawn. Beyond the cut (counted in the curves, shown at the right edge): %s.",
          lab_num(VERSIONS[[v]]$cut), paste(ROUND_CUTS, collapse = ", "),
          paste(sprintf("%s %s (%.2f%%)", b$line, fmt_n(b$n_beyond), 100 * b$share_beyond), collapse = "; "))
}
DEF_NEE <- "NEE: r = abs(NEE_VUT_REF - NEE_CUT_REF) / ((NEE_VUT_84 - NEE_VUT_16)/2); QC NEE_VUT_REF_QC >= 0.5 and NEE_CUT_REF_QC >= 0.5."
DEF_PART_MEAN <- "GPP and RECO, P = VUT or CUT: r = abs(X_DT_P_REF - X_NT_P_REF) / mean((X_NT_P_84 - X_NT_P_16)/2, (X_DT_P_84 - X_DT_P_16)/2); QC NEE_P_REF_QC >= 0.5."
DEF_PART_MAX  <- "GPP and RECO, P = VUT or CUT: r = abs(X_DT_P_REF - X_NT_P_REF) / max((X_NT_P_84 - X_NT_P_16)/2, (X_DT_P_84 - X_DT_P_16)/2) (larger of the two half-ranges); QC NEE_P_REF_QC >= 0.5."
DEF_PLOT <- "Lines: empirical cumulative distribution of r. Dashed vertical line at r = 1; next to it, the share of site-years with r < 1 for each line (dot: where each line crosses r = 1). Colour: flux (NEE blue, GPP green, RECO orange); VUT solid, CUT dashed."
EXCL_TEXT <- function(lines, den) {
  e <- excl |> filter(line %in% lines, denominator == den)
  if (!nrow(e)) "No site-year had a u* half-range denominator <= 0." else
    paste0("Excluded because the denominator is <= 0 (ratio undefined): ",
           paste(sprintf("%s %d", names(table(e$line)), as.integer(table(e$line))), collapse = "; "), " site-years.")
}

W1 <- NATURE_WIDTH_SINGLE_MM; H1 <- 92
## ---- Version A ----
bA <- ratio_panel(VERSIONS$A$lines, "mean", VERSIONS$A$cut, xlab_tech = XT_ALL)
check_labels("A", bA, "mean", VERSIONS$A$cut)
check_rendered("A", bA$p, W1, H1, bA$checked)
save_fig(bA$p, "fig06v4_A_all", W1, H1, c(
  "Version A. Ratio of the VUT-CUT difference (NEE) and of the DT-NT partitioning difference (GPP, RECO) to the u* uncertainty, annual, per site-year.",
  DEF_NEE, DEF_PART_MEAN, DEF_PLOT, paste0(line_text(VERSIONS$A$lines, "mean"), "."), cut_text("A"),
  EXCL_TEXT(VERSIONS$A$lines, "mean")))

## ---- Version B ----
bB1 <- ratio_panel("NEE", "mean", VERSIONS$B$cut, xlab_tech = XT_NEE)
bB2 <- ratio_panel(setdiff(VERSIONS$B$lines, "NEE"), "mean", VERSIONS$B$cut, xlab_tech = XT_PART)
check_labels("B_left", bB1, "mean", VERSIONS$B$cut); check_labels("B_right", bB2, "mean", VERSIONS$B$cut)
pB <- (bB1$p + labs(x = ax("VUT–CUT difference relative to the u* uncertainty", XT_NEE)) |
       bB2$p + labs(x = ax("DT–NT difference relative to the u* uncertainty", XT_PART), y = NULL)) +
  plot_annotation(tag_levels = "a") & theme(plot.tag = element_text(face = "bold", size = 8, family = NATURE_FONT))
W2 <- NATURE_WIDTH_DOUBLE_MM; H2 <- 88
check_rendered("B", pB, W2, H2, c(bB1$checked, bB2$checked))
save_fig(pB, "fig06v4_B_two_panels", W2, H2, c(
  "Version B. (a) NEE: VUT-CUT difference relative to the u* uncertainty. (b) GPP and RECO: DT-NT partitioning difference relative to the u* uncertainty. Same x-axis cut in both panels.",
  DEF_NEE, DEF_PART_MEAN, DEF_PLOT, paste0(line_text(VERSIONS$B$lines, "mean"), "."), cut_text("B"),
  EXCL_TEXT(VERSIONS$B$lines, "mean")))

## ---- Versions C and D ----
for (v in c("C", "D")) {
  fl <- if (v == "C") "GPP" else "RECO"
  b <- ratio_panel(VERSIONS[[v]]$lines, "mean", VERSIONS[[v]]$cut, ref_line = "NEE", xlab_tech = XT_ALL)
  check_labels(v, b, "mean", VERSIONS[[v]]$cut)
  check_rendered(v, b$p, W1, H1, b$checked)
  save_fig(b$p, sprintf("fig06v4_%s_%s", v, tolower(fl)), W1, H1, c(
    sprintf("Version %s. %s only: DT-NT partitioning difference relative to the u* uncertainty, VUT (solid) and CUT (dashed); NEE VUT-CUT ratio as a thin blue reference line.", v, fl),
    DEF_NEE, DEF_PART_MEAN, DEF_PLOT, paste0(line_text(VERSIONS[[v]]$lines, "mean"), "."), cut_text(v),
    EXCL_TEXT(VERSIONS[[v]]$lines, "mean")))
}

## ---- Version E ----
bE <- ratio_panel(VERSIONS$E$lines, "max", VERSIONS$E$cut, xlab_tech = XT_PART_MAX)
check_labels("E", bE, "max", VERSIONS$E$cut)
check_rendered("E", bE$p, W1, H1, bE$checked)
save_fig(bE$p, "fig06v4_E_all_maxden", W1, H1, c(
  "Version E. As version A, but the GPP and RECO denominator is the larger of the NT and DT u* half-ranges instead of their mean. NEE is unchanged.",
  DEF_NEE, DEF_PART_MAX, DEF_PLOT, paste0(line_text(VERSIONS$E$lines, "max"), "."), cut_text("E"),
  EXCL_TEXT(VERSIONS$E$lines, "max")))

dbDisconnect(con, shutdown = TRUE)

## =============================================================================
## Contact sheet
## =============================================================================
stems <- c("fig06v4_A_all", "fig06v4_B_two_panels", "fig06v4_C_gpp", "fig06v4_D_reco", "fig06v4_E_all_maxden")
cs_path <- file.path(OUT_DIR, "contact_sheet_fig06_v4.png")
ragg::agg_png(cs_path, width = 360, height = 330, units = "mm", res = 200, background = "white")
grid::grid.newpage()
grid::pushViewport(grid::viewport(layout = grid::grid.layout(3, 2)))
cells <- list(c(1, 1:2), c(2, 1), c(2, 2), c(3, 1), c(3, 2))
order_k <- c(2, 1, 3, 4, 5)   # B (wide) across the top row
for (j in seq_along(order_k)) {
  k <- order_k[j]; cell <- cells[[j]]
  img <- png::readPNG(file.path(OUT_DIR, paste0(stems[k], ".png")))
  grid::pushViewport(grid::viewport(layout.pos.row = cell[1], layout.pos.col = cell[-1]))
  grid::grid.text(stems[k], y = grid::unit(1, "npc") - grid::unit(3, "mm"),
                  gp = grid::gpar(fontsize = 9, fontface = "bold", fontfamily = NATURE_FONT))
  grid::grid.raster(img, y = grid::unit(0.47, "npc"), height = grid::unit(0.88, "npc"), interpolate = TRUE)
  grid::popViewport()
}
grid::popViewport(); grDevices::dev.off()
write_output_metadata(cs_path, input_sources = c(file.path(OUT_DIR, paste0(stems, ".png")), SCRIPT),
                      notes = "Contact sheet of the five Fig. 6 v4 ratio candidates (thumbnails).")

write_tab(tibble(check = names(CHECKS), passed = unlist(CHECKS)), "fig06v4_checks")
writeLines(capture.output(sessionInfo()), "outputs/session_info.txt")
msg("CUT_OK = ", CUT_OK, "; cuts: ", paste(sprintf("%s=%s", names(VERSIONS), sapply(VERSIONS, `[[`, "cut")), collapse = ", "))
msg("Done. ", length(CHECKS), " checks passed.")
