## scripts/candidate_fig06_v5.R
##
## EXPLORATORY Fig. 6 ratio panel, round v5: Nature-format single panel. Per
## logs/prompts/2026-12-07_fig06_v5_nature_ratio.md. Builds on scripts/candidate_fig06_v4.R version A
## (mean NT/DT u* half-range denominator, x axis cut at 20). Does NOT modify v4, v3 or any paper
## figure. Writes only to review/figures/candidates/fig06_v5/.
##
## Same data, snapshot, QC rule and ratio definitions as v4:
##   NEE:  abs(NEE_VUT_REF - NEE_CUT_REF) / ((NEE_VUT_84 - NEE_VUT_16)/2); NEE_VUT_REF_QC and NEE_CUT_REF_QC >= 0.5
##   X in {GPP, RECO}, P in {VUT, CUT}: abs(X_DT_P_REF - X_NT_P_REF) / D, D = mean (drawn) or max (caption
##   only) of (X_NT_P_84 - X_NT_P_16)/2 and (X_DT_P_84 - X_DT_P_16)/2; NEE_P_REF_QC >= 0.5.
## All numbers are recomputed here from DuckDB and checked against the v4 tables
## (review/figures/candidates/fig06_v4/tables/fig06v4_line_stats.csv, fig06v4_axis_cuts.csv).
##
## Run from the repo root: Rscript scripts/candidate_fig06_v5.R

if (file.exists(".env")) dotenv::load_dot_env()
source("R/pipeline_config.R")
check_pipeline_config()
source("R/utils.R")
source("R/nature_format.R")
suppressPackageStartupMessages({
  library(DBI); library(duckdb); library(dplyr); library(readr); library(tidyr); library(ggplot2); library(fs)
})
msg <- function(...) message(format(Sys.time(), "[%Y-%m-%d %H:%M:%S]"), " ", ...)
msg("=== Fig. 6 v5 Nature ratio panel ===")

SCRIPT   <- "scripts/candidate_fig06_v5.R"
SNAPSHOT <- "data/snapshots/fluxnet_shuttle_snapshot_20260920T102211.csv"
DB       <- file.path(FLUXNET_DATA_ROOT, "duckdb/fluxnet.duckdb")
V4_TAB   <- "review/figures/candidates/fig06_v4/tables"
OUT_DIR  <- "review/figures/candidates/fig06_v5"
STEM     <- "fig06v5_ratio"
fs::dir_create(OUT_DIR)
QC_MIN <- 0.5
stopifnot(QC_THRESHOLD_YY == QC_MIN)
X_CUT <- 20
INPUTS <- c(SNAPSHOT, paste0(DB, " (annual; dataset = 'FLUXMET'; read-only)"),
            file.path(V4_TAB, c("fig06v4_line_stats.csv", "fig06v4_axis_cuts.csv")), SCRIPT)

CHECKS <- list(); CHECK_NOTES <- list()
chk <- function(name, ok, note = "") {
  CHECKS[[name]] <<- isTRUE(ok); CHECK_NOTES[[name]] <<- note
  msg(if (isTRUE(ok)) "PASS " else "FAIL ", name, if (nzchar(note)) paste0(" (", note, ")") else "")
  if (!isTRUE(ok)) stop("Check failed: ", name, call. = FALSE)
}
fmt_n <- function(x) format(x, big.mark = ",", trim = TRUE)
pct <- function(x) sprintf("%d%%", round(100 * x))
um <- function(x) gsub("-", "−", x, fixed = TRUE)
lab_num <- function(x) um(format(x, trim = TRUE, scientific = FALSE, drop0trailing = TRUE))

## ---- Style (Nature) -------------------------------------------------------------
W_MM <- NATURE_WIDTH_SINGLE_MM; H_MM <- 76
PT_AXIS <- 7; PT_SMALL <- 6
OI_GREEN <- "#009E73"; OI_VERMILLION <- "#D55E00"   # Okabe-Ito
LINES <- tibble(
  line   = c("NEE", "GPP VUT", "GPP CUT", "RECO VUT", "RECO CUT"),
  flux   = c("NEE", "GPP", "GPP", "RECO", "RECO"),
  ptype  = c(NA, "VUT", "CUT", "VUT", "CUT"),
  name   = c("NEE, VUT vs CUT", "GPP VUT, DT vs NT", "GPP CUT, DT vs NT", "RECO VUT, DT vs NT", "RECO CUT, DT vs NT"),
  colour = c("black", OI_GREEN, OI_GREEN, OI_VERMILLION, OI_VERMILLION),
  lty    = c("solid", "solid", "22", "solid", "22"),
  lw_pt  = c(1, 0.75, 0.75, 0.75, 0.75))

## =============================================================================
## Data (recomputed; same definitions as v4)
## =============================================================================
con <- dbConnect(duckdb::duckdb(), DB, read_only = TRUE)
ann <- dbGetQuery(con, "SELECT * FROM annual WHERE dataset = 'FLUXMET'") |> mutate(year = as.integer(TIMESTAMP))
dbDisconnect(con, shutdown = TRUE)
chk("annual_6336_rows", nrow(ann) == 6336L)
nee <- ann |> filter(!is.na(NEE_VUT_REF_QC), !is.na(NEE_CUT_REF_QC), NEE_VUT_REF_QC >= QC_MIN, NEE_CUT_REF_QC >= QC_MIN,
                     !is.na(NEE_VUT_REF), !is.na(NEE_CUT_REF), !is.na(NEE_VUT_16), !is.na(NEE_VUT_84)) |>
  transmute(site_id, year, num = abs(NEE_VUT_REF - NEE_CUT_REF), den_mean = (NEE_VUT_84 - NEE_VUT_16) / 2, den_max = den_mean)
part <- function(flux, ptype) {
  v <- function(m, s) sprintf("%s_%s_%s_%s", flux, m, ptype, s)
  qc <- sprintf("NEE_%s_REF_QC", ptype)
  d <- ann |> filter(!is.na(.data[[qc]]), .data[[qc]] >= QC_MIN)
  for (col in c(v("NT", "REF"), v("DT", "REF"), v("NT", "16"), v("NT", "84"), v("DT", "16"), v("DT", "84")))
    d <- d |> filter(!is.na(.data[[col]]))
  hn <- (d[[v("NT", "84")]] - d[[v("NT", "16")]]) / 2; hd <- (d[[v("DT", "84")]] - d[[v("DT", "16")]]) / 2
  tibble(site_id = d$site_id, year = d$year, num = abs(d[[v("DT", "REF")]] - d[[v("NT", "REF")]]),
         den_mean = (hn + hd) / 2, den_max = pmax(hn, hd))
}
raw <- list(NEE = nee)
for (i in 2:nrow(LINES)) raw[[LINES$line[i]]] <- part(LINES$flux[i], LINES$ptype[i])
rat <- bind_rows(raw, .id = "line")
chk("no_denominator_le0", all(rat$den_mean > 0 & rat$den_max > 0))
rat <- rat |> mutate(r_mean = num / den_mean, r_max = num / den_max)
st <- rat |> group_by(line) |>
  summarise(n = n(), below_mean = mean(r_mean < 1), below_max = mean(r_max < 1),
            med_mean = median(r_mean), med_max = median(r_max), beyond = sum(r_mean > X_CUT), .groups = "drop") |>
  mutate(line = factor(line, levels = LINES$line)) |> arrange(line) |> mutate(line = as.character(line))
print(as.data.frame(st), digits = 5)

## ---- Compare with the v4 tables (recomputed numbers vs v4 outputs) -------------
v4s <- read_csv(file.path(V4_TAB, "fig06v4_line_stats.csv"), show_col_types = FALSE)
v4c <- read_csv(file.path(V4_TAB, "fig06v4_axis_cuts.csv"), show_col_types = FALSE) |> filter(version == "A")
v4m <- v4s |> filter(denominator == "mean"); v4x <- v4s |> filter(denominator == "max")
cmp <- st |> left_join(v4m |> select(line, n4 = n, b4 = share_below_1, m4 = median_r), by = "line") |>
  left_join(v4x |> select(line, bx4 = share_below_1), by = "line") |>
  left_join(v4c |> select(line, cut4 = cut, beyond4 = n_beyond), by = "line")
chk("v4_n_match", all(cmp$n == cmp$n4))
chk("v4_share_mean_match", isTRUE(all.equal(cmp$below_mean, cmp$b4, tolerance = 1e-12)))
chk("v4_share_max_match", isTRUE(all.equal(cmp$below_max, cmp$bx4, tolerance = 1e-12)))
chk("v4_median_match", isTRUE(all.equal(cmp$med_mean, cmp$m4, tolerance = 1e-12)))
chk("v4_cut_is_20", all(cmp$cut4 == X_CUT))
chk("v4_beyond_match", all(cmp$beyond == cmp$beyond4))

## =============================================================================
## Plot
## =============================================================================
lw <- function(pt) nature_lwd(pt)
d <- rat |> transmute(line = factor(line, levels = LINES$line), r = r_mean)
Y_TOP <- 1.10   # headroom for the "r = 1" label above the curves
base_plot <- function() {
  ggplot(d, aes(r, colour = line, linetype = line, linewidth = line)) +
    geom_vline(xintercept = 1, colour = "grey35", linewidth = lw(0.5), linetype = "dotted") +
    stat_ecdf(geom = "step", pad = FALSE) +
    scale_colour_manual(values = setNames(LINES$colour, LINES$line), guide = "none") +
    scale_linetype_manual(values = setNames(LINES$lty, LINES$line), guide = "none") +
    scale_linewidth_manual(values = setNames(lw(LINES$lw_pt), LINES$line), guide = "none") +
    scale_x_continuous(breaks = seq(0, X_CUT, 5), labels = lab_num, expand = c(0, 0)) +
    scale_y_continuous(breaks = c(0, 0.5, 1), labels = lab_num, expand = c(0, 0)) +
    coord_cartesian(xlim = c(0, X_CUT), ylim = c(-0.03, Y_TOP), clip = "off") +
    labs(x = "Method difference relative to u* uncertainty\n(abs(difference) / u* half-range)",
         y = "Share of site-years\n(cumulative)") +
    theme_classic(base_size = PT_AXIS, base_family = NATURE_FONT) +
    theme(text = element_text(family = NATURE_FONT, size = PT_AXIS, colour = "black", face = "plain"),
          axis.title = element_text(size = PT_AXIS, lineheight = 1.05),
          axis.text = element_text(size = PT_AXIS, colour = "black"),
          axis.line = element_line(colour = "black", linewidth = lw(0.5)),
          axis.ticks = element_line(colour = "black", linewidth = lw(0.5)),
          axis.ticks.length = grid::unit(1.5, "pt"),
          panel.grid = element_blank(), panel.border = element_blank(),
          panel.background = element_rect(fill = "white", colour = NA),
          plot.background = element_rect(fill = "white", colour = NA),
          plot.margin = margin(4, 6, 3, 3))
}
p0 <- base_plot()

## ---- Panel size in mm, so the legend can be laid out in data units -------------
tmp_png <- tempfile(fileext = ".png")
ragg::agg_png(tmp_png, width = W_MM, height = H_MM, units = "mm", res = 600)
g0 <- ggplotGrob(p0)
pan <- g0$layout[g0$layout$name == "panel", ]
mm_w <- function(u) grid::convertWidth(u, "mm", valueOnly = TRUE)
mm_h <- function(u) grid::convertHeight(u, "mm", valueOnly = TRUE)
panel_w_mm <- W_MM - sum(sapply(setdiff(seq_along(g0$widths), pan$l), function(i) mm_w(g0$widths[i])))
panel_h_mm <- H_MM - sum(sapply(setdiff(seq_along(g0$heights), pan$t), function(i) mm_h(g0$heights[i])))
sw <- function(s, pt = PT_SMALL) {
  grid::pushViewport(grid::viewport(gp = grid::gpar(fontfamily = NATURE_FONT, fontsize = pt)))
  on.exit(grid::popViewport())
  vapply(s, function(x) mm_w(grid::stringWidth(x)), numeric(1))
}
st_lab <- st |> left_join(LINES, by = "line") |>
  mutate(n_lab = paste0("n = ", fmt_n(n)), share_lab = pct(below_mean))
w_name  <- max(sw(st_lab$name)); w_n <- max(sw(st_lab$n_lab))
w_share <- max(sw(c(st_lab$share_lab, "below r = 1")))
grDevices::dev.off(); unlink(tmp_png)
msg(sprintf("Panel %.1f x %.1f mm; column widths name %.1f, n %.1f, share %.1f mm", panel_w_mm, panel_h_mm, w_name, w_n, w_share))

x_per_mm <- X_CUT / panel_w_mm
y_per_mm <- (Y_TOP - (-0.03)) / panel_h_mm
KEY_MM <- 5; GAP_MM <- 1.6; COLGAP_MM <- 2.4; PAD_MM <- 1.5
ROW_MM <- PT_SMALL * 1.3 * 25.4 / 72              # row pitch
box_w_mm <- KEY_MM + GAP_MM + w_name + COLGAP_MM + w_n + COLGAP_MM + w_share
x_right <- X_CUT - PAD_MM * x_per_mm               # right edge of box (share column right-aligned)
x_left  <- x_right - box_w_mm * x_per_mm
x_key0 <- x_left; x_key1 <- x_left + KEY_MM * x_per_mm
x_name <- x_key1 + GAP_MM * x_per_mm
x_n    <- x_name + (w_name + COLGAP_MM) * x_per_mm                # left-aligned
x_shr  <- x_right                                                 # right-aligned
n_rows <- nrow(st_lab)
y_bottom_mm <- 2.0                                                # above y = -0.03 (panel bottom)
y_row <- -0.03 + (y_bottom_mm + ROW_MM * (rev(seq_len(n_rows)) - 0.5)) * y_per_mm
y_head <- -0.03 + (y_bottom_mm + ROW_MM * (n_rows + 0.5)) * y_per_mm
st_lab$y <- y_row
box <- list(x0 = x_left, x1 = x_right, y0 = -0.03 + y_bottom_mm * y_per_mm, y1 = y_head + 0.5 * ROW_MM * y_per_mm)
msg(sprintf("Legend box (data units): x %.2f-%.2f, y %.3f-%.3f", box$x0, box$x1, box$y0, box$y1))

## r = 1 label: at the top of the line, to its right, in the headroom above y = 1
r1_lab <- "r = 1"
p <- p0 +
  annotate("text", x = 1 + 0.6 * x_per_mm, y = Y_TOP, label = r1_lab, hjust = 0, vjust = 1, size = PT_SMALL / .pt,
           family = NATURE_FONT, colour = "grey25") +
  annotate("text", x = x_shr, y = y_head, label = "below r = 1", hjust = 1, vjust = 0.5, size = PT_SMALL / .pt,
           family = NATURE_FONT, colour = "black") +
  geom_segment(data = st_lab, aes(x = x_key0, xend = x_key1, y = y, yend = y, colour = line, linetype = line, linewidth = line),
               inherit.aes = FALSE) +
  geom_text(data = st_lab, aes(x = x_name, y = y, label = name), inherit.aes = FALSE, hjust = 0, vjust = 0.5,
            size = PT_SMALL / .pt, family = NATURE_FONT, colour = "black") +
  geom_text(data = st_lab, aes(x = x_n, y = y, label = n_lab), inherit.aes = FALSE, hjust = 0, vjust = 0.5,
            size = PT_SMALL / .pt, family = NATURE_FONT, colour = "black") +
  geom_text(data = st_lab, aes(x = x_shr, y = y, label = share_lab), inherit.aes = FALSE, hjust = 1, vjust = 0.5,
            size = PT_SMALL / .pt, family = NATURE_FONT, colour = "black")

## =============================================================================
## Checks on the layout
## =============================================================================
## (1) Legend box clear of every ECDF line and of the r = 1 line. A step ECDF F is monotone, so it
##     enters the box [x0, x1] x [y0, y1] iff F(x0-) <= y1 and F(x1) >= y0. Margin 0.5 mm all round.
mx <- 0.5 * x_per_mm; my <- 0.5 * y_per_mm
clear <- sapply(LINES$line, function(l) {
  r <- d$r[d$line == l]; F <- ecdf(r)
  F_left <- mean(r < box$x0 - mx); F_right <- F(box$x1 + mx)
  !(F_left <= box$y1 + my && F_right >= box$y0 - my)
})
lowest_at_box <- min(sapply(LINES$line, function(l) mean(d$r[d$line == l] < box$x0 - mx)))
chk("legend_box_clear_of_all_ecdf_lines", all(clear),
    sprintf("box y top %.3f; lowest line value at box left edge %.3f", box$y1, lowest_at_box))
chk("legend_box_clear_of_r1_line", box$x0 - mx > 1)
chk("legend_box_inside_panel", box$x0 > 0 && box$x1 <= X_CUT && box$y0 > -0.03 && box$y1 < Y_TOP)
## r = 1 label clear of the lines: occupies y in [Y_TOP - text height, Y_TOP]; every line must be below that
r1_h <- PT_SMALL * 25.4 / 72 * y_per_mm
r1_x1 <- 1 + (0.6 + 6) * x_per_mm
max_under_r1 <- max(sapply(LINES$line, function(l) mean(d$r[d$line == l] <= r1_x1)))
chk("r1_label_clear_of_lines", max_under_r1 < Y_TOP - r1_h, sprintf("max line value under label %.3f < %.3f", max_under_r1, Y_TOP - r1_h))

## (2) Every printed number recomputed from the data (st) and equal to v4's tables
exp_n <- paste0("n = ", fmt_n(cmp$n4)); exp_share <- pct(cmp$b4)
chk("legend_n_equals_v4", setequal(st_lab$n_lab, exp_n) && all(st_lab$n_lab == exp_n))
chk("legend_share_equals_v4", all(st_lab$share_lab == exp_share))

## (3) Every rendered string containing a digit is a checked string (tick labels excluded, as in v4)
rendered_text <- function(p) {
  tmp <- tempfile(fileext = ".png")
  ragg::agg_png(tmp, width = W_MM, height = H_MM, units = "mm", res = 600)
  on.exit({ grDevices::dev.off(); unlink(tmp) }, add = TRUE)
  print(p); grid::grid.force()
  labs <- character()
  walk <- function(g, skip) {
    if (is.null(g)) return(invisible())
    if (inherits(g, "gtable")) {
      for (i in seq_along(g$grobs)) walk(g$grobs[[i]], skip || grepl("^axis-", g$layout$name[i]))
      return(invisible())
    }
    if (inherits(g, "text") && !skip) labs <<- c(labs, as.character(g$label))
    if (!is.null(g$children)) for (ch in g$children) walk(ch, skip)
  }
  walk(grid::grid.grab(warn = 0), FALSE)
  unique(labs[nzchar(labs)])
}
rt <- rendered_text(p)
num <- rt[grepl("[0-9]", rt)]
checked <- c(st_lab$n_lab, st_lab$share_lab, "below r = 1", r1_lab)
chk("every_rendered_number_checked", length(setdiff(num, checked)) == 0, paste(setdiff(num, checked), collapse = " | "))
chk("no_beyond_labels_in_panel", !any(grepl(">", rt, fixed = TRUE)))

## =============================================================================
## Save
## =============================================================================
png_path <- file.path(OUT_DIR, paste0(STEM, ".png")); pdf_path <- file.path(OUT_DIR, paste0(STEM, ".pdf"))
ragg::agg_png(png_path, width = W_MM, height = H_MM, units = "mm", res = 600, background = "white")
print(p); grDevices::dev.off()
grDevices::quartz(type = "pdf", file = pdf_path, width = W_MM / 25.4, height = H_MM / 25.4, bg = "white")
print(p); grDevices::dev.off()

## (4) Fonts embedded in the PDF
pf <- system2("pdffonts", pdf_path, stdout = TRUE)
writeLines(pf)
font_rows <- pf[-(1:2)]
chk("pdf_fonts_all_embedded", length(font_rows) > 0 && all(grepl("\\byes\\s+yes\\b", font_rows)), paste(trimws(substr(font_rows, 1, 36)), collapse = ", "))
chk("pdf_fonts_helvetica_or_arial", all(grepl("Helvetica|Arial", font_rows)))
pdf_size_pt <- system2("pdfinfo", pdf_path, stdout = TRUE) |> grep(pattern = "Page size", value = TRUE)
msg("PDF ", pdf_size_pt)

## (5) Text sizes and line widths measured from an SVG render at 89 mm (svglite writes sizes in pt)
svg_path <- tempfile(fileext = ".svg")
svglite::svglite(svg_path, width = W_MM / 25.4, height = H_MM / 25.4, bg = "white")
print(p); grDevices::dev.off()
svg <- paste(readLines(svg_path, warn = FALSE), collapse = "\n")
texts <- regmatches(svg, gregexpr("<text[^>]*>[^<]*</text>", svg))[[1]]
sizes <- as.numeric(sub(".*font-size: *([0-9.]+)px.*", "\\1", texts))
txt <- sub(".*>([^<]*)</text>", "\\1", texts)
bold <- grepl("font-weight: *bold", texts)
size_tab <- tibble(text = txt, size_pt = sizes, bold = bold)
print(as.data.frame(size_tab))
chk("svg_text_found", nrow(size_tab) >= 20, paste(nrow(size_tab), "text elements"))
chk("all_text_6_to_7_pt", all(size_tab$size_pt >= 5.995 & size_tab$size_pt <= 7.005),
    paste(sort(unique(round(size_tab$size_pt, 2))), collapse = ", "))
chk("no_bold_text", !any(size_tab$bold))
## drawn strokes only (background rects carry a stroke-width but "stroke: none")
styles <- regmatches(svg, gregexpr("style='[^']*stroke-width[^']*'", svg))[[1]]
styles <- styles[!grepl("stroke: none", styles, fixed = TRUE)]
strokes <- as.numeric(sub(".*stroke-width: *([0-9.]+).*", "\\1", styles))
stroke_tab <- as.data.frame(table(round(strokes, 2)))
print(stroke_tab)
chk("line_widths_0.5_to_1_pt", all(strokes >= 0.495 & strokes <= 1.005),
    paste(sort(unique(round(strokes, 2))), collapse = ", "))
unlink(svg_path)

## =============================================================================
## Caption (.legend.txt)
## =============================================================================
part_lines <- st |> filter(line != "NEE")
rng <- function(x) { a <- round(100 * min(x)); b <- round(100 * max(x)); if (a == b) sprintf("%d", a) else sprintf("%d–%d", a, b) }
range_mean <- rng(part_lines$below_mean); range_max <- rng(part_lines$below_max)
beyond_txt <- with(st, paste0(paste(sprintf("%s (%s)", fmt_n(beyond[-length(beyond)]), line[-length(line)]), collapse = ", "),
                              " and ", sprintf("%s (%s)", fmt_n(beyond[length(beyond)]), line[length(line)])))
## checks: caption numbers recomputed vs v4 tables
v4_part <- cmp |> filter(line != "NEE")
chk("caption_range_mean_equals_v4", range_mean == rng(v4_part$b4))
chk("caption_range_max_equals_v4", range_max == rng(v4_part$bx4))
chk("caption_beyond_equals_v4", all(st$beyond == cmp$beyond4))
caption <- paste0(
  "Cumulative distribution of the ratio r between the difference produced by a method choice and the u* threshold uncertainty, ",
  "for annual site-years passing the quality threshold (annual NEE QC ≥ 0.5). For NEE, the difference is between the variable (VUT) ",
  "and constant (CUT) u* threshold products; for GPP and RECO, between the daytime (DT) and nighttime (NT) partitioning methods, ",
  "for the VUT (solid) and CUT (dashed) products. The u* uncertainty is half the range between the 16th and 84th percentiles of the ",
  "40-member u* ensemble (for GPP and RECO, the mean of the NT and DT values). Values left of r = 1 indicate that the u* percentiles ",
  "span the method difference. The x axis is truncated at ", X_CUT, "; ", beyond_txt, " site-years lie beyond it. Using the larger of ",
  "the NT and DT half-ranges instead of the mean raises the share below 1 for GPP and RECO from ", range_mean, "% to ", range_max,
  "%. A random draw from the u* distribution would give about 68% below 1.")
writeLines(c(
  "FIGURE LEGEND -- fig06v5_ratio (EXPLORATORY CANDIDATE, Fig. 6 v5; not the paper's Fig. 6)",
  strrep("=", 60), "",
  "DRAFT CAPTION (for Dave to edit):", "", caption, "",
  "TECHNICAL NOTES (not caption text):",
  sprintf("- Lines: NEE black 1 pt; GPP Okabe-Ito green (%s) and RECO Okabe-Ito vermillion (%s), 0.75 pt; VUT solid, CUT dashed. Dotted grey line at r = 1, 0.5 pt.", OI_GREEN, OI_VERMILLION),
  "- QC: NEE line needs NEE_VUT_REF_QC >= 0.5 and NEE_CUT_REF_QC >= 0.5; GPP/RECO VUT lines NEE_VUT_REF_QC >= 0.5; GPP/RECO CUT lines NEE_CUT_REF_QC >= 0.5.",
  paste0("- Per line (mean denominator): ", paste(sprintf("%s n = %s, r < 1 %.2f%%, median r %.3f; larger-of-two denominator r < 1 %.2f%%",
                                                         st$line, fmt_n(st$n), 100 * st$below_mean, st$med_mean, 100 * st$below_max), collapse = "; "), "."),
  "- '68%': share of abs(z) < 1 for a standard normal (2 * pnorm(1) - 1 = 0.683), as in v3/v4.",
  "- '40-member u* ensemble' is the prompt's wording; not verified from the data in this repository.",
  "SNAPSHOT: fluxnet_shuttle_snapshot_20260920T102211.csv. Annual FLUXMET (DuckDB, read-only).",
  sprintf("DIMENSIONS: %s x %s mm; vector PDF (Quartz, embedded Helvetica) + 600 dpi PNG; white background.", W_MM, H_MM),
  paste0("SOURCE: ", SCRIPT, ".")),
  file.path(OUT_DIR, paste0(STEM, ".legend.txt")))
write_output_metadata(png_path, input_sources = INPUTS,
                      notes = "Exploratory Fig. 6 v5 Nature-format ratio candidate (v4 version A); does not replace the paper's Fig. 6.")

## Summary for the report
writeLines(capture.output(sessionInfo()), "outputs/session_info.txt")
write_csv(tibble(check = names(CHECKS), passed = unlist(CHECKS), detail = unlist(CHECK_NOTES)),
          file.path(OUT_DIR, "fig06v5_checks.csv"))
write_output_metadata(file.path(OUT_DIR, "fig06v5_checks.csv"), input_sources = INPUTS, notes = "Checks for fig06v5_ratio.")
msg("Done. ", length(CHECKS), " checks passed.")
