## scripts/candidate_fig06_v6.R
##
## EXPLORATORY Fig. 6 ratio panel, round v6. Per logs/prompts/2026-12-07_fig06_v6_ratio_labels.md.
## Starts from scripts/candidate_fig06_v5.R. Same data, snapshot, QC rule, ratio definitions (mean NT/DT
## denominator), size, fonts, line widths, colours and axis cut at 20 as v5. Changes: "u*-threshold
## uncertainty" terminology; plain x-axis title; two dots on r = 1 (NEE; median of the four GPP/RECO
## lines), recomputed from the data; legend box reduced to the line key; caption explains the dots.
## Does NOT modify v5, v4 or any paper figure. Writes only to review/figures/candidates/fig06_v6/.
##
## Ratios (per site-year), as v4/v5:
##   NEE:  abs(NEE_VUT_REF - NEE_CUT_REF) / ((NEE_VUT_84 - NEE_VUT_16)/2); NEE_VUT_REF_QC and NEE_CUT_REF_QC >= 0.5
##   X in {GPP, RECO}, P in {VUT, CUT}: abs(X_DT_P_REF - X_NT_P_REF) / D, D = mean (drawn) or max (caption
##   only) of (X_NT_P_84 - X_NT_P_16)/2 and (X_DT_P_84 - X_DT_P_16)/2; NEE_P_REF_QC >= 0.5.
## All numbers are recomputed from DuckDB and checked against the v4 tables and the v5 legend text.
##
## Run from the repo root: Rscript scripts/candidate_fig06_v6.R

if (file.exists(".env")) dotenv::load_dot_env()
source("R/pipeline_config.R")
check_pipeline_config()
source("R/utils.R")
source("R/nature_format.R")
suppressPackageStartupMessages({
  library(DBI); library(duckdb); library(dplyr); library(readr); library(tidyr); library(ggplot2); library(fs)
})
msg <- function(...) message(format(Sys.time(), "[%Y-%m-%d %H:%M:%S]"), " ", ...)
msg("=== Fig. 6 v6 ratio panel ===")

SCRIPT   <- "scripts/candidate_fig06_v6.R"
SNAPSHOT <- "data/snapshots/fluxnet_shuttle_snapshot_20260920T102211.csv"
DB       <- file.path(FLUXNET_DATA_ROOT, "duckdb/fluxnet.duckdb")
V4_TAB   <- "review/figures/candidates/fig06_v4/tables"
OUT_DIR  <- "review/figures/candidates/fig06_v6"
V5_LEGEND <- "review/figures/candidates/fig06_v5/fig06v5_ratio.legend.txt"
STEM     <- "fig06v6_ratio"
fs::dir_create(OUT_DIR)
QC_MIN <- 0.5
stopifnot(QC_THRESHOLD_YY == QC_MIN)
X_CUT <- 20
INPUTS <- c(SNAPSHOT, paste0(DB, " (annual; dataset = 'FLUXMET'; read-only)"),
            file.path(V4_TAB, c("fig06v4_line_stats.csv", "fig06v4_axis_cuts.csv")), V5_LEGEND, SCRIPT)

CHECKS <- list(); CHECK_NOTES <- list()
chk <- function(name, ok, note = "") {
  CHECKS[[name]] <<- isTRUE(ok); CHECK_NOTES[[name]] <<- note
  msg(if (isTRUE(ok)) "PASS " else "FAIL ", name, if (nzchar(note)) paste0(" (", note, ")") else "")
  invisible(isTRUE(ok))   # failures recorded in fig06v6_checks.csv and the log, not stopped on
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
  name   = c("NEE (VUT vs CUT)", "GPP VUT", "GPP CUT", "RECO VUT", "RECO CUT"),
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
            le1_mean = mean(r_mean <= 1), le1_max = mean(r_max <= 1), n_eq1 = sum(r_mean == 1 | r_max == 1),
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
    labs(x = "Method difference relative to u*-threshold uncertainty",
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
st_lab <- st |> left_join(LINES, by = "line")
w_name <- max(sw(st_lab$name))
## dot labels, recomputed from the data: ECDF value at r = 1, i.e. share with r <= 1
y_nee <- ecdf(d$r[d$line == "NEE"])(1)
part_le1 <- sapply(c("GPP VUT", "GPP CUT", "RECO VUT", "RECO CUT"), function(l) ecdf(d$r[d$line == l])(1))
y_part <- median(part_le1)
lab_nee <- pct(y_nee); lab_part <- pct(y_part)
w_lab <- sw(c(lab_nee, lab_part)); w_r1 <- sw("r = 1")
grDevices::dev.off(); unlink(tmp_png)
msg(sprintf("Panel %.1f x %.1f mm; legend name column %.1f mm", panel_w_mm, panel_h_mm, w_name))
msg(sprintf("Dots: NEE %.4f (%s); GPP/RECO median of %s = %.4f (%s)", y_nee, lab_nee,
            paste(sprintf("%.4f", part_le1), collapse = ", "), y_part, lab_part))

x_per_mm <- X_CUT / panel_w_mm
y_per_mm <- (Y_TOP - (-0.03)) / panel_h_mm
TXT_H_MM <- PT_SMALL * 25.4 / 72                    # 6 pt text box height used in the overlap checks
KEY_MM <- 5; GAP_MM <- 1.6; PAD_MM <- 1.5
ROW_MM <- PT_SMALL * 1.3 * 25.4 / 72                # row pitch
box_w_mm <- KEY_MM + GAP_MM + w_name
x_right <- X_CUT - PAD_MM * x_per_mm
x_left  <- x_right - box_w_mm * x_per_mm
x_key0 <- x_left; x_key1 <- x_left + KEY_MM * x_per_mm
x_name <- x_key1 + GAP_MM * x_per_mm
n_rows <- nrow(st_lab)
y_bottom_mm <- 2.0
st_lab$y <- -0.03 + (y_bottom_mm + ROW_MM * (rev(seq_len(n_rows)) - 0.5)) * y_per_mm
box <- list(x0 = x_left, x1 = x_right, y0 = -0.03 + y_bottom_mm * y_per_mm,
            y1 = -0.03 + (y_bottom_mm + ROW_MM * n_rows) * y_per_mm)
msg(sprintf("Legend box (data units): x %.2f-%.2f, y %.3f-%.3f", box$x0, box$x1, box$y0, box$y1))

## Dots: filled, diameter ~1.5 mm (ggplot size 1.76; diameter measured from the SVG below)
DOT_SIZE <- 1.76; DOT_R_MM <- 0.75
DOT_GREY <- "grey30"
dots <- tibble(what = c("NEE", "GPP/RECO median"), x = 1, y = c(y_nee, y_part), fill = c("black", DOT_GREY),
               label = c(lab_nee, lab_part))
## Labels beside the dots, to the right of r = 1 and just below the dot. Every ECDF lies at or above its
## value at r = 1 for r > 1, so text whose top sits below the lowest relevant curve value clears it.
LAB_GAP_MM <- 0.6
dots <- dots |> mutate(lx0 = x + (DOT_R_MM + LAB_GAP_MM) * x_per_mm,
                       ltop = y - (DOT_R_MM + 0.5) * y_per_mm,
                       lx1 = lx0 + w_lab * x_per_mm, lbot = ltop - TXT_H_MM * y_per_mm)
r1_lab <- "r = 1"
r1 <- list(x0 = 1 + 0.6 * x_per_mm, x1 = 1 + (0.6 + w_r1) * x_per_mm, y1 = Y_TOP, y0 = Y_TOP - TXT_H_MM * y_per_mm)

p <- p0 +
  annotate("text", x = r1$x0, y = Y_TOP, label = r1_lab, hjust = 0, vjust = 1, size = PT_SMALL / .pt,
           family = NATURE_FONT, colour = "grey25") +
  geom_segment(data = st_lab, aes(x = x_key0, xend = x_key1, y = y, yend = y, colour = line, linetype = line, linewidth = line),
               inherit.aes = FALSE) +
  geom_text(data = st_lab, aes(x = x_name, y = y, label = name), inherit.aes = FALSE, hjust = 0, vjust = 0.5,
            size = PT_SMALL / .pt, family = NATURE_FONT, colour = "black") +
  geom_point(data = dots, aes(x = x, y = y), inherit.aes = FALSE, shape = 16, size = DOT_SIZE, colour = dots$fill) +
  geom_text(data = dots, aes(x = lx0, y = ltop, label = label), inherit.aes = FALSE, hjust = 0, vjust = 1,
            size = PT_SMALL / .pt, family = NATURE_FONT, colour = dots$fill)

## =============================================================================
## Checks on the layout (0.5 mm margin, as v5)
## =============================================================================
mx <- 0.5 * x_per_mm; my <- 0.5 * y_per_mm
## A step ECDF F is monotone, so it enters [x0, x1] x [y0, y1] iff F(x0-) <= y1 and F(x1) >= y0.
hits_line <- function(x0, x1, y0, y1) {
  hit <- sapply(LINES$line, function(l) {
    r <- d$r[d$line == l]
    mean(r < x0 - mx) <= y1 + my && mean(r <= x1 + mx) >= y0 - my
  })
  hit_r1 <- (x0 - mx) <= 1 && (x1 + mx) >= 1    # the dotted r = 1 line
  c(hit, `r = 1 line` = hit_r1)
}
rect_overlap <- function(a, b) a$x0 - mx <= b$x1 && b$x0 - mx <= a$x1 && a$y0 - my <= b$y1 && b$y0 - my <= a$y1
items <- list(
  legend_box = box,
  r1_label   = r1,
  nee_label  = list(x0 = dots$lx0[1], x1 = dots$lx1[1], y0 = dots$lbot[1], y1 = dots$ltop[1]),
  part_label = list(x0 = dots$lx0[2], x1 = dots$lx1[2], y0 = dots$lbot[2], y1 = dots$ltop[2]))
dot_rects <- lapply(seq_len(nrow(dots)), function(i) list(x0 = 1 - DOT_R_MM * x_per_mm, x1 = 1 + DOT_R_MM * x_per_mm,
                                                         y0 = dots$y[i] - DOT_R_MM * y_per_mm, y1 = dots$y[i] + DOT_R_MM * y_per_mm))
names(dot_rects) <- c("nee_dot", "part_dot")
for (nm in names(items)) {
  it <- items[[nm]]
  h <- hits_line(it$x0, it$x1, it$y0, it$y1)
  chk(paste0(nm, "_clear_of_lines"), !any(h), if (any(h)) paste("hits:", paste(names(h)[h], collapse = ", ")) else
      sprintf("x %.3f-%.3f, y %.3f-%.3f", it$x0, it$x1, it$y0, it$y1))
  for (dn in names(dot_rects)) chk(paste0(nm, "_clear_of_", dn), !rect_overlap(it, dot_rects[[dn]]))
}
pairs <- combn(names(items), 2, simplify = FALSE)
for (pr in pairs) chk(paste0(pr[1], "_clear_of_", pr[2]), !rect_overlap(items[[pr[1]]], items[[pr[2]]]))
chk("items_inside_panel", all(sapply(items, function(it) it$x0 > 0 && it$x1 <= X_CUT && it$y0 > -0.03 && it$y1 <= Y_TOP)))

## Dot values: recomputed ECDF at r = 1, and the median of the four GPP/RECO values
chk("nee_dot_equals_ecdf_at_1", identical(dots$y[1], ecdf(d$r[d$line == "NEE"])(1)), sprintf("%.6f", dots$y[1]))
chk("part_dot_equals_median_of_four", identical(dots$y[2], median(part_le1)),
    sprintf("median(%s) = %.6f", paste(sprintf("%.6f", part_le1), collapse = ", "), dots$y[2]))
## r <= 1 (ECDF at 1) equals v4/v5's r < 1 (no ratio is exactly 1)
chk("no_ratio_exactly_1", sum(st$n_eq1) == 0)
chk("le1_equals_lt1_both_denominators", isTRUE(all.equal(st$le1_mean, st$below_mean, tolerance = 0)) &&
      isTRUE(all.equal(st$le1_max, st$below_max, tolerance = 0)))
chk("dot_values_equal_v4_tables",
    identical(y_nee, cmp$b4[cmp$line == "NEE"]) && identical(y_part, median(cmp$b4[cmp$line != "NEE"])))
chk("dot_labels_82_and_21", lab_nee == "82%" && lab_part == "21%")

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
checked <- c(lab_nee, lab_part, r1_lab)
chk("every_rendered_number_checked", length(setdiff(num, checked)) == 0, paste(setdiff(num, checked), collapse = " | "))
chk("no_beyond_labels_in_panel", !any(grepl(">", rt, fixed = TRUE)))
all_text <- {
  tmp <- tempfile(fileext = ".png"); ragg::agg_png(tmp, width = W_MM, height = H_MM, units = "mm", res = 600)
  print(p); grid::grid.force(); g <- grid::grid.grab(warn = 0); grDevices::dev.off(); unlink(tmp)
  out <- character()
  walk <- function(x) { if (inherits(x, "text") || inherits(x, "titleGrob")) out <<- c(out, as.character(x$label))
                        if (inherits(x, "gtable")) for (y in x$grobs) walk(y)
                        if (!is.null(x$children)) for (y in x$children) walk(y) }
  walk(g); unique(out[nzchar(out)])
}
msg("All figure text: ", paste(all_text, collapse = " | "))
chk("no_half_range_in_figure", !any(grepl("half-range", all_text, ignore.case = TRUE)))
chk("no_n_equals_in_figure", !any(grepl("n =", all_text, fixed = TRUE)))
chk("x_title_as_specified", any(all_text == "Method difference relative to u*-threshold uncertainty"))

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
## expected: 8 tick labels + 3 axis-title lines + "r = 1" + 5 legend names + 2 dot labels = 19
## (v5 required >= 20; v6 removes the n and share labels)
chk("svg_text_found", nrow(size_tab) == 19L, paste(nrow(size_tab), "text elements (expected 19)"))
chk("all_text_6_to_7_pt", all(size_tab$size_pt >= 5.995 & size_tab$size_pt <= 7.005),
    paste(sort(unique(round(size_tab$size_pt, 2))), collapse = ", "))
chk("no_bold_text", !any(size_tab$bold))
## drawn strokes only (background rects carry a stroke-width but "stroke: none")
styles <- regmatches(svg, gregexpr("style='[^']*stroke-width[^']*'", svg))[[1]]
styles <- styles[!grepl("stroke: none", styles, fixed = TRUE)]
strokes <- as.numeric(sub(".*stroke-width: *([0-9.]+).*", "\\1", styles))
stroke_tab <- as.data.frame(table(round(strokes, 2)))
print(stroke_tab)
circ <- regmatches(svg, gregexpr("<circle[^>]*>", svg))[[1]]
dot_d_mm <- 2 * as.numeric(sub(".* r='([0-9.]+)'.*", "\\1", circ)) * 25.4 / 72
chk("two_dots_about_1.5_mm", length(dot_d_mm) == 2 && all(abs(dot_d_mm - 1.5) <= 0.05), paste(round(dot_d_mm, 3), collapse = ", "))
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
## checks against the v5 legend text (numbers must match exactly)
v5_txt <- paste(readLines(V5_LEGEND, warn = FALSE), collapse = "\n")
chk("v5_beyond_counts_identical", grepl(paste0("truncated at ", X_CUT, "; ", beyond_txt, " site-years"), v5_txt, fixed = TRUE), beyond_txt)
chk("v5_max_denominator_ranges_identical", grepl(paste0("from ", range_mean, "% to ", range_max, "%"), v5_txt, fixed = TRUE),
    paste0(range_mean, "% -> ", range_max, "%"))
chk("v5_per_line_n_share_median_identical",
    all(vapply(seq_len(nrow(st)), function(i) grepl(sprintf("%s n = %s, r < 1 %.2f%%, median r %.3f; larger-of-two denominator r < 1 %.2f%%",
                                                           st$line[i], fmt_n(st$n[i]), 100 * st$below_mean[i], st$med_mean[i], 100 * st$below_max[i]),
                                                   v5_txt, fixed = TRUE), logical(1))))
## range of the four GPP/RECO values at r = 1 (ECDF), as stated in the caption
range_le1 <- rng(part_le1)
chk("caption_range_20_22", range_le1 == "20–22", range_le1)
n_txt <- with(st, paste0(paste(sprintf("%s (%s)", fmt_n(n[-length(n)]), line[-length(line)]), collapse = ", "),
                         " and ", sprintf("%s (%s)", fmt_n(n[length(n)]), line[length(line)])))
chk("caption_n_equals_v4", all(st$n == cmp$n4))

caption <- paste0(
  "Cumulative distribution of the ratio r between the difference produced by a method choice and the u*-threshold uncertainty, ",
  "for annual site-years passing the quality threshold (annual NEE QC ≥ 0.5). The u*-threshold uncertainty is half the spread ",
  "between the 16th and 84th percentiles of the u*-threshold ensemble; for GPP and RECO, it is the mean of the NT and DT values. ",
  "r is the absolute difference divided by the u*-threshold uncertainty. ",
  "For NEE, the difference is between the variable (VUT) and constant (CUT) u*-threshold products; for GPP and RECO, between the ",
  "daytime (DT) and nighttime (NT) partitioning methods, for the VUT (solid) and CUT (dashed) products. Values left of r = 1 indicate ",
  "that the u*-threshold uncertainty spans the method difference. The black dot marks where the NEE curve crosses r = 1: ",
  lab_nee, " of NEE site-years have r ≤ 1. The grey dot marks the median of the four GPP and RECO curves at r = 1 (", lab_part,
  "); the individual lines range from ", sprintf("%d to %d%%", round(100 * min(part_le1)), round(100 * max(part_le1))), ". Site-years: ", n_txt, ". The x axis is truncated at ", X_CUT, "; ",
  beyond_txt, " site-years lie beyond it. Using the larger of the NT and DT u*-threshold uncertainties instead of their mean ",
  "raises the share at or below r = 1 for GPP and RECO from ", range_mean, "% to ", range_max,
  "%. For a normally distributed difference with standard deviation equal to the u*-threshold uncertainty, about 68% would ",
  "lie at or below r = 1.")
chk("caption_no_half_range", !grepl("half-range|half range", caption, ignore.case = TRUE))
writeLines(c(
  "FIGURE LEGEND -- fig06v6_ratio (EXPLORATORY CANDIDATE, Fig. 6 v6; not the paper's Fig. 6)",
  strrep("=", 60), "",
  "DRAFT CAPTION (for Dave to edit):", "", caption, "",
  "TECHNICAL NOTES (not caption text):",
  sprintf("- Lines: NEE black 1 pt; GPP Okabe-Ito green (%s) and RECO Okabe-Ito vermillion (%s), 0.75 pt; VUT solid, CUT dashed. Dotted grey line at r = 1, 0.5 pt.", OI_GREEN, OI_VERMILLION),
  sprintf("- Dots (filled, %.2f mm diameter as drawn): NEE black at y = %.4f (ECDF of NEE r at 1, i.e. share with r <= 1); GPP/RECO %s at y = %.4f, the median of the four ECDF values at r = 1 (%s).",
          mean(dot_d_mm), y_nee, DOT_GREY, y_part, paste(sprintf("%s %.4f", names(part_le1), part_le1), collapse = ", ")),
  "- No site-year has r exactly 1, so 'r <= 1' and v4/v5's 'r < 1' give identical shares.",
  "- QC: NEE line needs NEE_VUT_REF_QC >= 0.5 and NEE_CUT_REF_QC >= 0.5; GPP/RECO VUT lines NEE_VUT_REF_QC >= 0.5; GPP/RECO CUT lines NEE_CUT_REF_QC >= 0.5.",
  "- u*-threshold uncertainty: NEE (NEE_VUT_84 - NEE_VUT_16)/2; GPP/RECO, P = VUT or CUT, mean of (X_NT_P_84 - X_NT_P_16)/2 and (X_DT_P_84 - X_DT_P_16)/2.",
  paste0("- Per line (mean denominator): ", paste(sprintf("%s n = %s, r < 1 %.2f%%, median r %.3f; larger-of-two denominator r < 1 %.2f%%",
                                                         st$line, fmt_n(st$n), 100 * st$below_mean, st$med_mean, 100 * st$below_max), collapse = "; "), "."),
  "- '68%': share of abs(z) <= 1 for a standard normal (2 * pnorm(1) - 1 = 0.683), as in v3-v5.",
  "SNAPSHOT: fluxnet_shuttle_snapshot_20260920T102211.csv. Annual FLUXMET (DuckDB, read-only).",
  sprintf("DIMENSIONS: %s x %s mm; vector PDF (Quartz, embedded Helvetica) + 600 dpi PNG; white background.", W_MM, H_MM),
  paste0("SOURCE: ", SCRIPT, ".")),
  file.path(OUT_DIR, paste0(STEM, ".legend.txt")))
leg_txt <- paste(readLines(file.path(OUT_DIR, paste0(STEM, ".legend.txt"))), collapse = "\n")
chk("legend_txt_no_half_range", !grepl("half-range|half range", leg_txt, ignore.case = TRUE))
write_output_metadata(png_path, input_sources = INPUTS,
                      notes = paste("Exploratory Fig. 6 v6 ratio candidate (from v5): u*-threshold uncertainty terminology, two dots on r = 1",
                                    "(NEE; median of the four GPP/RECO lines), legend box reduced to the line key. Does not replace the paper's Fig. 6."))

writeLines(capture.output(sessionInfo()), "outputs/session_info.txt")
checks_path <- file.path(OUT_DIR, "fig06v6_checks.csv")
write_csv(tibble(check = names(CHECKS), passed = unlist(CHECKS), detail = unlist(CHECK_NOTES)), checks_path)
write_output_metadata(checks_path, input_sources = INPUTS, notes = "Checks for fig06v6_ratio.")
msg("Done. ", length(CHECKS), " checks, ", sum(!unlist(CHECKS)), " failed.")
