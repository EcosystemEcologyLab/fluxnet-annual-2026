## figure_flux_comparison_combo.R
## Three-panel combination figure stacking the NEP, ET, and H FLUXNET2015-vs-
## Shuttle comparison plots vertically, for a single-column journal layout.
## Panel A = NEP, B = ET, C = H (top to bottom).
##
## Reads the same underlying comparison data as
## scripts/figure_flux_comparison_fluxnet2015_vs_shuttle.R — specifically its
## output table, data/snapshots/flux_comparison_fluxnet2015_vs_shuttle.csv
## (one row per IGBP class x flux, with fluxnet2015/shuttle median, sd, n,
## and the excluded flag), rather than recomputing per-class statistics from
## the raw per-site CSVs a second time. This guarantees the combo panels show
## exactly the same numbers as the standalone per-flux figures.
##
## Each panel keeps the same aesthetics as the standalone plots (1:1 dashed
## line, +/-1 SD error bars both directions, IGBP-coloured points, ggrepel
## class labels, four-sided inward ticks, no gridlines, equal x/y range with
## 10% padding per panel) but drops the per-panel caption in favour of one
## shared caption below panel C, and adds a bold A/B/C panel tag inside the
## top-left of each panel via patchwork.
##
## Output:
##   review/figures/flux_medians/fig_flux_comparison_combo_nep_et_h.png
##   (300 dpi, white background, 3.5 in wide single-column)

suppressPackageStartupMessages({
  library(dplyr)
  library(readr)
  library(ggplot2)
  library(ggrepel)
  library(patchwork)
})

source("R/plot_constants.R")
source("R/nature_format.R")
source("R/presentation_format.R")

## Plotmath axis labels (bquote(), below) embed R string literals; with
## fancy quotes on (R's interactive-session default), grid's plotmath
## renderer deparses those literals using curly Unicode quotes (U+201C/
## U+201D), which the base PDF device's PostScript Helvetica can't render
## either -- same class of mbcsToSbcs conversion-failure warning as the
## superscript-minus issue the plotmath switch was meant to fix. Off for
## this whole script, not just the labels, since it's a global option.
options(useFancyQuotes = FALSE)

msg <- function(...) message(format(Sys.time(), "[%Y-%m-%d %H:%M:%S]"), " ", ...)

# ---- Constants ----------------------------------------------------------------
CMP_CSV    <- "data/snapshots/flux_comparison_fluxnet2015_vs_shuttle.csv"
OUT_STEM   <- "review/figures/flux_medians/fig_flux_comparison_combo_nep_et_h"
FIG_WIDTH_MM  <- NATURE_WIDTH_SINGLE_MM   # 89mm, single-column
FIG_HEIGHT_MM <- 228                      # 3 roughly-square panels, no in-figure caption (moved to legend, 2026-10-02)

## Units as plotmath (not Unicode superscript-minus, e.g. "m⁻²"): base
## grDevices::pdf()'s PostScript Helvetica has no usable glyph for U+207B,
## confirmed by mbcsToSbcs conversion-failure warnings on the first Nature-
## format render (2026-10-02) -- same issue and fix as
## scripts/figure4_representativeness.R's own panel titles.
PANELS <- list(
  list(flux = "NEP", unit = quote("g C"~m^{-2}~yr^{-1}), tag = "a"),
  list(flux = "ET",  unit = quote(mm~yr^{-1}),        tag = "b"),
  list(flux = "H",   unit = quote(W~m^{-2}),          tag = "c")
)

## Exclusion note (task 2, 2026-10-02): moved out of the figure (no caption
## or explanatory text is drawn inside the figure itself) into
## fig_flux_comparison_combo_nep_et_h.legend.txt instead -- see that file's
## "CLASSIFICATION SCHEME AND EXCLUSIONS" section for the full statement
## this used to render as plot_annotation(caption = ...).

msg("=== FLUXNET2015 vs Shuttle: NEP/ET/H combo figure ===")

# ---- Load comparison table ------------------------------------------------------
msg("Loading: ", CMP_CSV)
cmp <- read_csv(CMP_CSV, show_col_types = FALSE)

# ---- Per-panel plot builder -----------------------------------------------------
## Builds the base theme directly from theme_classic() (2026-10-02) instead
## of R/plot_constants.R::fluxnet_theme() -- that function sets axis.title.x/
## .y to ggtext::element_markdown(), which ggplot2 cannot merge with a later
## plain element_text() override (`+` on two different element classes
## errors: "Only elements of the same class can be merged"), and which
## itself does not parse plotmath expression()/bquote() axis titles (treats
## them as literal deparsed text instead) -- both needed for this figure's
## superscript units. Reproduces fluxnet_theme()'s panel border/background/
## tick styling directly, without the ggtext dependency.
combo_theme <- function() {
  ggplot2::theme_classic(base_size = 8) +
    ggplot2::theme(
      panel.border        = ggplot2::element_rect(colour = "black", fill = NA, linewidth = 0.8),
      panel.background    = ggplot2::element_blank(),
      axis.text           = ggplot2::element_text(colour = "black"),
      axis.ticks          = ggplot2::element_line(colour = "black"),
      axis.ticks.length   = grid::unit(-4, "pt"),
      legend.position     = "none"
    ) +
    nature_theme()   # Nature format, 2026-10-02: all text 7pt, Helvetica
}

## `two_line_titles` (presentation mode only): the rotated y-axis title's
## rendered length (since rotated 90 degrees) maps to vertical space on the
## page. This figure's 3-panel vertical stack is tall and narrow even in the
## manuscript (89 x 228mm) -- fitted into the 12.3x6.5in presentation box at
## that same aspect ratio, each panel's row is physically NARROWER than the
## manuscript's own 89mm page width, so a single-line axis title at
## presentation scale overlaps the adjacent panel's title. `atop()` renders
## the title as two stacked plotmath lines instead of one, roughly halving
## the per-line rendered length. Manuscript (default FALSE) path is
## byte-for-byte unchanged -- every other aesthetic (point size, error bars,
## repel tuning, panel letter) is identical between both paths; only the
## axis-title line count differs, and only in presentation mode.
make_panel <- function(flux_code, unit_str, tag, two_line_titles = FALSE) {
  df <- cmp |> filter(flux == flux_code, !excluded)

  all_vals <- c(df$fluxnet2015_median - df$fluxnet2015_sd,
                df$fluxnet2015_median + df$fluxnet2015_sd,
                df$shuttle_median - df$shuttle_sd,
                df$shuttle_median + df$shuttle_sd,
                df$fluxnet2015_median, df$shuttle_median)
  all_vals <- all_vals[is.finite(all_vals)]
  rng  <- range(all_vals)
  pad  <- diff(rng) * 0.10
  lims <- c(rng[1] - pad, rng[2] + pad)

  p <- ggplot(df, aes(x = fluxnet2015_median, y = shuttle_median)) +
    geom_abline(slope = 1, intercept = 0, linetype = "dashed",
                colour = "grey70", linewidth = 0.4) +
    geom_errorbar(aes(xmin = fluxnet2015_median - fluxnet2015_sd,
                       xmax = fluxnet2015_median + fluxnet2015_sd),
                   orientation = "y", width = 0, colour = "black", linewidth = 0.25) +
    geom_errorbar(aes(ymin = shuttle_median - shuttle_sd,
                       ymax = shuttle_median + shuttle_sd),
                   width = 0, colour = "black", linewidth = 0.25) +
    geom_point(aes(fill = igbp_class), shape = 21, size = 2, colour = "black",
               stroke = 0.3) +
    ggrepel::geom_text_repel(aes(label = igbp_class), size = 2.2, colour = "black",
              seed = 42, min.segment.length = 0.3, segment.size = 0.2,
              segment.colour = "grey50", box.padding = 0.3, point.padding = 0.2) +
    scale_fill_paper_igbp() +
    scale_x_continuous(limits = lims, expand = expansion(mult = 0),
                        labels = nature_minus_labels(),
                        sec.axis = dup_axis(name = NULL, labels = NULL)) +
    scale_y_continuous(limits = lims, expand = expansion(mult = 0),
                        labels = nature_minus_labels(),
                        sec.axis = dup_axis(name = NULL, labels = NULL)) +
    labs(
      ## as.expression() is required -- labs() silently deparses a bare
      ## bquote() call object to a literal text string instead of rendering
      ## it as plotmath (confirmed by direct reproduction: without this, the
      ## axis showed the raw unparsed call text, e.g. literal quote marks
      ## and "^{-2}", not a superscript).
      x = if (two_line_titles) {
        as.expression(bquote(atop("FLUXNET2015 median" ~ .(flux_code), "± SD (" * .(unit_str) * ")")))
      } else {
        as.expression(bquote("FLUXNET2015 median" ~ .(flux_code) ~ "± SD (" * .(unit_str) * ")"))
      },
      y = if (two_line_titles) {
        as.expression(bquote(atop("FLUXNET Shuttle median" ~ .(flux_code), "± SD (" * .(unit_str) * ")")))
      } else {
        as.expression(bquote("FLUXNET Shuttle median" ~ .(flux_code) ~ "± SD (" * .(unit_str) * ")"))
      }
    ) +
    combo_theme()

  # Panel tag anchored to this panel's own plot area (-Inf/Inf + hjust/vjust),
  # not patchwork's plot-level tag (which is positioned relative to the full
  # subplot including axis text, and collided with the y-axis tick labels).
  # Lower-case, 8pt bold (Nature format, 2026-10-02 -- was uppercase 3.2mm
  # i.e. ~9.1pt, both non-compliant).
  p + panel_letter(tag, x = -Inf, y = Inf, hjust = -0.5, vjust = 1.6)
}

# ---- Build panels and stack ------------------------------------------------------
msg("Building panels: ", paste(vapply(PANELS, `[[`, "", "flux"), collapse = ", "))

panel_plots <- lapply(PANELS, function(p) {
  msg("  Panel ", p$tag, " (", p$flux, "): n=",
      sum(cmp$flux == p$flux & !cmp$excluded))
  make_panel(p$flux, p$unit, p$tag)
})

combo <- (panel_plots[[1]] / panel_plots[[2]] / panel_plots[[3]]) +
  plot_layout(heights = c(1, 1, 1))
# No plot_annotation(caption=...) (2026-10-02): the exclusion note moved out
# of the figure into fig_flux_comparison_combo_nep_et_h.legend.txt -- no
# caption or explanatory text is drawn inside the figure itself.

saved <- save_nature_figure(combo, OUT_STEM, width_mm = FIG_WIDTH_MM, height_mm = FIG_HEIGHT_MM)
msg("Saved: ", saved$png, " and ", saved$pdf, " (", FIG_WIDTH_MM, " x ", FIG_HEIGHT_MM, " mm, 600 dpi)")

# ---- Presentation mode (v2, 2026-10-13): one full-figure slide -----------------
## Talk-ready PNG of the complete NEP/ET/H combo, same layout/legend-free
## direct-label design/panel letters/colours as the manuscript figure, text/
## lines/points uniformly scaled up (R/presentation_format.R). Each panel is
## scaled individually, BEFORE composing, so the manuscript's own composition
## expression can be reused unchanged on the pre-scaled panels. Only runs
## when explicitly requested so the manuscript output above is unaffected by
## default.
presentation_mode <- identical(Sys.getenv("FLUXNET_PRESENTATION_MODE"), "1")
if (presentation_mode) {
  msg("--- Presentation mode: Figure 4 full-figure slide ---")
  PRES_SLIDE_DIR <- "review/figures/presentation_figures/slides"
  ## This figure's own aspect ratio (89 x 228mm, a tall 3-panel vertical
  ## stack) is far narrower than the 12.3x6.5in presentation box's own
  ## ratio. Fitting it at that exact aspect ratio via the box-fit helper
  ## (presentation_fit_dims(), height-capped at 6.5in) forces a canvas only
  ## 2.54in WIDE -- physically narrower than the manuscript's own print page
  ## width (89mm = 3.5in) -- while still asking for enlarged (2x) text. That
  ## combination (bigger text, smaller canvas) is self-contradictory and
  ## produced real overlapping/garbled axis titles when first tried (caught
  ## on visual QA, not merely "tight"). The fix used here: scale the CANVAS
  ## by the same factor as the text (so the slide is a uniform photographic
  ## enlargement of the manuscript page -- same relative proportions, same
  ## freedom from overlap the manuscript page already has), bypassing the
  ## 12.3x6.5in box for this one outlier figure rather than squeezing into
  ## it. The resulting slide is taller than the nominal box (height-only
  ## deviation, width stays a modest 7in) -- the same category of deviation
  ## already accepted for fig07_1 (that slide also exceeds 6.5in to keep
  ## text off the 12pt floor's wrong side intact rather than clip).
  ##
  ## FIG4_PRES_SCALE: the smallest multiplier that clears the 12pt floor on
  ## this figure's own smallest fixed element (the 2.2mm/6.26pt ggrepel
  ## IGBP-class label, smaller than the 7pt axis text): 12 / 6.26 = 1.92,
  ## rounded up to 2.0 (axis text/titles land at 14pt, panel letters 16pt).
  FIG4_PRES_SCALE <- 2.0
  pres_panels <- lapply(PANELS, function(p) {
    presentation_scale_ggplot(make_panel(p$flux, p$unit, p$tag, two_line_titles = TRUE), scale = FIG4_PRES_SCALE)
  })
  pres_combo <- (pres_panels[[1]] / pres_panels[[2]] / pres_panels[[3]]) +
    plot_layout(heights = c(1, 1, 1))
  pres_width_in  <- (FIG_WIDTH_MM  / 25.4) * FIG4_PRES_SCALE
  pres_height_in <- (FIG_HEIGHT_MM / 25.4) * FIG4_PRES_SCALE
  fs::dir_create(PRES_SLIDE_DIR)
  out <- file.path(PRES_SLIDE_DIR, "fig04_1_full.png")
  ggplot2::ggsave(out, pres_combo, width = pres_width_in, height = pres_height_in,
                   units = "in", dpi = PRESENTATION_DPI, device = ragg::agg_png, bg = "white")
  msg("  Saved presentation slide: ", out, " (", round(pres_width_in, 2), "x",
      round(pres_height_in, 2), "in, scale ", FIG4_PRES_SCALE, "x -- taller than the ",
      "12.3x6.5in box by design, see comment above)")
}

# ---- Poster mode (AGU26, round 2, 2026-11-30): panel (a) NEP only -------------
## Additive and env-var gated; nothing above changes. Same comparison table,
## same 10 plotted classes, same error bars, 1:1 line and IGBP fill as panel
## (a), drawn at print size (12 x 10 in). Class labels are placed by a
## deterministic search (not ggrepel) so their final boxes are known and can
## be checked for overlap after the build. Full task:
## logs/prompts/2026-11-30_agu26_poster_figures_round2.md.
poster_mode <- identical(Sys.getenv("FLUXNET_POSTER_MODE"), "1")
if (poster_mode) {
  msg("--- Poster mode: AGU26 Figure 4a (NEP) ---")
  source("R/poster_format.R")
  source("R/utils.R")
  POSTER_STEM <- "review/figures/poster_agu26/fig04a_poster_nep_continuity"
  W_IN <- 12; H_IN <- 10
  LABEL_PT <- 28
  POINT_SIZE <- 7; POINT_STROKE <- 0.9
  SNAPSHOT_FIG4 <- "data/snapshots/fluxnet_shuttle_snapshot_20260901T094522.csv"

  df <- cmp |> filter(flux == "NEP", !excluded)
  paper_a <- make_panel("NEP", PANELS[[1]]$unit, "a")
  lims <- paper_a$scales$get_scales("x")$limits

  unit_txt <- "(g C m⁻² yr⁻¹)"
  base <- ggplot(df, aes(x = fluxnet2015_median, y = shuttle_median)) +
    geom_abline(slope = 1, intercept = 0, linetype = "dashed", colour = "grey70",
                linewidth = 0.4 * AGU_POSTER_LINE_SCALE) +
    geom_errorbar(aes(xmin = fluxnet2015_median - fluxnet2015_sd,
                       xmax = fluxnet2015_median + fluxnet2015_sd),
                   orientation = "y", width = 0, colour = "black", linewidth = 0.25 * AGU_POSTER_LINE_SCALE) +
    geom_errorbar(aes(ymin = shuttle_median - shuttle_sd, ymax = shuttle_median + shuttle_sd),
                   width = 0, colour = "black", linewidth = 0.25 * AGU_POSTER_LINE_SCALE) +
    geom_point(aes(fill = igbp_class), shape = 21, size = POINT_SIZE, colour = "black", stroke = POINT_STROKE) +
    scale_fill_paper_igbp() +
    scale_x_continuous(limits = lims, expand = expansion(mult = 0), labels = nature_minus_labels(),
                        sec.axis = dup_axis(name = NULL, labels = NULL)) +
    scale_y_continuous(limits = lims, expand = expansion(mult = 0), labels = nature_minus_labels(),
                        sec.axis = dup_axis(name = NULL, labels = NULL)) +
    labs(x = paste0("FLUXNET2015 (comparison data)\nmedian NEP ± SD ", unit_txt),
         y = paste0("FLUXNET Shuttle snapshot\nmedian NEP ± SD ", unit_txt)) +
    agu_poster_theme(axis_title_pt = 34, tick_pt = 28) +
    theme(legend.position = "none", axis.title.y = element_text(margin = margin(r = 14)))

  ## ---- Geometry in inches on the panel ------------------------------------
  pdim <- agu_poster_panel_size_in(base, W_IN, H_IN)
  to_in_x <- function(x) (x - lims[1]) / diff(lims) * pdim[["width"]]
  to_in_y <- function(y) (y - lims[1]) / diff(lims) * pdim[["height"]]
  pts <- tibble::tibble(cls = df$igbp_class, x = to_in_x(df$fluxnet2015_median), y = to_in_y(df$shuttle_median))
  pt_r <- (POINT_SIZE * .pt + POINT_STROKE * .stroke / 2) / 72 / 2
  hbars <- tibble::tibble(y = to_in_y(df$shuttle_median),
                          x1 = to_in_x(df$fluxnet2015_median - df$fluxnet2015_sd),
                          x2 = to_in_x(df$fluxnet2015_median + df$fluxnet2015_sd))
  vbars <- tibble::tibble(x = to_in_x(df$fluxnet2015_median),
                          y1 = to_in_y(df$shuttle_median - df$shuttle_sd),
                          y2 = to_in_y(df$shuttle_median + df$shuttle_sd))
  PAD <- 0.07
  lab_w <- systemfonts::string_width(df$igbp_class, family = AGU_POSTER_FONT, size = LABEL_PT, res = 72) / 72
  lab_h <- LABEL_PT / 72 * 0.8

  rect_hits_circle <- function(r, cx, cy, rad) {
    nx <- pmax(r[1], pmin(cx, r[2])); ny <- pmax(r[3], pmin(cy, r[4]))
    any((nx - cx)^2 + (ny - cy)^2 < rad^2)
  }
  rect_hits_bars <- function(r) {
    any(hbars$y >= r[3] & hbars$y <= r[4] & pmax(hbars$x1, r[1]) <= pmin(hbars$x2, r[2])) ||
      any(vbars$x >= r[1] & vbars$x <= r[2] & pmax(vbars$y1, r[3]) <= pmin(vbars$y2, r[4]))
  }
  rect_hits_rect <- function(r, s) r[1] < s[2] && r[2] > s[1] && r[3] < s[4] && r[4] > s[3]
  seg_hits_rect <- function(x0, y0, x1, y1, r) {
    t <- seq(0, 1, length.out = 200)
    any(x0 + t * (x1 - x0) > r[1] & x0 + t * (x1 - x0) < r[2] & y0 + t * (y1 - y0) > r[3] & y0 + t * (y1 - y0) < r[4])
  }
  seg_hits_circle <- function(x0, y0, x1, y1, cx, cy, rad) {
    t <- seq(0, 1, length.out = 200)
    any(sqrt((x0 + t * (x1 - x0) - cx)^2 + (y0 + t * (y1 - y0) - cy)^2) < rad)
  }
  ## Point where the segment from the point centre to the box centre leaves the box.
  box_edge_toward <- function(px, py, cx, cy, hw, hh) {
    dx <- px - cx; dy <- py - cy
    s <- min(if (dx != 0) hw / abs(dx) else Inf, if (dy != 0) hh / abs(dy) else Inf)
    c(cx + dx * s, cy + dy * s)
  }
  segs_cross <- function(a, b) {
    orient <- function(p, q, r) sign((q[1] - p[1]) * (r[2] - p[2]) - (q[2] - p[2]) * (r[1] - p[1]))
    p1 <- a[1:2]; p2 <- a[3:4]; q1 <- b[1:2]; q2 <- b[3:4]
    orient(p1, p2, q1) * orient(p1, p2, q2) < 0 && orient(q1, q2, p1) * orient(q1, q2, p2) < 0
  }
  rect_of <- function(cx, cy, i, pad = PAD) c(cx - lab_w[i] / 2 - pad, cx + lab_w[i] / 2 + pad,
                                              cy - lab_h / 2 - pad, cy + lab_h / 2 + pad)
  ## Does the 1:1 line (y = x in data units) pass through the box?
  rect_hits_diag <- function(r) {
    xd <- lims[1] + c(r[1], r[2]) / pdim[["width"]] * diff(lims)
    yd <- lims[1] + c(r[3], r[4]) / pdim[["height"]] * diff(lims)
    max(xd) > min(yd) && min(xd) < max(yd)
  }

  valid_spot <- function(i, cx, cy, placed, avoid_diag) {
    r <- rect_of(cx, cy, i)
    if (r[1] < 0.05 || r[2] > pdim[["width"]] - 0.05 || r[3] < 0.05 || r[4] > pdim[["height"]] - 0.05) return(FALSE)
    if (rect_hits_circle(r, pts$x, pts$y, pt_r + 0.02)) return(FALSE)
    if (rect_hits_bars(r)) return(FALSE)
    if (avoid_diag && rect_hits_diag(r)) return(FALSE)
    for (s in placed) if (rect_hits_rect(r, s$rect)) return(FALSE)
    e <- box_edge_toward(pts$x[i], pts$y[i], cx, cy, lab_w[i] / 2 + PAD, lab_h / 2 + PAD)
    others <- setdiff(seq_len(nrow(pts)), i)
    for (j in others) if (seg_hits_circle(pts$x[i], pts$y[i], e[1], e[2], pts$x[j], pts$y[j], pt_r + 0.03)) return(FALSE)
    for (s in placed) if (seg_hits_rect(pts$x[i], pts$y[i], e[1], e[2], s$rect)) return(FALSE)
    for (s in placed) if (!is.null(s$seg) && seg_hits_rect(s$seg[1], s$seg[2], s$seg[3], s$seg[4], r)) return(FALSE)
    for (s in placed) if (!is.null(s$seg) && segs_cross(c(pts$x[i], pts$y[i], e), s$seg)) return(FALSE)
    TRUE
  }
  radii  <- seq(0.30, 5, by = 0.05)
  angles <- seq(0, 2 * pi, length.out = 49)[-49]
  first_ok <- function(i, placed, avoid_diag) {
    for (rr in radii) for (a in angles) {
      cx <- pts$x[i] + rr * cos(a); cy <- pts$y[i] + rr * sin(a)
      if (valid_spot(i, cx, cy, placed, avoid_diag)) return(c(cx, cy, rr))
    }
    NULL
  }
  ## Hardest labels first (largest free radius when placed alone).
  solo_r <- vapply(seq_len(nrow(pts)), function(i) { s <- first_ok(i, list(), TRUE); if (is.null(s)) Inf else s[3] }, numeric(1))
  placed <- list()
  for (i in order(-solo_r)) {
    s <- first_ok(i, placed, TRUE)
    used_diag <- FALSE
    if (is.null(s)) { s <- first_ok(i, placed, FALSE); used_diag <- TRUE }
    if (is.null(s)) stop("Poster Figure 4a: no clear label position for ", pts$cls[i], " -- not saving.", call. = FALSE)
    e <- box_edge_toward(pts$x[i], pts$y[i], s[1], s[2], lab_w[i] / 2 + PAD, lab_h / 2 + PAD)
    gap <- sqrt((e[1] - pts$x[i])^2 + (e[2] - pts$y[i])^2) - pt_r
    seg <- if (gap > 0.12) {
      u <- (e - c(pts$x[i], pts$y[i])) / sqrt(sum((e - c(pts$x[i], pts$y[i]))^2))
      c(pts$x[i] + u[1] * (pt_r + 0.03), pts$y[i] + u[2] * (pt_r + 0.03), e[1], e[2])
    } else NULL
    placed[[pts$cls[i]]] <- list(i = i, cx = s[1], cy = s[2], rect = rect_of(s[1], s[2], i), seg = seg,
                                 crosses_1to1 = used_diag)
  }

  from_in_x <- function(v) lims[1] + v / pdim[["width"]] * diff(lims)
  from_in_y <- function(v) lims[1] + v / pdim[["height"]] * diff(lims)
  lab_df <- dplyr::bind_rows(lapply(placed, function(s) tibble::tibble(
    igbp_class = pts$cls[s$i], lx = from_in_x(s$cx), ly = from_in_y(s$cy), crosses_1to1 = s$crosses_1to1)))
  seg_df <- dplyr::bind_rows(lapply(placed, function(s) if (is.null(s$seg)) NULL else tibble::tibble(
    igbp_class = pts$cls[s$i], x = from_in_x(s$seg[1]), y = from_in_y(s$seg[2]),
    xend = from_in_x(s$seg[3]), yend = from_in_y(s$seg[4]))))

  poster_4a <- base
  if (nrow(seg_df) > 0) {
    poster_4a <- poster_4a + geom_segment(data = seg_df, aes(x = x, y = y, xend = xend, yend = yend),
                                          inherit.aes = FALSE, colour = "grey35", linewidth = 0.2 * AGU_POSTER_LINE_SCALE * 1.5)
  }
  poster_4a <- poster_4a +
    geom_text(data = lab_df, aes(x = lx, y = ly, label = igbp_class), inherit.aes = FALSE,
              size = LABEL_PT, size.unit = "pt", family = AGU_POSTER_FONT, colour = "black")
  ## Points drawn last so leader lines never sit on top of a point.
  poster_4a$layers <- c(poster_4a$layers[-4], poster_4a$layers[4])

  ## ---- Checks: values, label geometry, text sizes ---------------------------
  val_pts <- agu_poster_same_layer_data(paper_a, poster_4a, 4, length(poster_4a$layers), c("x", "y", "fill"))
  val_hbar <- agu_poster_same_layer_data(paper_a, poster_4a, 2, 2, c("xmin", "xmax", "y"))
  val_vbar <- agu_poster_same_layer_data(paper_a, poster_4a, 3, 3, c("ymin", "ymax", "x"))
  ref <- readr::read_csv(CMP_CSV, show_col_types = FALSE) |> filter(flux == "NEP", !excluded)
  val_csv <- isTRUE(all.equal(
    arrange(df, igbp_class)[, c("igbp_class", "fluxnet2015_median", "fluxnet2015_sd", "shuttle_median", "shuttle_sd")],
    arrange(ref, igbp_class)[, c("igbp_class", "fluxnet2015_median", "fluxnet2015_sd", "shuttle_median", "shuttle_sd")],
    check.attributes = FALSE))
  msg("Poster 4a value checks vs paper panel (a): points=", val_pts, ", x error bars=", val_hbar,
      ", y error bars=", val_vbar, "; vs ", CMP_CSV, ": ", val_csv, " (", nrow(df), " classes: ",
      paste(sort(df$igbp_class), collapse = ", "), ")")

  ## Final label geometry, re-checked independently of the search.
  geo_rows <- lapply(placed, function(s) {
    i <- s$i; r0 <- rect_of(s$cx, s$cy, i, pad = 0)
    others <- Filter(function(o) o$i != i, placed)
    d_all <- sqrt((pts$x - s$cx)^2 + (pts$y - s$cy)^2)
    tibble::tibble(
      class = pts$cls[i],
      hits_point = rect_hits_circle(r0, pts$x, pts$y, pt_r),
      hits_errorbar = rect_hits_bars(r0),
      hits_label = any(vapply(others, function(o) rect_hits_rect(r0, rect_of(o$cx, o$cy, o$i, pad = 0)), logical(1))),
      leader = !is.null(s$seg),
      leader_crosses_leader = !is.null(s$seg) && any(vapply(others, function(o) !is.null(o$seg) && segs_cross(s$seg, o$seg), logical(1))),
      leader_hits_label = !is.null(s$seg) && any(vapply(others, function(o) seg_hits_rect(s$seg[1], s$seg[2], s$seg[3], s$seg[4], rect_of(o$cx, o$cy, o$i, pad = 0)), logical(1))),
      nearest_point_is_own = which.min(d_all) == i,
      dist_to_own_in = round(d_all[i], 2),
      crosses_1to1 = s$crosses_1to1
    )
  })
  geo <- dplyr::bind_rows(geo_rows)
  print(geo)
  label_ok <- !any(geo$hits_point | geo$hits_errorbar | geo$hits_label | geo$leader_crosses_leader | geo$leader_hits_label) &&
    all(geo$nearest_point_is_own | geo$leader)
  msg("Poster 4a label geometry: no overlaps and each label at its own point (or leader line) = ", label_ok)
  if (!label_ok) stop("Poster Figure 4a label geometry check FAILED -- not saving.", call. = FALSE)

  sizes_4a <- agu_poster_measure_by_role(poster_4a, W_IN, H_IN)
  size_summ_4a <- agu_poster_check_sizes(sizes_4a, "Poster Figure 4a")

  saved_4a <- save_agu_poster_figure(poster_4a, POSTER_STEM, width_in = W_IN, height_in = H_IN, pdf_device = "quartz")
  msg("Saved: ", saved_4a$png, ", ", saved_4a$pdf)

  writeLines(c(
    "FIGURE LEGEND -- fig04a_poster_nep_continuity.png (AGU26 poster version of Figure 4a)",
    strrep("=", 60), "",
    "Not a numbered manuscript or SI figure. Built for the AGU 2026 poster (10 December 2026);",
    "see logs/prompts/2026-11-30_agu26_poster_figures_round2.md.", "",
    "TITLE: Per-IGBP-class median net ecosystem production, FLUXNET2015 (comparison data) vs. the",
    "FLUXNET Shuttle snapshot (poster version of manuscript Figure 4, panel a).", "",
    "DESCRIPTION:",
    "Each point is one IGBP class: x = FLUXNET2015 median NEP, y = FLUXNET Shuttle median NEP",
    "(g C m-2 yr-1), error bars +/-1 SD of per-site medians within the class, dashed 1:1 line,",
    "points filled with the paper's IGBP palette (scale_fill_paper_igbp()). Each class is labelled",
    "directly with its IGBP code, with a grey leader line where the label sits away from its point;",
    "there is no colour legend. FLUXNET2015 is comparison data only, not primary data (CLAUDE.md",
    "Hard Rule 1), and is labelled as such on the x axis.",
    paste0("Classes shown (", nrow(df), "): ", paste(df$igbp_class, collapse = ", "),
           ". CVM (absent from FLUXNET2015) and CSH (n = 2 in FLUXNET2015) are excluded, as in the paper."), "",
    "SAME VALUES AS THE PAPER: points and both error-bar layers were compared with",
    "ggplot2::layer_data() against the paper's own panel (a) object (make_panel(\"NEP\")) and the",
    paste0("rows against ", CMP_CSV, ": points=", val_pts, ", x bars=", val_hbar, ", y bars=", val_vbar,
           ", table=", val_csv, "."), "",
    "DIFFERENCES FROM THE MANUSCRIPT PANEL: panel (a) only; 12 x 10 in print size; no panel",
    "letter; axis titles name the dataset on each axis; labels placed by a deterministic",
    "clear-space search instead of ggrepel; lines 3x the paper weight; larger points.",
    paste0("Measured text sizes (pt): ", paste(sprintf("%s %s-%s", size_summ_4a$role, size_summ_4a$min_pt, size_summ_4a$max_pt), collapse = "; "), "."), "",
    paste0("DATA: ", CMP_CSV, " (Shuttle side built from ", basename(SNAPSHOT_FIG4), ")."), "",
    "SOURCE: scripts/figure_flux_comparison_combo.R, FLUXNET_POSTER_MODE=1 block."
  ), paste0(POSTER_STEM, ".legend.txt"))

  write_output_metadata(
    saved_4a$png,
    input_sources = c(CMP_CSV, SNAPSHOT_FIG4, "data/snapshots/site_flux_medians_shuttle.csv",
                      "data/snapshots/site_flux_medians_fluxnet2015.csv"),
    notes = paste0("AGU26 poster version of Figure 4 panel (a), NEP only; not a manuscript/SI figure. ",
                   "Snapshot: ", SNAPSHOT_FIG4, " (the pin used by the paper's Figure 4 tables). FLUXNET2015 ",
                   "is comparison data (Hard Rule 1). Value checks vs paper panel: points=", val_pts,
                   ", x bars=", val_hbar, ", y bars=", val_vbar, ", table=", val_csv,
                   ". Label geometry check passed. 12x10in. See .legend.txt.")
  )
  msg("--- Poster mode: Figure 4a done ---")
}

msg("\n=== Combo figure complete ===")
