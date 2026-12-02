## scripts/poster_agu26_r5_nee_clip.R
## AGU26 poster, round 5 (logs/prompts/2026-12-02_agu26_poster_figures_round5.md):
## fig_poster_nee_by_igbp_r5 -- fig_poster_nee_by_igbp_r4 with the y axis clipped to
## -1,000 to +1,000 g C m-2 yr-1. Same size, data, colours and type sizes as r4.
##   - Boxes are computed from ALL sites (coord limits, not scale limits, so no
##     site is dropped from the statistics); checked equal to r4's box statistics.
##   - Sites inside the range: jittered dots as in r4.
##   - Sites outside the range: a small triangle just inside the axis edge at the
##     class position (up at the top for > +1,000, down at the bottom for < -1,000).
## Poster-only; reads the paper's site-median table; changes no paper output.
## The r4 files are not touched (this script writes only the _r5 files).
##
## Run from the repo root: Rscript scripts/poster_agu26_r5_nee_clip.R

## Setup and helpers (theme, drawn_text(), finish(), chk()) from the round-4 script,
## up to its step-4 section -- that part reads and defines only; it saves nothing.
SRC4 <- readLines("scripts/poster_agu26_r4_new_figures.R", encoding = "UTF-8")
stop4 <- grep("^## Step 4: site-median annual NEE by IGBP class", SRC4) - 2
stopifnot(length(stop4) == 1, stop4 > 50)
eval(parse(text = SRC4[1:stop4], encoding = "UTF-8"))
SCRIPT <- "scripts/poster_agu26_r5_nee_clip.R"
Y_LIM <- c(-1000, 1000)
## Triangles sit just OUTSIDE the panel edge (at the axis edge): sites with values
## just inside +/-1,000 exist, so a triangle inside the panel would sit on their
## dots, and the inward tick marks occupy the inside of the bottom edge.
TRI_SIZE <- 2.8
TRI_W_IN <- TRI_SIZE * .pt / 72   # triangle width (in), from its point size
TRI_GAP_IN <- 0.03                # gap between the panel edge and a triangle
TRI_STEP <- 0.22       # class units between neighbouring triangles
JIT <- position_jitter(width = 0.18, height = 0, seed = 20261202)

## ---- Data (as r4) -----------------------------------------------------------------
med <- read_csv(MEDIANS, show_col_types = FALSE)
med_meta <- jsonlite::fromJSON(paste0(MEDIANS, ".meta.json"))
nee_site <- med |> filter(!is.na(nep_median)) |>
  transmute(site_id, igbp = igbp_class, nee = -nep_median, source = nep_source)
lv <- PAPER_IGBP_ORDER[PAPER_IGBP_ORDER %in% nee_site$igbp]
nee_site <- nee_site |> mutate(igbp = factor(igbp, levels = lv))
chk("same_sites_as_r4", nrow(nee_site) == 656 && length(lv) == 15)
inside  <- nee_site |> filter(nee >= Y_LIM[1], nee <= Y_LIM[2])
clipped <- nee_site |> filter(nee < Y_LIM[1] | nee > Y_LIM[2]) |>
  mutate(dir = ifelse(nee > Y_LIM[2], "above", "below")) |>
  arrange(igbp, dir, nee) |>
  ## triangles of one class and edge spread evenly about the class centre, TRI_STEP apart
  group_by(igbp, dir) |> mutate(dx = (seq_len(dplyr::n()) - (dplyr::n() + 1) / 2) * TRI_STEP) |> ungroup()
msg("Round 5: ", nrow(inside), " sites inside +/-1,000; ", nrow(clipped), " clipped (",
    sum(clipped$dir == "above"), " above, ", sum(clipped$dir == "below"), " below)")

## Box statistics from ALL sites with r4's stat (geom_boxplot defaults, as in r4), then
## drawn with stat = "identity": box and median exactly as computed, whiskers cut
## at the axis edge (the panel is not clipped, so the edge triangles can sit outside it).
p4_ref <- ggplot(nee_site, aes(x = igbp, y = nee)) +
  geom_boxplot(aes(fill = igbp), outlier.shape = NA, width = 0.7) +
  scale_x_discrete(limits = lv)
box_stats <- ggplot_build(p4_ref)$data[[1]] |>
  transmute(igbp = factor(lv[x], levels = lv), ymin, lower, middle, upper, ymax,
            ymin_drawn = pmax(ymin, Y_LIM[1]), ymax_drawn = pmin(ymax, Y_LIM[2]))
box_layer <- function() geom_boxplot(data = box_stats, aes(x = igbp, ymin = ymin_drawn, lower = lower, middle = middle,
                                                         upper = upper, ymax = ymax_drawn, fill = igbp),
                                     stat = "identity", colour = "grey20", width = 0.7, alpha = 0.85,
                                     linewidth = nature_lwd(0.45 * AGU_POSTER_LINE_SCALE))
make_p5 <- function(tri_y) {
  cl <- clipped |> mutate(y_tri = ifelse(dir == "above", tri_y, -tri_y))
  ggplot() +
    geom_hline(yintercept = 0, colour = "grey25", linewidth = nature_lwd(0.45 * AGU_POSTER_LINE_SCALE)) +
    box_layer() +
    geom_point(data = inside, aes(x = igbp, y = nee), position = JIT, size = 1.6, alpha = 0.55, colour = "grey15", shape = 16) +
    geom_point(data = filter(cl, dir == "above"), aes(x = igbp, y = y_tri), position = position_nudge(x = filter(cl, dir == "above")$dx),
               shape = 24, size = TRI_SIZE, fill = "grey15", colour = "grey15", stroke = 0.6) +
    geom_point(data = filter(cl, dir == "below"), aes(x = igbp, y = y_tri), position = position_nudge(x = filter(cl, dir == "below")$dx),
               shape = 25, size = TRI_SIZE, fill = "grey15", colour = "grey15", stroke = 0.6) +
    scale_fill_manual(values = PAPER_IGBP_COLOURS[lv], guide = "none") +
    scale_x_discrete(limits = lv, guide = guide_axis(n.dodge = 2)) +
    scale_y_continuous(breaks = seq(-1000, 1000, 500), labels = function(x) mm(format(x, big.mark = ",", trim = TRUE)),
                       expand = expansion(0)) +
    coord_cartesian(ylim = Y_LIM, clip = "off") +   # coord limits: boxes use every site; clip off for the edge triangles
    labs(x = NULL, y = paste0("NEE (", UNIT_YR, ")\n\u2190 uptake   release \u2192")) +
    base_theme() +
    theme(axis.title.y = element_text(size = 32, lineheight = 0.95),
          ## room under the axis line for the triangles: tick labels start below them
          axis.text.x = element_text(margin = margin(t = (TRI_W_IN + 2 * TRI_GAP_IN + 0.05) * 72, unit = "pt")))
}
## The triangle centre in data units depends on the panel height: build once, measure, rebuild.
P_IN <- agu_poster_panel_size_in(make_p5(1050), W_IN, H_IN)
u_per_in <- diff(Y_LIM) / P_IN[["height"]]
TRI_Y <- Y_LIM[2] + (TRI_GAP_IN + TRI_W_IN / 2) * u_per_in
p5 <- make_p5(TRI_Y)
P_IN2 <- agu_poster_panel_size_in(p5, W_IN, H_IN)
clipped <- clipped |> mutate(y_tri = ifelse(dir == "above", TRI_Y, -TRI_Y))

## ---- Checks -------------------------------------------------------------------------
b5 <- ggplot_build(p5)
d5 <- b5$data[[2]][order(b5$data[[2]]$x), ]
chk("box_statistics_equal_r4", isTRUE(all.equal(d5$lower, box_stats$lower)) && isTRUE(all.equal(d5$middle, box_stats$middle)) &&
      isTRUE(all.equal(d5$upper, box_stats$upper)))
chk("whiskers_equal_r4_cut_at_axis_edge", isTRUE(all.equal(d5$ymin, pmax(box_stats$ymin, Y_LIM[1]))) &&
      isTRUE(all.equal(d5$ymax, pmin(box_stats$ymax, Y_LIM[2]))))
chk("box_quartiles_and_whiskers_from_all_sites_direct", {
  q <- nee_site |> group_by(igbp) |> summarise(
    lo = quantile(nee, 0.25), me = quantile(nee, 0.5), up = quantile(nee, 0.75),
    wlo = min(nee[nee >= lo - 1.5 * (up - lo)]), whi = max(nee[nee <= up + 1.5 * (up - lo)]), .groups = "drop")
  q <- q[match(lv, q$igbp), ]
  isTRUE(all.equal(unname(c(q$lo, q$me, q$up, q$wlo, q$whi)),
                   c(box_stats$lower, box_stats$middle, box_stats$upper, box_stats$ymin, box_stats$ymax)))
})
chk("boxes_inside_axis_range", all(box_stats$lower >= Y_LIM[1] & box_stats$upper <= Y_LIM[2]))
s5 <- box_stats
chk("box_medians_equal_class_medians_of_all_sites", {
  q <- nee_site |> group_by(igbp) |> summarise(m = median(nee), .groups = "drop")
  isTRUE(all.equal(s5$middle, q$m[match(lv, q$igbp)]))
})
n_tri <- nrow(b5$data[[4]]) + nrow(b5$data[[5]])
chk("triangles_equal_clipped_sites", n_tri == nrow(clipped))
chk("up_triangles_at_top_down_at_bottom", all(b5$data[[4]]$y == TRI_Y) && all(b5$data[[5]]$y == -TRI_Y) &&
      nrow(b5$data[[4]]) == sum(clipped$dir == "above") && nrow(b5$data[[5]]) == sum(clipped$dir == "below"))
chk("triangles_at_their_class", {
  xa <- round(as.numeric(b5$data[[4]]$x)); xb <- round(as.numeric(b5$data[[5]]$x))   # nudges are < 0.5
  message("triangle x (above): ", paste(xa, collapse = ","), " expected ", paste(sort(as.integer(clipped$igbp[clipped$dir == "above"])), collapse = ","),
          "; (below): ", paste(sort(xb), collapse = ","), " expected ", paste(sort(as.integer(clipped$igbp[clipped$dir == "below"])), collapse = ","))
  identical(as.integer(sort(xa)), sort(as.integer(clipped$igbp[clipped$dir == "above"]))) &&
    identical(as.integer(sort(xb)), sort(as.integer(clipped$igbp[clipped$dir == "below"])))
})
chk("dots_equal_inside_sites", isTRUE(all.equal(sort(b5$data[[3]]$y), sort(inside$nee))) && nrow(b5$data[[3]]) + n_tri == nrow(nee_site))
chk("every_dot_inside_axis", all(b5$data[[3]]$y >= Y_LIM[1] & b5$data[[3]]$y <= Y_LIM[2]))
CLASS_W_IN <- agu_poster_panel_size_in(p5, W_IN, H_IN)[["width"]] / (length(lv) + 1.2)   # discrete expansion 0.6 each side
message(sprintf("Triangle width %.3f in; spacing %.3f in (class width %.3f in)", TRI_W_IN, TRI_STEP * CLASS_W_IN, CLASS_W_IN))
chk("triangles_do_not_touch", TRI_STEP * CLASS_W_IN > TRI_W_IN)
## Triangles lie wholly outside the panel (no dot or inward tick can touch them) and
## above the first row of tick labels (by the axis-text margin set above).
tri_half_u <- 0.5 * TRI_W_IN * u_per_in
message(sprintf("Panel %.2f x %.2f in (rebuild %.2f in tall); triangle centre +/-%.1f, inner edge +/-%.1f, outer edge +/-%.1f; tick-label margin %.3f in",
                P_IN[["width"]], P_IN[["height"]], P_IN2[["height"]], TRI_Y, TRI_Y - tri_half_u, TRI_Y + tri_half_u, TRI_W_IN + 2 * TRI_GAP_IN))
chk("panel_height_unchanged_by_rebuild", abs(P_IN2[["height"]] - P_IN[["height"]]) < 1e-6)
chk("triangles_outside_panel", TRI_Y - tri_half_u > Y_LIM[2])
chk("triangles_above_tick_labels", (TRI_Y + tri_half_u - Y_LIM[2]) / u_per_in + 0.05 <= TRI_W_IN + 2 * TRI_GAP_IN + 0.05)
chk("no_dot_touches_a_triangle", max(abs(b5$data[[3]]$y)) <= Y_LIM[2] && TRI_Y - tri_half_u > Y_LIM[2])
chk("y_axis_is_pm_1000", identical(b5$layout$panel_params[[1]]$y.range, Y_LIM))
chk("box_colours_paper", identical(toupper(unique(b5$data[[2]]$fill)), toupper(unname(PAPER_IGBP_COLOURS[lv]))))
chk("no_numbers_drawn_outside_axes", !any(grepl("[0-9]", drawn_text(p5))))

## ---- Save -------------------------------------------------------------------------
clip_lines <- sprintf("  %s (%s): %s", clipped$site_id, clipped$igbp,
                      mm(formatC(clipped$nee, format = "f", digits = 1, big.mark = ",")))
s5_sizes <- finish(p5, "fig_poster_nee_by_igbp_r5", c(
  "FIGURE LEGEND -- fig_poster_nee_by_igbp_r5.png (AGU26 poster, round 5, 'what you get')", strrep("=", 60), "",
  "Not a numbered manuscript or SI figure. logs/prompts/2026-12-02_agu26_poster_figures_round5.md.",
  "Same as fig_poster_nee_by_igbp_r4 (kept on disk) with the y axis clipped to -1,000 to +1,000.", "",
  "Annual net ecosystem exchange (NEE) by IGBP class, one value per site: the median of the site's",
  "qualifying years, from the paper's site-median table (data/snapshots/site_flux_medians_shuttle.csv,",
  "nep_median with the sign reversed: NEE = -NEP). Each site uses NEE_VUT_REF, or NEE_CUT_REF if the",
  "site has no VUT QC values at all; a year qualifies when its annual NEE QC is at least",
  "QC_THRESHOLD_YY = 0.5. Negative NEE means net uptake by the ecosystem. Boxes: median and",
  "interquartile range per class, whiskers to 1.5 IQR, computed from ALL sites (including those",
  "outside the axis range; whiskers that reach beyond it are drawn only to the edge), in the paper's IGBP",
  "order and colours. Dots: sites within -1,000 to +1,000 (jittered sideways). Triangles: sites",
  "outside that range, drawn just outside the axis edge at their class (pointing up: above +1,000;",
  "pointing down: below -1,000), several in one class spread side by side, one triangle per site.",
  "Horizontal line at zero. No counts are printed in the figure.", "",
  sprintf("Sites: %d (%d inside the axis range, %d clipped: %d above, %d below).", nrow(nee_site), nrow(inside),
          nrow(clipped), sum(clipped$dir == "above"), sum(clipped$dir == "below")),
  "CLIPPED SITES (site (class): site-median NEE, g C m-2 yr-1):", clip_lines, "",
  "Box statistics checked equal to r4's (same data, same stat; computed from all sites).",
  paste0("Snapshot of the site-median table: ", med_meta$snapshot_csv, " (", med_meta$yy_product, ").")),
  inputs = c(MEDIANS, med_meta$snapshot_csv),
  notes = sprintf("AGU26 poster round 5: r4 with the y axis clipped to +/-1,000; %d clipped sites drawn as edge triangles; boxes from all %d sites.",
                  nrow(clipped), nrow(nee_site)))

cat("\n==== CHECKS ====\n"); print(unlist(CHECKS))
cat("\n==== CLIPPED ====\n"); print(as.data.frame(clipped |> select(site_id, igbp, nee, source, dir)))
cat("\n==== BOX STATS (r5, from all sites) ====\n"); print(as.data.frame(box_stats |> mutate(across(where(is.numeric), ~ round(.x, 1)))))
