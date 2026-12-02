## 06_townhall_G_ic.R -- IGBP and country versions of townhall candidates G1 and G3
##
## Side project, NOT part of the paper pipeline. Builds on 05_townhall_dario.R:
## its listings, AU-GWW carry-forward, step components, labels, label layout and
## checks are reused by evaluating the relevant sections of its source (05's
## save, contact-sheet and report sections are not run, so its outputs, and all
## other candidate files, are left unchanged).
##
##   G1i  G1 (sites added since 14 April, cumulative) stacked by IGBP class, paper
##        order and colours; each site's class from the latest listing it appears
##        in; legend lists only classes with at least one added site
##   G1c  G1 stacked by country: A4's 8 countries and colours + "Other countries";
##        legend lists only countries with at least one added site
##   G3i  G3 (site-years listed from 14 April, from 0) stacked by IGBP class as in A3
##   G3c  G3 stacked by country as in A4
## plus contact_sheet_G_ic.png, all in figures/agu26_townhall/ (OUT, set in 05;
## written to figures/townhall_candidates/ until 2026-12-02; contact_sheet_G_ic.png
## from that run is in figures/archive/2026-12-02/).
##
## Run from the repo root: Rscript SHUTTLE_MONITOR/code/06_townhall_G_ic.R

SRC05 <- readLines("SHUTTLE_MONITOR/code/05_townhall_dario.R")
sec <- function(from, to) {          # lines of 05 from the line matching `from` up to the line before `to`
  a <- grep(from, SRC05, fixed = TRUE)[1]; b <- grep(to, SRC05, fixed = TRUE)[1]
  stopifnot(!is.na(a), !is.na(b), b > a); SRC05[a:(b - 1)]
}
## Data, labels, plot builder and geometry from 05 (up to its layout loop).
eval(parse(text = sec(SRC05[1], "## Lowest y-axis limit (steps of a tenth")))
SCRIPT <- "SHUTTLE_MONITOR/code/06_townhall_G_ic.R"
G05 <- list(TOT = TOT, GROUPS = GROUPS, LABS = LABS)

## ---- Classes and countries (as in 04_townhall_A_versions.R) --------------------------
igbp_env <- new.env()
for (e in parse("R/plot_constants.R")) {
  if (is.call(e) && identical(e[[1]], as.name("<-")) &&
      as.character(e[[2]]) %in% c("PAPER_IGBP_ORDER", "PAPER_IGBP_COLOURS")) eval(e, igbp_env)
}
IGBP_ORDER <- igbp_env$PAPER_IGBP_ORDER; IGBP_COLOURS <- igbp_env$PAPER_IGBP_COLOURS
stopifnot(length(IGBP_ORDER) == 15, all(IGBP_ORDER %in% names(IGBP_COLOURS)))
COUNTRY_SLOTS <- c("#257de0", "#f47230", "#00b894", "#f2a600", "#ee7fac", "#008a17", "#6a4ce2", "#ec4647")
OTHER_GREY <- "#BDBDBD"; HAND_COUNTRY <- c(UK = "GB")
country_of <- function(id) { p <- sub("-.*$", "", id); ifelse(p %in% names(HAND_COUNTRY), HAND_COUNTRY[p], p) }

## IGBP class of each site: igbp in the latest listing (of all 12, as in A3) that includes it.
igbp_long <- dplyr::bind_rows(lapply(seq_along(L), function(i)
  L[[i]] |> dplyr::filter(data_hub %in% HUBS) |> dplyr::transmute(k = i, site_id, igbp)))
site_class <- igbp_long |> dplyr::group_by(site_id) |> dplyr::filter(k == max(k)) |> dplyr::ungroup() |>
  dplyr::select(site_id, class = igbp)
record_check("every_site_has_one_paper_IGBP_class",
             !anyDuplicated(site_class$site_id) && all(site_class$class %in% IGBP_ORDER) && all(ls_g$site_id %in% site_class$site_id))
record_check("AU-GWW_class_from_20_September",
             site_class$class[site_class$site_id == GWW] == igbp_long$igbp[igbp_long$site_id == GWW & igbp_long$k == match(GWW_LAST, DATES)])

## A4's 8 countries: most site-years in the latest listing as A4 read it (without
## the carry-forward), no tie at the cut; checked against A4's legend text.
a4_latest <- raw_sites |> dplyr::filter(listing_date == max(DATES)) |> dplyr::mutate(country = country_of(site_id)) |>
  dplyr::count(country, wt = sy, name = "sy") |> dplyr::arrange(dplyr::desc(sy), country)
stopifnot(a4_latest$sy[8] > a4_latest$sy[9])
TOP8 <- a4_latest$country[1:8]
country_name <- countrycode::countrycode(TOP8, "iso2c", "country.name"); country_name[TOP8 == "US"] <- "United States"
COUNTRY_LABEL <- setNames(c(country_name, "Other countries"), c(TOP8, "Other"))
COUNTRY_LEVELS <- c(TOP8, "Other"); COUNTRY_COLOURS <- setNames(c(COUNTRY_SLOTS, OTHER_GREY), COUNTRY_LEVELS)
a4_leg <- paste(readLines(file.path(SM_ROOT, "figures", "archive", "2026-12-02", "cand_A4_siteyears_by_country.legend.txt")),
                collapse = " ")   # A4 is archived
record_check("countries_and_order_as_in_A4", grepl(paste(sprintf("%s %s", COUNTRY_LABEL[TOP8], fmt_n(a4_latest$sy[1:8])),
                                                      collapse = ", "), a4_leg, fixed = TRUE))

ls_g <- ls_g |> dplyr::left_join(site_class, by = "site_id") |>
  dplyr::mutate(country = country_of(site_id), cgroup = ifelse(country %in% TOP8, country, "Other"))

## ---- Data for the four figures --------------------------------------------------------
new_g <- ls_g |> dplyr::filter(!site_id %in% sites_d0)
cnt <- function(d, col, wt = NULL) {
  out <- if (is.null(wt)) dplyr::count(d, listing_date, group = .data[[col]], name = "value")
         else dplyr::count(d, listing_date, group = .data[[col]], wt = .data[[wt]], name = "value")
  out
}
data_fig <- list(G1i = cnt(new_g, "class"), G1c = cnt(new_g, "cgroup"),
                 G3i = cnt(ls_g, "class", "sy"), G3c = cnt(ls_g, "cgroup", "sy"))
## Levels: G3i as in A3 (paper order, classes present in any of the 12 listings);
## G3c as in A4; G1i and G1c: only groups with at least one added site.
A3_LEVELS <- IGBP_ORDER[IGBP_ORDER %in% site_class$class[site_class$site_id %in% raw_sites$site_id]]
added_class <- unique(new_g$class); added_cgroup <- unique(new_g$cgroup)
LEVELS <- list(G1i = IGBP_ORDER[IGBP_ORDER %in% added_class], G1c = COUNTRY_LEVELS[COUNTRY_LEVELS %in% added_cgroup],
               G3i = A3_LEVELS, G3c = COUNTRY_LEVELS)
COLOURS <- list(G1i = IGBP_COLOURS, G1c = COUNTRY_COLOURS, G3i = IGBP_COLOURS, G3c = COUNTRY_COLOURS)
FILL_LABELS <- list(G1i = NULL, G1c = COUNTRY_LABEL, G3i = NULL, G3c = COUNTRY_LABEL)
PARENT <- c(G1i = "G1", G1c = "G1", G3i = "G3", G3c = "G3")
data_fig <- lapply(setNames(names(data_fig), names(data_fig)), function(g) data_fig[[g]] |>
  tidyr::complete(listing_date = GD, group = LEVELS[[g]], fill = list(value = 0L)) |> dplyr::arrange(listing_date, group))
record_check("all_groups_in_levels", all(vapply(names(data_fig), function(g) all(data_fig[[g]]$group %in% LEVELS[[g]]), TRUE)))
TOT <- lapply(data_fig, function(d) d |> dplyr::group_by(listing_date) |> dplyr::summarise(total = sum(value), .groups = "drop"))
for (g in names(TOT)) record_check(paste0(g, "_totals_equal_", PARENT[[g]], "_every_listing"),
  identical(TOT[[g]]$listing_date, G05$TOT[[PARENT[[g]]]]$listing_date) && all(TOT[[g]]$total == G05$TOT[[PARENT[[g]]]]$total))
record_check("G1i_G1c_legend_groups_all_have_added_sites",
             all(vapply(c("G1i", "G1c"), function(g) all(tapply(data_fig[[g]]$value[data_fig[[g]]$listing_date == LATEST],
                                                                  data_fig[[g]]$group[data_fig[[g]]$listing_date == LATEST], sum) > 0), TRUE)))

## Labels exactly as G1 and G3.
KIND <- c(G1i = "sites", G1c = "sites", G3i = "a2", G3c = "a2")
GROUPS <- list(G1i = G05$GROUPS$G1, G1c = G05$GROUPS$G1, G3i = G05$GROUPS$G3, G3c = G05$GROUPS$G3)
FIRST_TOTAL <- c(G1i = FALSE, G1c = FALSE, G3i = TRUE, G3c = TRUE)
Y_TITLE <- c(G1i = "Sites added since 14 April", G1c = "Sites added since 14 April",
             G3i = "Site-years listed", G3c = "Site-years listed")
LABS <- lapply(setNames(names(GROUPS), names(GROUPS)), function(g) measure_labels(labels_for(g)))
record_check("labels_same_text_as_G1_G3", all(vapply(names(LABS), function(g)
  identical(LABS[[g]]$text, G05$LABS[[PARENT[[g]]]]$text), TRUE)))

## ---- Plot builder: as 05's, with a right-hand one-column legend as in A3/A4 ----------
step_frame_lv <- function(d, levels) {
  d |> dplyr::mutate(group = factor(group, levels = levels)) |> dplyr::arrange(listing_date, group) |>
    dplyr::group_by(listing_date) |> dplyr::mutate(ymax = cumsum(value), ymin = ymax - value) |>
    dplyr::group_by(group) |> dplyr::arrange(listing_date, .by_group = TRUE) |>
    dplyr::reframe(
      x = as.Date(c(rbind(listing_date, dplyr::lead(listing_date, default = dplyr::last(listing_date))))[-(2 * dplyr::n())]),
      ymin = c(rbind(ymin, ymin))[-(2 * dplyr::n())],
      ymax = c(rbind(ymax, ymax))[-(2 * dplyr::n())],
      start = rep(c(TRUE, FALSE), dplyr::n())[-(2 * dplyr::n())])
}
build_g <- function(g, lab, y_top) {
  lv <- LEVELS[[g]]; st <- step_frame_lv(data_fig[[g]], lv); totals <- TOT[[g]]
  end <- totals |> dplyr::slice_tail(n = 1) |> dplyr::mutate(x = listing_date + 3, label = fmt_n(total))
  lab <- lab |> dplyr::select(-dplyr::any_of("steps")) |>
    dplyr::mutate(x_txt = step_date + dplyr::case_when(side == "r" ~ X_OFF, side == "l" ~ -X_OFF, TRUE ~ 0),
                  hj = dplyr::case_when(side == "r" ~ 0, side == "l" ~ 1, TRUE ~ 0.5), face = ifelse(bold, "bold", "plain"))
  brk <- rev(lv)                                      # legend top to bottom = bands top to bottom
  p <- ggplot() +
    geom_ribbon(data = st, aes(x, ymin = ymin, ymax = ymax, fill = group),
                colour = "white", linewidth = 0.35, outline.type = "upper") +
    geom_segment(data = lab, aes(x = step_date, xend = step_date, y = y_dot, yend = y_lab), colour = INK, linewidth = 0.5) +
    geom_label(data = lab, aes(x = x_txt, y = y_lab, label = text, hjust = hj, fontface = face), vjust = 0.5,
               size = GEOM_PT, colour = INK, fill = "white", border.colour = NA,
               lineheight = 0.9, label.padding = unit(3, "pt"), label.r = unit(2, "pt")) +
    geom_point(data = totals, aes(listing_date, total), colour = INK, size = 2) +
    geom_text(data = end, aes(x, total, label = label), hjust = 0, vjust = 0.5, size = GEOM_PT, colour = INK, fontface = "bold") +
    scale_fill_manual(values = COLOURS[[g]], breaks = brk, name = NULL,
                      labels = if (is.null(FILL_LABELS[[g]])) ggplot2::waiver() else FILL_LABELS[[g]][brk]) +
    scale_x_date(limits = X_LIM, breaks = X_BREAKS, date_labels = "%b", expand = expansion(0)) +
    scale_y_continuous(labels = fmt_n, limits = c(0, y_top), breaks = y_breaks(g, y_top), expand = expansion(0)) +
    coord_cartesian(clip = "off") +
    labs(x = NULL, y = Y_TITLE[[g]]) +
    guides(fill = guide_legend(ncol = 1)) +
    theme_townhall() +
    theme(plot.margin = margin(10, 14, 6, 8), legend.position = "right", legend.key.size = unit(13, "pt"),
          legend.key.spacing.y = unit(1, "pt"), legend.margin = margin(0, 0, 0, 2), legend.box.spacing = unit(6, "pt"))
  list(p = p, st = st, totals = totals, end = end)
}
END_TXT <- lapply(TOT, function(t) measure_text(fmt_n(dplyr::last(t$total)), bold = TRUE))

## ---- Layout (05's loop), checks (05's), save ----------------------------------------------
eval(parse(text = sec("## Lowest y-axis limit (steps of a tenth", "## ---- Label count checks")))
chk_src <- sec("## ---- Label count checks", "## ---- Legend text")
chk_src <- gsub('c("G1", "G4")', 'c("G1i", "G1c")', chk_src, fixed = TRUE)
chk_src <- gsub("G1_G4_label_counts_sum_to_change_in_sites", "G1i_G1c_label_counts_sum_to_change_in_sites", chk_src, fixed = TRUE)
chk_src <- gsub('"labels_cover_every_step_once"', '"ic_labels_cover_every_step_once"', chk_src, fixed = TRUE)
eval(parse(text = chk_src))
record_check("no_labels_merged", length(MERGES) == 0)

## ---- Legends -----------------------------------------------------------------------------
gww_text <- paste0(
  "AU-GWW (TERN) is absent from the 24 and 30 November 2026 listings because the Shuttle's TERN plugin skipped it ",
  "(metadata validation error in BadmSiteGeneralInfo: empty site_name), not because TERN withdrew it; in this figure it is ",
  "carried forward from its last listing (20 September 2026, ", GWW_ROW$fy, "-", GWW_ROW$ly, ", ", GWW_ROW$sy,
  " site-years, IGBP ", site_class$class[site_class$site_id == GWW], ") as still present on 24 and 30 November. ")
common <- paste0(
  "Dots mark the ", length(GD), " listings from 14 April 2026 to ", day_text(LATEST),
  " (one per calendar day, the last file that day); each listing's value holds until the next (steps). ",
  "A site's site-years are last_year - first_year + 1. ")
igbp_txt <- paste0("Classes in the paper's IGBP order (ENF at the bottom) and colours (PAPER_IGBP_ORDER, PAPER_IGBP_COLOURS, ",
                   "R/plot_constants.R); the legend lists the bands top to bottom. Each site is counted in its IGBP class in the ",
                   "latest listing in which it appears, at every date. ")
ctry_txt <- paste0("Countries as in candidate A4: the 8 countries with the most site-years in the 30 November 2026 listing (",
                   paste(COUNTRY_LABEL[TOP8], collapse = ", "), ") each have a colour; all other countries are combined in ",
                   "the grey 'Other countries'. Country from the ISO 3166-1 alpha-2 code in the site_id prefix ('UK' read as GB, ",
                   "United Kingdom); the legend lists the bands top to bottom. ")
g1_txt <- paste0("Sites added to the FLUXNET Shuttle since 14 April 2026, cumulative, from 0 on 14 April (as candidate G1). ",
                 "A site counts from the first listing that includes it if it was not in the 14 April listing. The total equals ",
                 "G1 at every listing (", fmt_n(dplyr::last(TOT$G1i$total)), " at the latest listing, the bold number). Labels as ",
                 "in G1: the sites added at every step at which sites were added, by hub. ")
g3_txt <- paste0("Site-years listed on the FLUXNET Shuttle, 14 April 2026 to ", day_text(LATEST), ", stacked from 0 (as candidate ",
                 "G3). The total equals G3 at every listing. Bold numbers are the totals at the 14 April listing (joined to its dot ",
                 "by a leader) and at the latest listing. Labels as in G3 (A2's labels after 14 April): a part is named if it ",
                 "involves at least 10 sites; 'extended' means last_year increased. ")
only_added <- function(g) paste0("Only the ", length(LEVELS[[g]]), " ", if (g == "G1i") "IGBP classes" else "country groups",
                                 " with at least one added site are shown. ")
legend_g <- list(
  G1i = paste0(sub("cumulative, ", "cumulative, stacked by IGBP class, ", g1_txt), igbp_txt, only_added("G1i"), common, gww_text),
  G1c = paste0(sub("cumulative, ", "cumulative, stacked by country, ", g1_txt), ctry_txt, only_added("G1c"), common, gww_text),
  G3i = paste0(sub("stacked from 0", "stacked by IGBP class from 0", g3_txt), igbp_txt, common, gww_text),
  G3c = paste0(sub("stacked from 0", "stacked by country from 0", g3_txt), ctry_txt, common, gww_text))
BASES <- c(G1i = "cand_G1i_sites_added_by_igbp", G1c = "cand_G1c_sites_added_by_country",
           G3i = "cand_G3i_siteyears_by_igbp_from_14apr", G3c = "cand_G3c_siteyears_by_country_from_14apr")

GEOM <- list()
for (g in names(LABS)) {
  V <- build_g(g, LAYOUT[[g]], YTOP[[g]])
  GEOM[[g]] <- check_fig(g, V)
  save_fig(V$p, BASES[[g]], c(FILES[DATES >= D0 | DATES == GWW_LAST], GROWTH, COMP, "R/plot_constants.R",
                              "SHUTTLE_MONITOR/code/05_townhall_dario.R"), legend_g[[g]],
           notes = paste0("Candidate ", g, ": ", PARENT[[g]], " stacked by ", if (grepl("i$", g)) "IGBP class" else "country",
                          ". AU-GWW carried forward from the 20 September 2026 listing into the 24 and 30 November listings ",
                          "(skipped by the Shuttle TERN plugin; see SHUTTLE_MONITOR/logs/shuttle_listall_20261130T111830.log). ",
                          "Labels and layout method from 05_townhall_dario.R; y-axis limit ", fmt_n(YTOP[[g]]), "."))
}

## ---- Contact sheet ---------------------------------------------------------------------------
cs_path <- sm_assert_writable(file.path(OUT, "contact_sheet_G_ic.png"))
grDevices::png(cs_path, width = 16, height = 9.8, units = "in", res = 120, bg = "white")
grid::grid.newpage()
grid::pushViewport(grid::viewport(layout = grid::grid.layout(2, 2)))
for (k in seq_along(BASES)) {
  img <- png::readPNG(file.path(OUT, paste0(BASES[[k]], ".png")))
  grid::pushViewport(grid::viewport(layout.pos.row = (k - 1) %/% 2 + 1, layout.pos.col = (k - 1) %% 2 + 1))
  th_w <- 8 * 0.94; th_h <- th_w * FIG_H / FIG_W
  grid::grid.raster(img, x = 0.5, y = 0.46, width = grid::unit(th_w, "in"), height = grid::unit(th_h, "in"))
  grid::grid.rect(x = 0.5, y = 0.46, width = grid::unit(th_w, "in"), height = grid::unit(th_h, "in"),
                  gp = grid::gpar(col = "#BBBBBB", fill = NA, lwd = 0.8))
  grid::grid.text(paste0(names(BASES)[k], "  ", BASES[[k]]), x = 0.03, y = 0.955, hjust = 0,
                  gp = grid::gpar(fontsize = 16, fontface = "bold", col = INK))
  grid::popViewport()
}
invisible(grDevices::dev.off())
write_meta(cs_path, c(file.path(OUT, paste0(BASES, ".png")), SCRIPT), notes = "Contact sheet of candidates G1i, G1c, G3i, G3c.")

## ---- Report helpers -------------------------------------------------------------------------
cat("\n==== CHECKS (", length(checks), ") ====\n"); print(unlist(checks)[!grepl("^G[1-4]_|^(AU-GWW|no_site|listings_|carry|step_table|parts_|no_removals|G1_G2|G2_|G3_labels)", names(checks))])
cat("all", length(checks), "checks TRUE:", all(unlist(checks)), "\n")
cat("\n==== ADDED SITES (new since 14 April, latest listing) by IGBP ====\n")
print(as.data.frame(new_g |> dplyr::filter(listing_date == LATEST) |> dplyr::count(class, data_hub) |>
  tidyr::pivot_wider(names_from = data_hub, values_from = n, values_fill = 0) |>
  dplyr::mutate(class = factor(class, IGBP_ORDER)) |> dplyr::arrange(class)))
cat("\n==== ADDED SITES by country ====\n")
print(as.data.frame(new_g |> dplyr::filter(listing_date == LATEST) |> dplyr::count(country, cgroup, data_hub) |>
  dplyr::arrange(dplyr::desc(n))))
print(as.data.frame(new_g |> dplyr::filter(listing_date == LATEST) |> dplyr::count(cgroup) |> dplyr::arrange(dplyr::desc(n))))
cat("\n==== G3 groups at 14 Apr and latest ====\n")
for (g in c("G3i", "G3c")) print(as.data.frame(data_fig[[g]] |> dplyr::filter(listing_date %in% c(D0, LATEST)) |>
  tidyr::pivot_wider(names_from = listing_date, values_from = value)))
cat("\n==== LEVELS ====\n"); str(LEVELS)
cat("\n==== LAYOUT ====\n"); print(YTOP); print(do.call(rbind, PANEL))
print(as.data.frame(dplyr::bind_rows(GEOM) |> dplyr::transmute(fig, step = format(step_date), text = gsub("\n", " / ", text),
  side, y_dot, y_lab = round(y_lab), clearance = round(clearance))))
