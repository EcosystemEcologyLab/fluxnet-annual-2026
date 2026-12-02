## NOTE (2026-12-02): the figures this script made are archived in
## SHUTTLE_MONITOR/figures/archive/2026-12-02/. Its output path is unchanged, so a
## rerun would write new copies to figures/townhall_candidates/.
##
## 04_townhall_A_versions.R -- versions of townhall candidate A
##
## Side project, NOT part of the paper pipeline. Builds on
## 03_townhall_candidates.R (whose outputs are left unchanged) and reads its
## step table, tables/townhall_step_components.csv, for the step labels.
## Same 12 listings as 02_growth.R (files named in tables/shuttle_growth.csv;
## read only); site-years per site = last_year - first_year + 1.
##
##   A2  site-years stacked by hub; the 2 April and 14 April labels merged into
##       one; y axis stops just above the latest total
##   A3  as A2, stacked by IGBP class (paper order and colours; each site's class
##       in the latest listing in which it appears)
##   A4  as A2, stacked by country (8 largest by site-years at the latest
##       listing + "Other"); country from the site_id prefix, UK -> GB
## plus contact_sheet_A_versions.png, all in figures/townhall_candidates/.
##
## Run from the repo root: Rscript SHUTTLE_MONITOR/code/04_townhall_A_versions.R

source("SHUTTLE_MONITOR/code/00_config.R")
suppressPackageStartupMessages(library(ggplot2))

OUT    <- file.path(SM_ROOT, "figures", "townhall_candidates")
SCRIPT <- "SHUTTLE_MONITOR/code/04_townhall_A_versions.R"
GROWTH <- file.path(SM_TABLES, "shuttle_growth.csv")
COMP   <- file.path(SM_TABLES, "townhall_step_components.csv")
HUBS   <- SM_EXPECTED_HUBS

## Style shared with 03_townhall_candidates.R (copied, not sourced, because 03
## writes the A-F candidates when run).
HUB_COLOURS <- c(AmeriFlux = "#0072B2", ICOS = "#E69F00", TERN = "#009E73")
PT_AXIS <- 18; PT_TEXT <- 16
GEOM_PT <- PT_TEXT / ggplot2::.pt
INK <- "#2B2B2B"; INK2 <- "#555555"
FIG_W <- 10; FIG_H <- 5.6
fmt_n <- function(v) format(v, big.mark = ",", scientific = FALSE, trim = TRUE)
day_text <- function(d) paste(as.integer(format(d, "%d")), format(d, "%B %Y"))
theme_townhall <- function() {
  theme_minimal(base_size = PT_TEXT) +
    theme(text = element_text(colour = INK, size = PT_TEXT),
          axis.text = element_text(size = PT_AXIS, colour = INK2),
          axis.title = element_text(size = PT_TEXT, colour = INK),
          legend.text = element_text(size = PT_TEXT), legend.title = element_blank(),
          panel.grid.minor = element_blank(), panel.grid.major.x = element_blank(),
          panel.grid.major.y = element_line(colour = "#E6E6E6", linewidth = 0.3),
          plot.background = element_rect(fill = "white", colour = NA),
          panel.background = element_rect(fill = "white", colour = NA))
}

## Paper IGBP order and colours, parsed (not sourced) from R/plot_constants.R.
igbp_env <- new.env()
for (e in parse("R/plot_constants.R")) {
  if (is.call(e) && identical(e[[1]], as.name("<-")) &&
      as.character(e[[2]]) %in% c("PAPER_IGBP_ORDER", "PAPER_IGBP_COLOURS")) eval(e, igbp_env)
}
IGBP_ORDER <- igbp_env$PAPER_IGBP_ORDER; IGBP_COLOURS <- igbp_env$PAPER_IGBP_COLOURS
stopifnot(length(IGBP_ORDER) == 15, all(IGBP_ORDER %in% names(IGBP_COLOURS)))

## Country colours: the dataviz skill's validated 8-slot categorical palette, in
## slot order from the bottom band up (adjacent pairs pass: worst CVD dE 11.8,
## normal-vision dE 20.5); "Other" is a neutral grey at the top.
COUNTRY_SLOTS <- c("#257de0", "#f47230", "#00b894", "#f2a600", "#ee7fac", "#008a17", "#6a4ce2", "#ec4647")
OTHER_GREY <- "#BDBDBD"
HAND_COUNTRY <- c(UK = "GB")

## ---- Listings ------------------------------------------------------------------
growth <- readr::read_csv(GROWTH, show_col_types = FALSE)
used <- growth |> dplyr::distinct(listing_date, listing_file) |> dplyr::arrange(listing_date)
DATES <- used$listing_date; FILES <- used$listing_file
stopifnot(length(FILES) == 12, !anyDuplicated(DATES))
L <- lapply(FILES, function(f) read_listing(f) |>
              dplyr::mutate(fy = as.integer(first_year), ly = as.integer(last_year), sy = ly - fy + 1L))
LATEST <- max(DATES)
long_sites <- dplyr::bind_rows(lapply(seq_along(L), function(i)
  L[[i]] |> dplyr::filter(data_hub %in% HUBS) |>
    dplyr::transmute(listing_date = DATES[i], k = i, site_id, data_hub, igbp, sy)))

## A's stacked totals (by hub), from the listings; must equal shuttle_growth.csv.
tot_hub <- long_sites |> dplyr::count(listing_date, data_hub, wt = sy, name = "value")
chk <- dplyr::inner_join(tot_hub, growth, by = c("listing_date", "data_hub"))
stopifnot(nrow(chk) == nrow(growth), all(chk$value == chk$n_site_years))
A_TOTALS <- growth |> dplyr::group_by(listing_date) |>
  dplyr::summarise(total = sum(n_site_years), .groups = "drop")

checks <- list()
record_check <- function(name, ok) {
  checks[[name]] <<- isTRUE(ok)
  if (!isTRUE(ok)) stop("Check failed: ", name, call. = FALSE)
}

## ---- Step labels from tables/townhall_step_components.csv --------------------------
comp <- readr::read_csv(COMP, show_col_types = FALSE,
                        col_types = readr::cols(.default = "c", n_sites = "i", d_sites = "i", d_site_years = "i")) |>
  dplyr::mutate(step_date = as.Date(step_date), previous_date = as.Date(previous_date))
## The step table must agree with the listings: per step and hub, its parts sum
## to the change in the hub's site-years and sites.
d_tot <- long_sites |> dplyr::group_by(listing_date, data_hub) |>
  dplyr::summarise(sy = sum(sy), n = dplyr::n(), .groups = "drop") |>
  dplyr::arrange(data_hub, listing_date) |> dplyr::group_by(data_hub) |>
  dplyr::mutate(d_sy = sy - dplyr::lag(sy), d_n = n - dplyr::lag(n)) |> dplyr::ungroup() |>
  dplyr::filter(!is.na(d_sy), d_sy != 0 | d_n != 0)
c_tot <- comp |> dplyr::group_by(step_date, data_hub) |>
  dplyr::summarise(d_sy = sum(d_site_years), d_n = sum(d_sites), .groups = "drop")
j <- dplyr::full_join(d_tot |> dplyr::select(step_date = listing_date, data_hub, d_sy, d_n), c_tot,
                      by = c("step_date", "data_hub"), suffix = c("_l", "_c"))
record_check("step_table_matches_listings", !anyNA(j) && all(j$d_sy_l == j$d_sy_c) && all(j$d_n_l == j$d_n_c))

## Same rule as A: a part is named if it involves >= 10 sites; otherwise the step's
## (at most 2) largest parts.
comp_phrase <- function(r) {
  s <- function(k) if (k == 1) "site" else "sites"
  switch(r$component,
    added    = sprintf("+%s %s %s", fmt_n(r$n_sites), r$data_hub, s(r$n_sites)),
    removed  = sprintf("−%s %s %s removed", fmt_n(r$n_sites), r$data_hub, s(r$n_sites)),
    extended = sprintf("%s %s %s extended\nto %s", fmt_n(r$n_sites), r$data_hub, s(r$n_sites),
                       paste(strsplit(r$new_last_years, ";")[[1]], collapse = " or ")),
    stop("unexpected named component ", r$component))
}
step_label <- function(s) {
  cc <- comp |> dplyr::filter(step_date == s) |>
    dplyr::mutate(w = abs(d_site_years)) |> dplyr::arrange(dplyr::desc(w), dplyr::desc(n_sites))
  named <- cc |> dplyr::filter(n_sites >= 10)
  if (nrow(named) == 0) named <- utils::head(cc, 2)
  paste(vapply(seq_len(nrow(named)), function(k) comp_phrase(named[k, ]), ""), collapse = "\n")
}
## A's six labelled steps were the six largest by |change in site-years|.
a_steps <- comp |> dplyr::group_by(step_date) |> dplyr::summarise(d = sum(d_site_years), .groups = "drop") |>
  dplyr::arrange(dplyr::desc(abs(d))) |> utils::head(6) |> dplyr::pull(step_date)
D_APR2 <- as.Date("2026-04-02"); D_APR14 <- as.Date("2026-04-14")
record_check("A_steps_include_2_and_14_April", all(c(D_APR2, D_APR14) %in% a_steps))
kept_steps <- sort(setdiff(a_steps, c(D_APR2, D_APR14)))

## Merged 2 + 14 April label: all sites added across the two steps, by hub.
merged_parts <- comp |> dplyr::filter(step_date %in% c(D_APR2, D_APR14))
merged_added <- merged_parts |> dplyr::filter(component == "added") |>
  dplyr::group_by(data_hub) |> dplyr::summarise(n = sum(n_sites), sy = sum(d_site_years), .groups = "drop") |>
  dplyr::arrange(dplyr::desc(n))
record_check("merged_steps_have_no_removals", !any(merged_parts$component == "removed"))
N_MERGED <- sum(merged_added$n)
hub_parts <- sprintf("%s %s", fmt_n(merged_added$n), merged_added$data_hub)
merged_text <- sprintf("+%s sites, 2 to 14 April:\n%s", fmt_n(N_MERGED), paste(hub_parts, collapse = ", "))

labels <- dplyr::bind_rows(
  tibble::tibble(step_date = D_APR14, text = merged_text),
  tibble::tibble(step_date = kept_steps, text = vapply(kept_steps, step_label, ""))) |>
  dplyr::left_join(A_TOTALS |> dplyr::rename(step_date = listing_date, y_dot = total), by = "step_date")
## Expected texts of the kept labels (as drawn in candidate A).
expected_kept <- c("+44 ICOS sites", "+35 AmeriFlux sites", "42 ICOS sites extended\nto 2025",
                   "56 ICOS sites extended\nto 2025 or 2026")
record_check("kept_labels_as_in_A", setequal(labels$text[labels$step_date != D_APR14], expected_kept))
record_check("merged_count_equals_site_count_change",
             N_MERGED == sum(growth$n_sites[growth$listing_date == D_APR14]) -
               sum(growth$n_sites[growth$listing_date == as.Date("2026-03-28")]))

## Label placement. Labels sit above the stacked area, as in candidate A, each
## joined to its dot by a vertical leader going up. Rows are fixed here (bottom
## row 1); their heights, and the y-axis limit, are computed further down from
## the measured label sizes. "r" = box to the right of the leader, "l" = to the left.
## "c" = box centred on the leader, which runs into the box from below. Row order
## follows from the leaders: a leader may only pass rows whose boxes do not span its
## date. In the narrowest panel (A4) the 1 June box (right) reaches past 1 September
## and a left-hand 1 September box would reach back past 1 June, so 1 September is
## centred and sits lowest.
ROWS <- tibble::tribble(
  ~step_date,             ~side, ~row,
  as.Date("2026-09-01"),  "c",   1,
  as.Date("2026-06-01"),  "r",   2,
  as.Date("2026-04-28"),  "r",   3,
  as.Date("2026-11-24"),  "l",   3,
  as.Date("2026-04-14"),  "r",   4)
labels <- dplyr::left_join(labels, ROWS, by = "step_date")
stopifnot(!anyNA(labels$row))

## ---- Shared plot builder ------------------------------------------------------------
step_frame <- function(d, levels) {      # d: listing_date, group, value
  d |> tidyr::complete(listing_date = DATES, group = levels, fill = list(value = 0L)) |>
    dplyr::mutate(group = factor(group, levels = levels)) |>
    dplyr::arrange(listing_date, group) |>
    dplyr::group_by(listing_date) |> dplyr::mutate(ymax = cumsum(value), ymin = ymax - value) |>
    dplyr::group_by(group) |> dplyr::arrange(listing_date, .by_group = TRUE) |>
    dplyr::reframe(
      x = as.Date(c(rbind(listing_date, dplyr::lead(listing_date, default = dplyr::last(listing_date))))[-(2 * dplyr::n())]),
      ymin = c(rbind(ymin, ymin))[-(2 * dplyr::n())],
      ymax = c(rbind(ymax, ymax))[-(2 * dplyr::n())],
      start = rep(c(TRUE, FALSE), dplyr::n())[-(2 * dplyr::n())])
}
X_LIM <- c(as.Date("2026-02-20"), as.Date("2026-12-31"))
X_OFF <- 2       # days between a leader and its label anchor

build_a <- function(d, levels, colours, legend = c("bottom", "right"), legend_reverse = FALSE, fill_labels = NULL,
                    lab_pos, y_top) {
  legend <- match.arg(legend)
  st <- step_frame(d, levels)
  totals <- d |> dplyr::group_by(listing_date) |> dplyr::summarise(total = sum(value), .groups = "drop")
  ends <- totals |> dplyr::filter(listing_date %in% range(listing_date)) |>
    dplyr::mutate(first = listing_date == min(listing_date), hj = ifelse(first, 1, 0),
                  x = listing_date + ifelse(first, -3, 3), label = fmt_n(total))
  lab <- lab_pos |> dplyr::mutate(x_txt = step_date + dplyr::case_when(side == "r" ~ X_OFF, side == "l" ~ -X_OFF, TRUE ~ 0),
                                  hj = dplyr::case_when(side == "r" ~ 0, side == "l" ~ 1, TRUE ~ 0.5))
  p <- ggplot() +
    geom_ribbon(data = st, aes(x, ymin = ymin, ymax = ymax, fill = group),
                colour = "white", linewidth = 0.35, outline.type = "upper") +
    geom_segment(data = lab, aes(x = step_date, xend = step_date, y = y_dot, yend = y_lab),
                 colour = INK, linewidth = 0.5) +
    geom_label(data = lab, aes(x = x_txt, y = y_lab, label = text, hjust = hj), vjust = 0.5,
               size = GEOM_PT, colour = INK, fill = "white", border.colour = NA,
               lineheight = 0.9, label.padding = unit(3, "pt"), label.r = unit(2, "pt")) +
    geom_point(data = totals, aes(listing_date, total), colour = INK, size = 2) +
    geom_text(data = ends, aes(x, total, label = label, hjust = hj), vjust = 0.5,
              size = GEOM_PT, colour = INK, fontface = "bold") +
    scale_fill_manual(values = colours, breaks = if (legend_reverse) rev(levels) else levels, name = NULL,
                      labels = if (is.null(fill_labels)) ggplot2::waiver() else fill_labels[if (legend_reverse) rev(levels) else levels]) +
    scale_x_date(limits = X_LIM, date_breaks = "2 months", date_labels = "%b", expand = expansion(0)) +
    scale_y_continuous(labels = fmt_n, limits = c(0, y_top), breaks = seq(0, 6000, 2000), expand = expansion(0)) +
    labs(x = NULL, y = "Site-years listed") +
    theme_townhall() +
    theme(plot.margin = margin(10, 14, 6, 8))
  p <- if (legend == "bottom") {
    p + theme(legend.position = "bottom", legend.key.size = unit(16, "pt"),
              legend.margin = margin(0, 0, 0, 0), legend.box.spacing = unit(4, "pt"))
  } else {
    p + guides(fill = guide_legend(ncol = 1)) +
      theme(legend.position = "right", legend.key.size = unit(13, "pt"), legend.key.spacing.y = unit(1, "pt"),
            legend.margin = margin(0, 0, 0, 2), legend.box.spacing = unit(6, "pt"))
  }
  list(p = p, st = st, totals = totals, ends = ends, levels = levels)
}

## Checks on a built version: stacked top = A's total at every listing; dots and
## end labels match; drawn labels are the A2 labels; the top dot fits under Y_TOP.
check_version <- function(V, nm) {
  b <- ggplot_build(V$p)
  top <- V$st |> dplyr::filter(start) |> dplyr::group_by(x) |> dplyr::summarise(t = max(ymax), .groups = "drop") |>
    dplyr::arrange(x)
  record_check(paste0(nm, "_stack_top_equals_A_total_every_listing"),
               identical(top$x, A_TOTALS$listing_date) && all(top$t == A_TOTALS$total))
  record_check(paste0(nm, "_group_sums_equal_A_total_every_listing"),
               all(V$totals$total == A_TOTALS$total[match(V$totals$listing_date, A_TOTALS$listing_date)]))
  pts <- b$data[[4]] |> dplyr::arrange(x)
  record_check(paste0(nm, "_dots_equal_A_totals"), isTRUE(all.equal(as.numeric(pts$y), as.numeric(A_TOTALS$total))))
  record_check(paste0(nm, "_labels_drawn"), setequal(b$data[[3]]$label, labels$text) && nrow(b$data[[3]]) == nrow(labels))
  record_check(paste0(nm, "_end_totals_drawn"), setequal(b$data[[5]]$label, fmt_n(A_TOTALS$total[c(1, nrow(A_TOTALS))])))
  record_check(paste0(nm, "_latest_total_under_y_top"), max(A_TOTALS$total) < Y_TOP)
  record_check(paste0(nm, "_labels_above_their_dots"), all(LAB$y_lab > LAB$y_dot))
  record_check(paste0(nm, "_labels_drawn_at_layout_positions"), {
    d3 <- b$data[[3]] |> dplyr::arrange(x); l3 <- LAB |> dplyr::mutate(x = as.numeric(step_date) + dplyr::case_when(side == "r" ~ X_OFF, side == "l" ~ -X_OFF, TRUE ~ 0)) |> dplyr::arrange(x)
    isTRUE(all.equal(as.numeric(d3$x), l3$x)) && isTRUE(all.equal(as.numeric(d3$y), l3$y_lab))
  })
}

save_fig <- function(p, base, inputs, legend_text, notes) {
  png_path <- sm_assert_writable(file.path(OUT, paste0(base, ".png")))
  pdf_path <- sm_assert_writable(file.path(OUT, paste0(base, ".pdf")))
  ggsave(png_path, p, width = FIG_W, height = FIG_H, dpi = 200, bg = "white")
  ## cairo_pdf is unavailable on this machine; Quartz PDF embeds Helvetica.
  grDevices::quartz(type = "pdf", file = pdf_path, width = FIG_W, height = FIG_H, bg = "white")
  print(p); invisible(grDevices::dev.off())
  writeLines(strwrap(legend_text, 100), sm_assert_writable(file.path(OUT, paste0(base, ".legend.txt"))))
  write_meta(png_path, unique(c(inputs, SCRIPT)), notes)
  png_path
}

common <- paste0(
  "Dots mark the ", length(FILES), " listings used (one per calendar day, the last file that day; the 12 April 2026 ",
  "listing, which has no AmeriFlux rows, is omitted, so 2 April is compared directly with 14 April); each listing's ",
  "value holds until the next (steps). Bold numbers are the totals at the first and latest listing. A site's site-years ",
  "are last_year - first_year + 1. Labels name what arrived at the largest steps (counts in ",
  "SHUTTLE_MONITOR/tables/townhall_step_components.csv): the 2 and 14 April steps share one label giving all sites added ",
  "across both (", fmt_n(N_MERGED), "), by hub; at the other steps a part is named if it involves at least 10 sites, and ",
  "'extended' means last_year increased. ")

## ---- Data for A3 (IGBP) and A4 (country) ------------------------------------------
latest_class <- long_sites |> dplyr::group_by(site_id) |> dplyr::filter(k == max(k)) |> dplyr::ungroup() |>
  dplyr::select(site_id, class = igbp)
stopifnot(all(latest_class$class %in% IGBP_ORDER))
tot_igbp <- long_sites |> dplyr::left_join(latest_class, by = "site_id") |>
  dplyr::count(listing_date, group = class, wt = sy, name = "value")
igbp_levels <- IGBP_ORDER[IGBP_ORDER %in% tot_igbp$group]
own_igbp <- long_sites |> dplyr::count(listing_date, igbp, wt = sy, name = "sy_own")
igbp_diff <- dplyr::full_join(own_igbp, tot_igbp, by = c("listing_date", "igbp" = "group")) |>
  dplyr::mutate(dplyr::across(c(sy_own, value), ~ tidyr::replace_na(.x, 0L))) |> dplyr::filter(sy_own != value)

prefix <- sub("-.*$", "", long_sites$site_id)
long_sites$country <- ifelse(prefix %in% names(HAND_COUNTRY), HAND_COUNTRY[prefix], prefix)
latest_country <- long_sites |> dplyr::filter(listing_date == LATEST) |>
  dplyr::count(country, wt = sy, name = "sy") |> dplyr::arrange(dplyr::desc(sy), country)
stopifnot(latest_country$sy[8] > latest_country$sy[9])       # no tie at the cut
TOP8 <- latest_country$country[1:8]
country_name <- countrycode::countrycode(TOP8, "iso2c", "country.name")
country_name[TOP8 == "US"] <- "United States"
COUNTRY_LABEL <- setNames(c(sprintf("%s", country_name), "Other countries"), c(TOP8, "Other"))
country_levels <- c(TOP8, "Other")                           # largest at the bottom, Other on top
COUNTRY_COLOURS <- setNames(c(COUNTRY_SLOTS, OTHER_GREY), country_levels)
tot_country <- long_sites |>
  dplyr::mutate(group = ifelse(country %in% TOP8, country, "Other")) |>
  dplyr::count(listing_date, group, wt = sy, name = "value")
other_n <- dplyr::n_distinct(long_sites$country[long_sites$listing_date == LATEST & !long_sites$country %in% TOP8])

VERSIONS <- list(
  A2 = list(d = tot_hub |> dplyr::rename(group = data_hub), levels = HUBS, colours = HUB_COLOURS,
            legend = "bottom", rev = FALSE, fill_labels = NULL),
  A3 = list(d = tot_igbp, levels = igbp_levels, colours = IGBP_COLOURS, legend = "right", rev = TRUE, fill_labels = NULL),
  A4 = list(d = tot_country, levels = country_levels, colours = COUNTRY_COLOURS, legend = "right", rev = TRUE,
            fill_labels = COUNTRY_LABEL))
build_version <- function(v, lab_pos, y_top) {
  V <- VERSIONS[[v]]
  build_a(V$d, V$levels, V$colours, V$legend, legend_reverse = V$rev, fill_labels = V$fill_labels,
          lab_pos = lab_pos, y_top = y_top)
}

## ---- Label geometry -------------------------------------------------------------------
## Sizes are measured on a null PDF device at the figure size (Helvetica). The
## PNG device's font metrics differ slightly, so text sizes get a 6% (width) and
## 4% (height) margin; label boxes add geom_label's 3 pt padding on each side.
PAD_IN <- 3 / 72; GAP_IN <- 0.08; DOT_R_IN <- 0.035
measure_text <- function(txt, bold = FALSE) {
  g <- grid::textGrob(txt, gp = grid::gpar(fontsize = PT_TEXT, lineheight = 0.9, fontface = if (bold) 2 else 1))
  c(w = grid::convertWidth(grid::grobWidth(g), "in", TRUE) * 1.06,
    h = grid::convertHeight(grid::grobHeight(g), "in", TRUE) * 1.04)
}
panel_inches <- function(p) {
  ## One panel with null (flexible) width and height: its size is the figure size
  ## minus every fixed row and column of the gtable (null units convert to 0).
  g <- ggplotGrob(p)
  stopifnot(sum(grepl("^panel", g$layout$name)) == 1)
  c(w = FIG_W - sum(grid::convertWidth(g$widths, "in", valueOnly = TRUE)),
    h = FIG_H - sum(grid::convertHeight(g$heights, "in", valueOnly = TRUE)))
}
grDevices::pdf(NULL, width = FIG_W, height = FIG_H)
lab0 <- labels |> dplyr::mutate(y_lab = y_dot + 1)
PANEL <- do.call(rbind, lapply(names(VERSIONS), function(v) panel_inches(build_version(v, lab0, 7000)$p)))
rownames(PANEL) <- names(VERSIONS)
TXT <- do.call(rbind, lapply(labels$text, measure_text))
END_TXT <- do.call(rbind, lapply(fmt_n(A_TOTALS$total[c(1, nrow(A_TOTALS))]), measure_text, bold = TRUE))
invisible(grDevices::dev.off())
labels$w_in <- TXT[, "w"] + 2 * PAD_IN; labels$h_in <- TXT[, "h"] + 2 * PAD_IN
X_DAYS <- as.numeric(diff(X_LIM))

## Highest stacked total over [x0, x1] (days); there is no area after the latest listing.
curve_top <- function(x0, x1) {
  t <- as.numeric(A_TOTALS$listing_date)
  if (x1 < min(t) || x0 > max(t)) return(0)
  max(c(utils::tail(A_TOTALS$total[t <= x0], 1), A_TOTALS$total[t >= x0 & t <= x1], 0))
}
## Label boxes in data units for given scales (days and site-years per inch).
boxes <- function(lab, dx, dy) {
  lab |> dplyr::mutate(
    s = as.numeric(step_date),
    x0 = dplyr::case_when(side == "r" ~ s + X_OFF - PAD_IN * dx,
                          side == "l" ~ s - X_OFF + PAD_IN * dx - w_in * dx,
                          TRUE ~ s - w_in * dx / 2),
    x1 = x0 + w_in * dx, y0 = y_lab - h_in * dy / 2, y1 = y_lab + h_in * dy / 2)
}
## Rows bottom-up: each row sits GAP_IN above the curve under its boxes and above
## the row below. Uses the largest box size over the three versions (the same
## positions are used in all of them).
layout_rows <- function(y_top) {
  dx <- max(X_DAYS / PANEL[, "w"]); dy <- max(y_top / PANEL[, "h"])
  lab <- labels; lab$y_lab <- NA_real_; prev_top <- -Inf
  for (r in sort(unique(lab$row))) {
    k <- which(lab$row == r)
    bx <- boxes(lab[k, ] |> dplyr::mutate(y_lab = 0), dx, dy)
    bottom <- max(vapply(seq_along(k), function(q) curve_top(bx$x0[q], bx$x1[q]), 0) + GAP_IN * dy, prev_top + GAP_IN * dy)
    lab$y_lab[k] <- bottom + lab$h_in[k] * dy / 2
    prev_top <- max(bottom + lab$h_in[k] * dy)
  }
  list(lab = lab, top = prev_top + GAP_IN * dy)
}
## Lowest y-axis limit (steps of 100 from 6,800) at which the top row fits.
for (Y_TOP in seq(6800, 30000, by = 100)) {
  LAY <- layout_rows(Y_TOP)
  if (LAY$top <= Y_TOP) break
}
LAB <- LAY$lab
message("Y-axis upper limit: ", fmt_n(Y_TOP))

## Geometry checks in each version's own scale: label boxes clear the stacked
## area, each other, the dots and both end totals; leaders start at their dot,
## go up, stay clear of the area and of the other boxes; boxes inside the panel.
rect_hit <- function(a, b) a[1] < b[2] && b[1] < a[2] && a[3] < b[4] && b[3] < a[4]   # x0,x1,y0,y1
check_geometry <- function(nm) {
  dx <- X_DAYS / PANEL[nm, "w"]; dy <- Y_TOP / PANEL[nm, "h"]
  bx <- boxes(LAB, dx, dy)
  R <- lapply(seq_len(nrow(bx)), function(q) c(bx$x0[q], bx$x1[q], bx$y0[q], bx$y1[q]))
  ends <- A_TOTALS[c(1, nrow(A_TOTALS)), ]
  E <- lapply(1:2, function(q) {
    x <- as.numeric(ends$listing_date[q]) + ifelse(q == 1, -3, 3); w <- END_TXT[q, "w"] * dx; h <- END_TXT[q, "h"] * dy
    c(if (q == 1) x - w else x, if (q == 1) x else x + w, ends$total[q] - h / 2, ends$total[q] + h / 2)
  })
  D <- lapply(seq_len(nrow(A_TOTALS)), function(q) {
    x <- as.numeric(A_TOTALS$listing_date[q]); y <- A_TOTALS$total[q]
    c(x - DOT_R_IN * dx, x + DOT_R_IN * dx, y - DOT_R_IN * dy, y + DOT_R_IN * dy)
  })
  n <- length(R); pairs <- utils::combn(n, 2)
  record_check(paste0(nm, "_boxes_clear_stacked_area"),
               all(vapply(seq_len(n), function(q) bx$y0[q] > curve_top(bx$x0[q], bx$x1[q]), TRUE)))
  record_check(paste0(nm, "_boxes_clear_each_other"), !any(apply(pairs, 2, function(pq) rect_hit(R[[pq[1]]], R[[pq[2]]]))))
  record_check(paste0(nm, "_boxes_clear_end_totals"), !any(vapply(R, function(r) rect_hit(r, E[[1]]) || rect_hit(r, E[[2]]), TRUE)))
  record_check(paste0(nm, "_boxes_clear_dots"), !any(vapply(R, function(r) any(vapply(D, function(d) rect_hit(r, d), TRUE)), TRUE)))
  record_check(paste0(nm, "_boxes_inside_panel"),
               all(bx$x0 >= as.numeric(X_LIM[1]) & bx$x1 <= as.numeric(X_LIM[2]) & bx$y1 <= Y_TOP))
  record_check(paste0(nm, "_leaders_go_up_from_dot_clear_of_area"),
               all(bx$y_lab > bx$y_dot) && all(vapply(bx$s, function(s) curve_top(s - 0.5, s + 0.5), 0) <= bx$y_dot))
  record_check(paste0(nm, "_leaders_clear_other_boxes"), !any(vapply(seq_len(n), function(q) any(vapply(setdiff(seq_len(n), q), function(o)
    bx$s[q] > R[[o]][1] && bx$s[q] < R[[o]][2] && bx$y_dot[q] < R[[o]][4] && bx$y_lab[q] > R[[o]][3], TRUE)), TRUE)))
  record_check(paste0(nm, "_leaders_clear_end_totals"), !any(vapply(seq_len(n), function(q) any(vapply(E, function(e)
    bx$s[q] > e[1] && bx$s[q] < e[2] && bx$y_dot[q] < e[4] && bx$y_lab[q] > e[3], TRUE)), TRUE)))
  bx |> dplyr::mutate(version = nm, clearance_above_area = y0 - mapply(curve_top, x0, x1))
}

## ---- Build, check and save A2, A3, A4 -----------------------------------------------------
GEOM <- list()
A2 <- build_version("A2", LAB, Y_TOP); A3 <- build_version("A3", LAB, Y_TOP); A4 <- build_version("A4", LAB, Y_TOP)
for (nm in names(VERSIONS)) { check_version(get(nm), nm); GEOM[[nm]] <- check_geometry(nm) }
record_check("A2_hub_bands_equal_shuttle_growth", {
  s <- A2$st |> dplyr::filter(start) |> dplyr::mutate(v = ymax - ymin)
  g <- growth |> dplyr::transmute(x = listing_date, group = data_hub, n_site_years)
  m <- dplyr::inner_join(s, g, by = c("x", "group")); nrow(m) == nrow(g) && all(m$v == m$n_site_years)
})
record_check("A4_top8_and_other_sum_to_latest_total",
             sum(latest_country$sy) == A_TOTALS$total[A_TOTALS$listing_date == LATEST])

lab_note <- paste0("Step labels sit above the stacked area, joined to their dots by vertical leaders; label rows and the ",
                   "y-axis limit (", fmt_n(Y_TOP), ") are computed from the measured label sizes.")
save_fig(A2$p, "cand_A2_siteyears_by_hub", c(FILES, GROWTH, COMP),
  paste0("Site-years listed on the FLUXNET Shuttle, stacked by hub (AmeriFlux, ICOS, TERN; data_hub field), ",
         day_text(min(DATES)), " to ", day_text(LATEST), ". ", common),
  notes = paste("Candidate A2: A with the 2 and 14 April labels merged.", lab_note))
save_fig(A3$p, "cand_A3_siteyears_by_igbp", c(FILES, GROWTH, COMP, "R/plot_constants.R"),
  paste0("Site-years listed on the FLUXNET Shuttle, stacked by IGBP class, ", day_text(min(DATES)), " to ",
         day_text(LATEST), ". Classes in the paper's IGBP order (ENF at the bottom) and colours (PAPER_IGBP_ORDER, ",
         "PAPER_IGBP_COLOURS, R/plot_constants.R); the legend lists the bands top to bottom. Each site is counted in its ",
         "IGBP class in the latest listing in which it appears, at every date. ", common),
  notes = paste("Candidate A3. IGBP order and colours parsed from R/plot_constants.R. Site class = igbp in the latest listing that includes the site.", lab_note))
save_fig(A4$p, "cand_A4_siteyears_by_country", c(FILES, GROWTH, COMP),
  paste0("Site-years listed on the FLUXNET Shuttle, stacked by country, ", day_text(min(DATES)), " to ",
         day_text(LATEST), ". The 8 countries with the most site-years in the latest listing (",
         paste(sprintf("%s %s", COUNTRY_LABEL[TOP8], fmt_n(latest_country$sy[1:8])), collapse = ", "),
         ") each have a band, largest at the bottom; all ", other_n, " other countries are combined in the grey band ",
         "'Other countries' at the top (", fmt_n(sum(latest_country$sy[-(1:8)])), " site-years at the latest listing). ",
         "Country from the ISO 3166-1 alpha-2 code in the site_id prefix ('UK' read as GB, United Kingdom). ", common),
  notes = paste("Candidate A4. Country colours: dataviz skill's validated 8-slot categorical palette in stack order (adjacent CVD dE >= 11.8); Other countries = #BDBDBD.", lab_note))

## ---- Contact sheet --------------------------------------------------------------------
cands <- c(A2 = "cand_A2_siteyears_by_hub", A3 = "cand_A3_siteyears_by_igbp", A4 = "cand_A4_siteyears_by_country")
cs_path <- sm_assert_writable(file.path(OUT, "contact_sheet_A_versions.png"))
grDevices::png(cs_path, width = 18, height = 4.0, units = "in", res = 120, bg = "white")
grid::grid.newpage()
grid::pushViewport(grid::viewport(layout = grid::grid.layout(1, 3)))
for (k in seq_along(cands)) {
  img <- png::readPNG(file.path(OUT, paste0(cands[[k]], ".png")))
  grid::pushViewport(grid::viewport(layout.pos.row = 1, layout.pos.col = k))
  ## Fit each thumbnail to the cell width (6 in), keeping the 10 x 5.6 aspect.
  th_w <- 6 * 0.96; th_h <- th_w * FIG_H / FIG_W
  grid::grid.raster(img, x = 0.5, y = 0.45, width = grid::unit(th_w, "in"), height = grid::unit(th_h, "in"))
  grid::grid.rect(x = 0.5, y = 0.45, width = grid::unit(th_w, "in"), height = grid::unit(th_h, "in"),
                  gp = grid::gpar(col = "#BBBBBB", fill = NA, lwd = 0.8))
  grid::grid.text(paste0(names(cands)[k], "  ", cands[[k]]), x = 0.03, y = 0.94, hjust = 0,
                  gp = grid::gpar(fontsize = 16, fontface = "bold", col = INK))
  grid::popViewport()
}
invisible(grDevices::dev.off())
write_meta(cs_path, c(file.path(OUT, paste0(cands, ".png")), SCRIPT), notes = "Contact sheet of candidate A versions A2-A4.")

## ---- Report helpers ----------------------------------------------------------------------
cat("\n==== CHECKS ====\n"); print(unlist(checks))
cat("\n==== LABELS ====\n"); for (k in seq_len(nrow(labels))) cat(format(labels$step_date[k]), "|", gsub("\n", " / ", labels$text[k]), "\n")
cat("\n==== LAYOUT ====\nY_TOP =", Y_TOP, "\n"); print(PANEL)
print(as.data.frame(dplyr::bind_rows(GEOM) |> dplyr::transmute(version, step = format(step_date), row, side, y_dot, y_lab = round(y_lab),
  x0 = format(as.Date(x0)), x1 = format(as.Date(x1)), y0 = round(y0), y1 = round(y1), clearance_above_area = round(clearance_above_area))))
cat("\n==== MERGED PARTS ====\n"); print(as.data.frame(merged_parts |> dplyr::select(step_date, data_hub, component, n_sites, d_sites, d_site_years)))
print(as.data.frame(merged_added))
cat("\n==== COUNTRIES (latest) ====\n"); print(as.data.frame(head(latest_country, 12)))
cat("Other countries:", other_n, " site-years:", sum(latest_country$sy[-(1:8)]), "\n")
cat("\n==== A4 bands at first listing ====\n"); print(as.data.frame(tot_country |> dplyr::filter(listing_date %in% range(listing_date))))
cat("\n==== A3 latest-class vs own-class differences ====\n"); print(as.data.frame(igbp_diff))
