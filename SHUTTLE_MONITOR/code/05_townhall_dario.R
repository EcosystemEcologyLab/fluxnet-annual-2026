## 05_townhall_dario.R -- townhall candidates G1-G4, revised after Dario's comments
##
## Side project, NOT part of the paper pipeline. Builds on 04_townhall_A_versions.R
## (whose outputs, and all other candidate files, are left unchanged). Same 12
## listings as 02_growth.R (files named in tables/shuttle_growth.csv; read only);
## site-years per site = last_year - first_year + 1; same hub colours and slide
## style as A2; step labels above the curve, joined to their dots by leaders.
##
## AU-GWW is absent from the 24 and 30 November 2026 listings because the
## Shuttle's TERN plugin skipped it (metadata validation error in
## BadmSiteGeneralInfo), not because TERN withdrew it. In these figures only it
## is carried forward from its last listing (20 September 2026) into the later
## listings. shuttle_events.csv and the other tables are not changed.
##
##   G1  sites added since 14 April 2026, cumulative, stacked by hub, from 0;
##       every step where sites were added is labelled ("+2 ICOS sites")
##   G2  as G1 for site-years added since 14 April (new sites, extended records
##       and first_year changes); labels in A2's wording, every changed step
##   G3  A2 (site-years stacked by hub from 0) with the axis starting on 14 April
##       and no merged April label
##   G4  as G3 for sites, with G1's labels
## plus contact_sheet_G.png, all in figures/agu26_townhall/ (written to
## figures/townhall_candidates/ until 2026-12-02; those first outputs are now in
## figures/agu26_townhall/, and contact_sheet_G.png in figures/archive/2026-12-02/).
##
## Run from the repo root: Rscript SHUTTLE_MONITOR/code/05_townhall_dario.R

source("SHUTTLE_MONITOR/code/00_config.R")
suppressPackageStartupMessages(library(ggplot2))

OUT    <- file.path(SM_ROOT, "figures", "agu26_townhall")
SCRIPT <- "SHUTTLE_MONITOR/code/05_townhall_dario.R"
GROWTH <- file.path(SM_TABLES, "shuttle_growth.csv")
COMP   <- file.path(SM_TABLES, "townhall_step_components.csv")
HUBS   <- SM_EXPECTED_HUBS
D0     <- as.Date("2026-04-14")           # the G figures start here
GWW    <- "AU-GWW"; GWW_LAST <- as.Date("2026-09-20")

## Style as in 04_townhall_A_versions.R (copied, not sourced, because 04 writes
## its candidates when run).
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

checks <- list()
record_check <- function(name, ok) {
  checks[[name]] <<- isTRUE(ok)
  if (!isTRUE(ok)) stop("Check failed: ", name, call. = FALSE)
}

## ---- Listings, with AU-GWW carried forward ---------------------------------------
growth <- readr::read_csv(GROWTH, show_col_types = FALSE)
used <- growth |> dplyr::distinct(listing_date, listing_file) |> dplyr::arrange(listing_date)
DATES <- used$listing_date; FILES <- used$listing_file
stopifnot(length(FILES) == 12, !anyDuplicated(DATES))
L <- lapply(FILES, function(f) read_listing(f) |>
              dplyr::mutate(fy = as.integer(first_year), ly = as.integer(last_year), sy = ly - fy + 1L))
raw_sites <- dplyr::bind_rows(lapply(seq_along(L), function(i)
  L[[i]] |> dplyr::filter(data_hub %in% HUBS) |>
    dplyr::transmute(listing_date = DATES[i], site_id, data_hub, fy, ly, sy)))

gww_in <- raw_sites |> dplyr::filter(site_id == GWW)
record_check("AU-GWW_last_listed_20_September", max(gww_in$listing_date) == GWW_LAST)
GWW_MISSING <- DATES[DATES > GWW_LAST]
record_check("AU-GWW_absent_from_24_and_30_November",
             identical(GWW_MISSING, as.Date(c("2026-11-24", "2026-11-30"))) &&
               !any(gww_in$listing_date %in% GWW_MISSING))
GWW_ROW <- gww_in |> dplyr::filter(listing_date == GWW_LAST)
record_check("AU-GWW_carried_record_is_TERN", nrow(GWW_ROW) == 1 && GWW_ROW$data_hub == "TERN")
long_sites <- dplyr::bind_rows(raw_sites,
                               dplyr::bind_rows(lapply(GWW_MISSING, function(d) GWW_ROW |> dplyr::mutate(listing_date = d)))) |>
  dplyr::arrange(listing_date, data_hub, site_id)
record_check("no_site_changes_hub", all(dplyr::count(dplyr::distinct(long_sites, site_id, data_hub), site_id)$n == 1))

## Only the 14 April listing and later are used in G1-G4.
GD <- DATES[DATES >= D0]; LATEST <- max(GD)
ls_g <- long_sites |> dplyr::filter(listing_date >= D0)
by_hub <- ls_g |> dplyr::group_by(listing_date, data_hub) |>
  dplyr::summarise(n = dplyr::n(), sy = sum(sy), .groups = "drop")
## Without the carry-forward these must equal shuttle_growth.csv.
raw_hub <- raw_sites |> dplyr::count(listing_date, data_hub, wt = sy, name = "sy") |>
  dplyr::left_join(raw_sites |> dplyr::count(listing_date, data_hub, name = "n"), by = c("listing_date", "data_hub"))
chk <- dplyr::inner_join(raw_hub, growth, by = c("listing_date", "data_hub"))
record_check("listings_equal_shuttle_growth", nrow(chk) == nrow(growth) &&
               all(chk$sy == chk$n_site_years) && all(chk$n == chk$n_sites))
record_check("carry_forward_adds_one_TERN_site_and_its_site_years_only", {
  d <- dplyr::inner_join(by_hub, raw_hub, by = c("listing_date", "data_hub"), suffix = c("", "_raw")) |>
    dplyr::mutate(dn = n - n_raw, dsy = sy - sy_raw)
  all(d$dn[d$listing_date %in% GWW_MISSING & d$data_hub == "TERN"] == 1) &&
    all(d$dsy[d$listing_date %in% GWW_MISSING & d$data_hub == "TERN"] == GWW_ROW$sy) &&
    sum(abs(d$dn)) == length(GWW_MISSING) && sum(abs(d$dsy)) == length(GWW_MISSING) * GWW_ROW$sy
})

## ---- Step components, from the listings (carry-forward applied) -------------------------
## added / removed sites; for sites in both listings, the change in last_year
## ("extended" if it rose) and in first_year (earlier / later), as in
## tables/townhall_step_components.csv.
step_parts <- function(k) {
  a <- ls_g |> dplyr::filter(listing_date == GD[k - 1]); b <- ls_g |> dplyr::filter(listing_date == GD[k])
  add <- dplyr::anti_join(b, a, by = "site_id") |> dplyr::mutate(component = "added", d_site_years = sy, d_sites = 1L)
  rem <- dplyr::anti_join(a, b, by = "site_id") |> dplyr::mutate(component = "removed", d_site_years = -sy, d_sites = -1L)
  both <- dplyr::inner_join(a, b, by = c("site_id", "data_hub"), suffix = c("_a", "_b"))
  ext <- both |> dplyr::filter(ly_b != ly_a) |>
    dplyr::mutate(component = as.character(ifelse(ly_b > ly_a, "extended", "shortened")), d_site_years = ly_b - ly_a, d_sites = 0L, ly = ly_b)
  fyc <- both |> dplyr::filter(fy_b != fy_a) |>
    dplyr::mutate(component = as.character(ifelse(fy_b < fy_a, "earlier_first_year", "later_first_year")), d_site_years = fy_a - fy_b, d_sites = 0L)
  dplyr::bind_rows(add, rem, ext, fyc) |>
    dplyr::transmute(step_date = GD[k], previous_date = GD[k - 1], data_hub, component, site_id, d_site_years, d_sites, ly)
}
parts_site <- dplyr::bind_rows(lapply(seq_along(GD)[-1], step_parts))
parts <- parts_site |> dplyr::group_by(step_date, previous_date, data_hub, component) |>
  dplyr::summarise(n_sites = dplyr::n(), d_sites = sum(d_sites), d_site_years = sum(d_site_years),
                   new_last_years = paste(sort(unique(stats::na.omit(ly))), collapse = ";"), .groups = "drop")
## They must equal the step table written by 03 (built from the listings without
## the carry-forward) once its single AU-GWW removal row is dropped.
comp <- readr::read_csv(COMP, show_col_types = FALSE,
                        col_types = readr::cols(.default = "c", n_sites = "i", d_sites = "i", d_site_years = "i")) |>
  dplyr::mutate(step_date = as.Date(step_date))
comp_g <- comp |> dplyr::filter(step_date > D0)
gww_comp <- comp_g |> dplyr::filter(grepl(GWW, sites))
record_check("step_table_has_one_AU-GWW_row_a_24_November_removal",
             nrow(gww_comp) == 1 && gww_comp$component == "removed" && gww_comp$step_date == as.Date("2026-11-24") &&
               gww_comp$sites == GWW && gww_comp$d_site_years == -GWW_ROW$sy)
record_check("parts_equal_step_table_without_AU-GWW_removal", {
  m <- dplyr::full_join(parts, comp_g |> dplyr::filter(!grepl(GWW, sites)),
                        by = c("step_date", "data_hub", "component"), suffix = c("", "_t"))
  !anyNA(m$n_sites) && !anyNA(m$n_sites_t) && all(m$n_sites == m$n_sites_t) && all(m$d_sites == m$d_sites_t) &&
    all(m$d_site_years == m$d_site_years_t) &&
    all(ifelse(m$component == "extended", m$new_last_years == m$new_last_years_t, TRUE))
})
record_check("no_removals_or_shortenings_after_14_April", !any(parts$component %in% c("removed", "shortened")))

## ---- Data for each figure -----------------------------------------------------------------
base <- by_hub |> dplyr::filter(listing_date == D0) |> dplyr::select(data_hub, n0 = n, sy0 = sy)
sites_d0 <- ls_g$site_id[ls_g$listing_date == D0]
new_sites <- ls_g |> dplyr::filter(!site_id %in% sites_d0) |> dplyr::count(listing_date, data_hub, name = "value")
data_fig <- list(
  G1 = new_sites |> dplyr::rename(group = data_hub),
  G2 = by_hub |> dplyr::left_join(base, by = "data_hub") |> dplyr::transmute(listing_date, group = data_hub, value = sy - sy0),
  G3 = by_hub |> dplyr::transmute(listing_date, group = data_hub, value = sy),
  G4 = by_hub |> dplyr::transmute(listing_date, group = data_hub, value = n))
data_fig <- lapply(data_fig, function(d) d |>
  tidyr::complete(listing_date = GD, group = HUBS, fill = list(value = 0L)) |> dplyr::arrange(listing_date, group))
TOT <- lapply(data_fig, function(d) d |> dplyr::group_by(listing_date) |>
  dplyr::summarise(total = sum(value), .groups = "drop"))

change_sites <- sum(by_hub$n[by_hub$listing_date == LATEST]) - sum(by_hub$n[by_hub$listing_date == D0])
change_sy    <- sum(by_hub$sy[by_hub$listing_date == LATEST]) - sum(by_hub$sy[by_hub$listing_date == D0])
record_check("G1_latest_total_equals_change_in_sites_from_14_April",
             dplyr::last(TOT$G1$total) == change_sites)
record_check("G2_latest_total_equals_change_in_site_years_from_14_April",
             dplyr::last(TOT$G2$total) == change_sy)
record_check("G1_new_sites_equal_change_in_sites_every_listing_and_hub", {
  d <- data_fig$G1 |> dplyr::left_join(by_hub, by = c("listing_date", "group" = "data_hub")) |>
    dplyr::left_join(base, by = c("group" = "data_hub")); all(d$value == d$n - d$n0)
})
record_check("G1_G2_start_at_0_on_14_April", all(data_fig$G1$value[data_fig$G1$listing_date == D0] == 0) &&
               all(data_fig$G2$value[data_fig$G2$listing_date == D0] == 0))
record_check("G2_cumulative_equals_sum_of_parts", {
  cp <- parts |> dplyr::group_by(step_date) |> dplyr::summarise(d = sum(d_site_years), .groups = "drop")
  all(cumsum(c(0, cp$d[match(GD[-1], cp$step_date)] |> tidyr::replace_na(0))) == TOT$G2$total)
})
record_check("G1_G2_never_decrease", all(diff(TOT$G1$total) >= 0) && all(diff(TOT$G2$total) >= 0))

## ---- Labels -----------------------------------------------------------------------------------
## A label covers one step, or (if merged, see the layout section) several
## consecutive labelled steps, and is drawn at the last of them. Its text lists,
## per hub, the sites added (G1, G4) or the sites added and extended (G2) over
## those steps, in A2's wording; a merged label starts with its date range.
s_ <- function(k) if (k == 1) "site" else "sites"
phrase <- function(component, n, hub, years) switch(component,
  added    = sprintf("+%s %s %s", fmt_n(n), hub, s_(n)),
  extended = sprintf("%s %s %s extended\nto %s", fmt_n(n), hub, s_(n), paste(strsplit(years, ";")[[1]], collapse = " or ")))
range_text <- function(d) {
  d <- sort(d); a <- min(d); b <- max(d)
  if (format(a, "%m") == format(b, "%m")) sprintf("%d to %d %s:", as.integer(format(a, "%d")), as.integer(format(b, "%d")), format(b, "%B"))
  else sprintf("%d %s to %d %s:", as.integer(format(a, "%d")), format(a, "%B"), as.integer(format(b, "%d")), format(b, "%B"))
}
group_text <- function(steps, kind) {
  comps <- if (kind == "sites") "added" else c("added", "extended")
  agg <- parts_site |> dplyr::filter(step_date %in% steps, component %in% comps) |>
    dplyr::group_by(data_hub, component) |>
    dplyr::summarise(n = dplyr::n_distinct(site_id), dsy = sum(d_site_years),
                     years = paste(sort(unique(stats::na.omit(ly))), collapse = ";"), .groups = "drop")
  agg <- if (kind == "sites") dplyr::arrange(agg, dplyr::desc(n), data_hub) else dplyr::arrange(agg, dplyr::desc(abs(dsy)), dplyr::desc(n))
  txt <- paste(mapply(phrase, agg$component, agg$n, agg$data_hub, agg$years), collapse = "\n")
  if (length(steps) > 1) paste0(range_text(steps), "\n", txt) else txt
}
## G1, G4: every step with sites added. G2: every step whose site-years changed.
site_steps <- sort(unique(parts$step_date[parts$component == "added"]))
sy_steps <- TOT$G2 |> dplyr::mutate(d = total - dplyr::lag(total)) |> dplyr::filter(!is.na(d), d != 0) |> dplyr::pull(listing_date)
record_check("G2_every_changed_step_has_added_or_extended_sites",
             all(sy_steps %in% parts$step_date[parts$component %in% c("added", "extended")]))
## G3: A2's labels without the merged April one. Same rule as A/A2: the six
## largest steps by |change in site-years| over all 12 listings; a part is
## named if it involves >= 10 sites, else the step's (at most 2) largest parts.
comp_c <- comp |> dplyr::filter(!grepl(GWW, sites))
a_steps <- comp_c |> dplyr::group_by(step_date) |> dplyr::summarise(d = sum(d_site_years), .groups = "drop") |>
  dplyr::arrange(dplyr::desc(abs(d))) |> utils::head(6) |> dplyr::pull(step_date)
a2_kept <- sort(a_steps[a_steps > D0])
a2_label <- function(s) {
  cc <- comp_c |> dplyr::filter(step_date == s) |> dplyr::mutate(w = abs(d_site_years)) |>
    dplyr::arrange(dplyr::desc(w), dplyr::desc(n_sites))
  named <- cc |> dplyr::filter(n_sites >= 10); if (nrow(named) == 0) named <- utils::head(cc, 2)
  paste(mapply(phrase, named$component, named$n_sites, named$data_hub, named$new_last_years), collapse = "\n")
}
make_labels <- function(groups, kind) tibble::tibble(
  steps = groups, step_date = as.Date(vapply(groups, max, 0)), bold = FALSE,
  text = vapply(groups, function(st) if (kind == "a2") a2_label(st) else group_text(st, kind), ""))
KIND <- c(G1 = "sites", G2 = "sy", G3 = "a2", G4 = "sites")
GROUPS <- list(G1 = as.list(site_steps), G2 = as.list(sy_steps), G3 = as.list(a2_kept), G4 = as.list(site_steps))
record_check("G3_labels_are_A2_kept_labels", {
  l <- make_labels(GROUPS$G3, "a2")
  identical(l$step_date, as.Date(c("2026-04-28", "2026-06-01", "2026-09-01", "2026-11-24"))) &&
    setequal(l$text, c("+44 ICOS sites", "+35 AmeriFlux sites", "42 ICOS sites extended\nto 2025",
                       "56 ICOS sites extended\nto 2025 or 2026"))
})
FIRST_TOTAL <- c(G1 = FALSE, G2 = FALSE, G3 = TRUE, G4 = TRUE)    # bold first total (with a leader) in G3, G4
labels_for <- function(g) {
  l <- make_labels(GROUPS[[g]], KIND[[g]])
  if (FIRST_TOTAL[[g]]) l <- dplyr::bind_rows(tibble::tibble(steps = list(D0), step_date = D0, bold = TRUE,
                                                            text = fmt_n(TOT[[g]]$total[1])), l)
  l |> dplyr::left_join(TOT[[g]] |> dplyr::rename(step_date = listing_date, y_dot = total), by = "step_date")
}

## Label counts, checked against the listings directly: for a label covering
## steps s1..sk, compare the listing before s1 with the listing at sk -- sites
## added per hub, and sites in both whose last_year rose (with the new years).
parse_label <- function(txt) {
  ln <- strsplit(gsub("extended\nto", "extended to", txt), "\n")[[1]]; ln <- ln[!grepl(":$", ln)]
  m <- regmatches(ln, regexec("^(\\+?)([0-9,]+) (AmeriFlux|ICOS|TERN) sites? ?(extended to (.*))?$", ln))
  stopifnot(all(lengths(m) > 0))
  tibble::tibble(component = ifelse(vapply(m, `[`, "", 2) == "+", "added", "extended"),
                 n_sites = as.integer(gsub(",", "", vapply(m, `[`, "", 3))), data_hub = vapply(m, `[`, "", 4),
                 years = gsub(" or ", ";", vapply(m, `[`, "", 6)))
}
direct_counts <- function(steps) {
  prev <- max(GD[GD < min(steps)]); last <- max(steps)
  a <- ls_g |> dplyr::filter(listing_date == prev); b <- ls_g |> dplyr::filter(listing_date == last)
  add <- dplyr::anti_join(b, a, by = "site_id") |> dplyr::count(data_hub, name = "n_sites") |>
    dplyr::mutate(component = "added", years = "")
  ext <- dplyr::inner_join(a, b, by = c("site_id", "data_hub"), suffix = c("_a", "_b")) |> dplyr::filter(ly_b > ly_a) |>
    dplyr::group_by(data_hub) |>
    dplyr::summarise(n_sites = dplyr::n(), years = paste(sort(unique(ly_b)), collapse = ";"), .groups = "drop") |>
    dplyr::mutate(component = "extended")
  dplyr::bind_rows(add, ext)
}
check_label_counts <- function(lab, kind) all(vapply(which(!lab$bold), function(k) {
  p <- parse_label(lab$text[k]); d <- direct_counts(lab$steps[[k]])
  if (kind == "sites") d <- d |> dplyr::filter(component == "added")
  m <- dplyr::inner_join(p, d, by = c("data_hub", "component"), suffix = c("", "_d"))
  ok <- nrow(m) == nrow(p) && all(m$n_sites == m$n_sites_d) && all(ifelse(m$component == "extended", m$years == m$years_d, TRUE))
  if (kind != "a2") ok <- ok && nrow(p) == nrow(d)    # every hub part is named
  ok
}, TRUE))

## ---- Plot builder ----------------------------------------------------------------------
X_LIM <- c(D0, as.Date("2026-12-31")); X_DAYS <- as.numeric(diff(X_LIM))
X_BREAKS <- seq(as.Date("2026-05-01"), as.Date("2026-12-01"), by = "month")
X_OFF <- 2                                   # days between a leader and its label anchor
step_frame <- function(d) {
  d |> dplyr::mutate(group = factor(group, levels = HUBS)) |> dplyr::arrange(listing_date, group) |>
    dplyr::group_by(listing_date) |> dplyr::mutate(ymax = cumsum(value), ymin = ymax - value) |>
    dplyr::group_by(group) |> dplyr::arrange(listing_date, .by_group = TRUE) |>
    dplyr::reframe(
      x = as.Date(c(rbind(listing_date, dplyr::lead(listing_date, default = dplyr::last(listing_date))))[-(2 * dplyr::n())]),
      ymin = c(rbind(ymin, ymin))[-(2 * dplyr::n())],
      ymax = c(rbind(ymax, ymax))[-(2 * dplyr::n())],
      start = rep(c(TRUE, FALSE), dplyr::n())[-(2 * dplyr::n())])
}
y_breaks <- function(g, y_top) { b <- pretty(c(0, max(TOT[[g]]$total)), n = 4); b[b <= y_top] }
Y_TITLE <- c(G1 = "Sites added since 14 April", G2 = "Site-years added since 14 April",
             G3 = "Site-years listed", G4 = "Sites listed")
build_g <- function(g, lab, y_top) {
  st <- step_frame(data_fig[[g]]); totals <- TOT[[g]]
  end <- totals |> dplyr::slice_tail(n = 1) |> dplyr::mutate(x = listing_date + 3, label = fmt_n(total))
  lab <- lab |> dplyr::select(-dplyr::any_of("steps")) |> dplyr::mutate(x_txt = step_date + dplyr::case_when(side == "r" ~ X_OFF, side == "l" ~ -X_OFF, TRUE ~ 0),
                              hj = dplyr::case_when(side == "r" ~ 0, side == "l" ~ 1, TRUE ~ 0.5),
                              face = ifelse(bold, "bold", "plain"))
  p <- ggplot() +
    geom_ribbon(data = st, aes(x, ymin = ymin, ymax = ymax, fill = group),
                colour = "white", linewidth = 0.35, outline.type = "upper") +
    geom_segment(data = lab, aes(x = step_date, xend = step_date, y = y_dot, yend = y_lab), colour = INK, linewidth = 0.5) +
    geom_label(data = lab, aes(x = x_txt, y = y_lab, label = text, hjust = hj, fontface = face), vjust = 0.5,
               size = GEOM_PT, colour = INK, fill = "white", border.colour = NA,
               lineheight = 0.9, label.padding = unit(3, "pt"), label.r = unit(2, "pt")) +
    geom_point(data = totals, aes(listing_date, total), colour = INK, size = 2) +
    geom_text(data = end, aes(x, total, label = label), hjust = 0, vjust = 0.5, size = GEOM_PT, colour = INK, fontface = "bold") +
    scale_fill_manual(values = HUB_COLOURS, breaks = HUBS, name = NULL) +
    scale_x_date(limits = X_LIM, breaks = X_BREAKS, date_labels = "%b", expand = expansion(0)) +
    scale_y_continuous(labels = fmt_n, limits = c(0, y_top), breaks = y_breaks(g, y_top), expand = expansion(0)) +
    coord_cartesian(clip = "off") +
    labs(x = NULL, y = Y_TITLE[[g]]) +
    theme_townhall() +
    theme(plot.margin = margin(10, 14, 6, 8), legend.position = "bottom", legend.key.size = unit(16, "pt"),
          legend.margin = margin(0, 0, 0, 0), legend.box.spacing = unit(4, "pt"))
  list(p = p, st = st, totals = totals, end = end)
}

## ---- Label geometry (as in 04: sizes measured on a null PDF device, +6% / +4%) --------------
PAD_IN <- 3 / 72; GAP_IN <- 0.08; DOT_R_IN <- 0.035; LEADER_MIN_IN <- 0.15
measure_text <- function(txt, bold = FALSE) {
  gr <- grid::textGrob(txt, gp = grid::gpar(fontsize = PT_TEXT, lineheight = 0.9, fontface = if (bold) 2 else 1))
  c(w = grid::convertWidth(grid::grobWidth(gr), "in", TRUE) * 1.06,
    h = grid::convertHeight(grid::grobHeight(gr), "in", TRUE) * 1.04)
}
panel_inches <- function(p) {
  gt <- ggplotGrob(p); stopifnot(sum(grepl("^panel", gt$layout$name)) == 1)
  c(w = FIG_W - sum(grid::convertWidth(gt$widths, "in", valueOnly = TRUE)),
    h = FIG_H - sum(grid::convertHeight(gt$heights, "in", valueOnly = TRUE)))
}
grDevices::pdf(NULL, width = FIG_W, height = FIG_H)
measure_labels <- function(l) {
  sz <- do.call(rbind, Map(measure_text, l$text, l$bold))
  l$w_in <- sz[, "w"] + 2 * PAD_IN; l$h_in <- sz[, "h"] + 2 * PAD_IN; l
}
LABS <- lapply(setNames(names(GROUPS), names(GROUPS)), function(g) measure_labels(labels_for(g)))
END_TXT <- lapply(TOT, function(t) measure_text(fmt_n(dplyr::last(t$total)), bold = TRUE))
panel_for <- function(g, y_top) {
  l0 <- LABS[[g]] |> dplyr::mutate(side = "r", y_lab = y_dot + 1)
  panel_inches(build_g(g, l0, y_top)$p)
}

curve_top <- function(g, x0, x1) {           # highest stacked total over [x0, x1] (days)
  t <- as.numeric(TOT[[g]]$listing_date); v <- TOT[[g]]$total
  if (x1 < min(t) || x0 > max(t)) return(0)
  max(c(utils::tail(v[t <= x0], 1), v[t >= x0 & t <= x1], 0))
}
box_x <- function(s, side, w_in, dx) {
  x0 <- switch(side, r = s + X_OFF - PAD_IN * dx, l = s - X_OFF + PAD_IN * dx - w_in * dx, c = s - w_in * dx / 2)
  c(x0, x0 + w_in * dx)
}
rect_hit <- function(a, b) a[1] < b[2] && b[1] < a[2] && a[3] < b[4] && b[3] < a[4]   # x0,x1,y0,y1
seg_hits_rect <- function(x, y0, y1, r) x > r[1] && x < r[2] && y0 < r[4] && y1 > r[3]
obstacles <- function(g, dx, dy) {
  tt <- TOT[[g]]; e <- dplyr::last(tt)
  ex <- as.numeric(e$listing_date) + 3
  list(dots = lapply(seq_len(nrow(tt)), function(q) {
         x <- as.numeric(tt$listing_date[q]); y <- tt$total[q]
         c(x - DOT_R_IN * dx, x + DOT_R_IN * dx, y - DOT_R_IN * dy, y + DOT_R_IN * dy) }),
       end = c(ex, ex + END_TXT[[g]][["w"]] * dx, e$total - END_TXT[[g]][["h"]] * dy / 2, e$total + END_TXT[[g]][["h"]] * dy / 2))
}

## Placement for one choice of sides (r = box right of its leader, l = left,
## c = centred on it). A box whose x-range spans another label's leader must sit
## above that label, so labels are placed in an order that respects this (date
## order among the rest); a choice with a cycle is impossible. Each label then
## takes the lowest position at which its box clears the stacked area, the dots,
## the latest total and the boxes and leaders already placed, and its own leader
## clears the boxes already placed.
place_labels <- function(g, y_top, panel, sides) {
  dx <- X_DAYS / panel[["w"]]; dy <- y_top / panel[["h"]]; ob <- obstacles(g, dx, dy)
  lab <- LABS[[g]] |> dplyr::arrange(step_date); n <- nrow(lab)
  s_all <- as.numeric(lab$step_date)
  XR <- t(vapply(seq_len(n), function(q) box_x(s_all[q], sides[q], lab$w_in[q], dx), c(0, 0)))
  if (any(XR[, 1] < as.numeric(X_LIM[1]) | XR[, 2] > as.numeric(X_LIM[2]))) return(NULL)
  ## below[a, b]: label a must be placed below label b (b's box spans a's leader)
  below <- outer(seq_len(n), seq_len(n), function(a, b) s_all[a] > XR[b, 1] & s_all[a] < XR[b, 2] & a != b)
  ord <- integer(0); left <- seq_len(n)
  while (length(left)) {
    free <- left[vapply(left, function(b) !any(below[left, b] & left != b), TRUE)]
    if (!length(free)) return(NULL)
    ord <- c(ord, free[1]); left <- setdiff(left, free[1])
  }
  lab$side <- sides; lab$y_lab <- NA_real_; R <- list(); S <- list()
  for (q in ord) {
    s <- s_all[q]; h <- lab$h_in[q] * dy; xr <- XR[q, ]; placed <- FALSE
    floor_y <- max(curve_top(g, xr[1], xr[2]) + GAP_IN * dy, lab$y_dot[q] + LEADER_MIN_IN * dy)
    cand <- sort(unique(c(floor_y, vapply(c(R, list(ob$end), ob$dots), function(r) r[4] + GAP_IN * dy, 0))))
    for (bt in cand[cand >= floor_y]) {
      rr <- c(xr, bt, bt + h); grow <- rr + c(-1, 1, -1, 1) * GAP_IN * c(dx, dx, dy, dy) / 2
      if (rr[4] + GAP_IN * dy > y_top) break
      ok <- !any(vapply(R, function(r) rect_hit(grow, r + c(-1, 1, -1, 1) * GAP_IN * c(dx, dx, dy, dy) / 2), TRUE)) &&
        !any(vapply(ob$dots, function(d) rect_hit(rr, d), TRUE)) && !rect_hit(grow, ob$end) &&
        !any(vapply(S, function(sg) seg_hits_rect(sg[1], sg[2], sg[3], grow), TRUE)) &&
        !any(vapply(R, function(r) seg_hits_rect(s, lab$y_dot[q], bt + h / 2, r), TRUE)) &&
        !seg_hits_rect(s, lab$y_dot[q], bt + h / 2, ob$end)
      if (ok) { placed <- TRUE; break }
    }
    if (!placed) return(NULL)
    lab$y_lab[q] <- bt + h / 2; R[[length(R) + 1]] <- rr; S[[length(S) + 1]] <- c(s, lab$y_dot[q], lab$y_lab[q])
  }
  lab$top <- lab$y_lab + lab$h_in * dy / 2
  lab
}
## Every choice of sides is tried; kept: the lowest highest box top, then the
## lowest sum of label heights, then the most boxes to the right of their leader.
place_best <- function(g, y_top, panel) {
  n <- nrow(LABS[[g]])
  combos <- as.matrix(expand.grid(rep(list(c("r", "l", "c")), n), stringsAsFactors = FALSE))
  best <- NULL; key <- c(Inf, Inf, Inf)
  for (i in seq_len(nrow(combos))) {
    l <- place_labels(g, y_top, panel, combos[i, ])
    if (is.null(l)) next
    k <- c(max(l$top), sum(l$y_lab), sum(l$side != "r"))
    if (k[1] < key[1] - 1e-9 || (abs(k[1] - key[1]) < 1e-9 && (k[2] < key[2] - 1e-9 ||
        (abs(k[2] - key[2]) < 1e-9 && k[3] < key[3])))) { best <- l; key <- k }
  }
  best
}
## Lowest y-axis limit (steps of a tenth of the latest total's order of magnitude,
## from just above the latest total) at which every label fits: coarse steps of 10
## first, then single steps from the last coarse limit that failed. The limit may
## be at most Y_CAP times the latest total. If the labels do not fit under that,
## they would overlap, and the two adjacent labels whose steps are closest in time
## are merged into one (drawn at the later step); repeat until they fit.
Y_CAP <- 2
fits <- function(g, y_top) { pn <- panel_for(g, y_top); list(pn = pn, lay = place_best(g, y_top, pn)) }
find_layout <- function(g) {
  mx <- max(TOT[[g]]$total); step <- 10^(floor(log10(mx)) - 1); y0 <- ceiling(mx * 1.02 / step) * step
  coarse <- unique(c(seq(y0, mx * Y_CAP, by = 10 * step), floor(mx * Y_CAP / step) * step)); hit <- NA
  for (k in seq_along(coarse)) if (!is.null(fits(g, coarse[k])$lay)) { hit <- k; break }
  if (is.na(hit)) return(NULL)
  lo <- if (hit == 1) y0 else coarse[hit - 1] + step
  for (y_top in seq(lo, coarse[hit], by = step)) { f <- fits(g, y_top); if (!is.null(f$lay)) break }
  list(lay = f$lay, y_top = y_top, pn = f$pn)
}
LAYOUT <- list(); YTOP <- c(); PANEL <- list(); MERGES <- list()
for (g in names(LABS)) {
  repeat {
    res <- find_layout(g)
    if (!is.null(res)) break
    if (KIND[[g]] == "a2" || length(GROUPS[[g]]) < 2) stop("layout failed for ", g)
    last_d <- as.Date(vapply(GROUPS[[g]], max, 0)); first_d <- as.Date(vapply(GROUPS[[g]], min, 0))
    k <- which.min(as.numeric(first_d[-1] - last_d[-length(last_d)]))
    MERGES[[g]] <- c(MERGES[[g]], sprintf("%s + %s", paste(format(GROUPS[[g]][[k]]), collapse = "/"),
                                         paste(format(GROUPS[[g]][[k + 1]]), collapse = "/")))
    message(g, ": labels do not fit with the y limit <= ", Y_CAP, " x latest total; merging ", dplyr::last(MERGES[[g]]))
    GROUPS[[g]][[k]] <- sort(c(GROUPS[[g]][[k]], GROUPS[[g]][[k + 1]])); GROUPS[[g]][[k + 1]] <- NULL
    LABS[[g]] <- measure_labels(labels_for(g))
  }
  LAYOUT[[g]] <- res$lay; YTOP[g] <- res$y_top; PANEL[[g]] <- res$pn
  message(g, ": y-axis upper limit ", fmt_n(res$y_top))
}
invisible(grDevices::dev.off())

## ---- Label count checks (on the final labels) ------------------------------------------------
for (g in names(LABS)) record_check(paste0(g, "_label_counts_match_listings"), check_label_counts(LABS[[g]], KIND[[g]]))
record_check("G1_G4_label_counts_sum_to_change_in_sites", all(vapply(c("G1", "G4"), function(g)
  sum(vapply(LABS[[g]]$text[!LABS[[g]]$bold], function(t) sum(parse_label(t)$n_sites), 0)) == change_sites, TRUE)))
record_check("labels_cover_every_step_once", all(vapply(names(LABS), function(g) {
  st <- unlist(LABS[[g]]$steps[!LABS[[g]]$bold])
  !anyDuplicated(st) && setequal(as.Date(st), switch(KIND[[g]], sites = site_steps, sy = sy_steps, a2 = a2_kept))
}, TRUE)))

## ---- Checks on the built figures ------------------------------------------------------------
check_fig <- function(g, V) {
  b <- ggplot_build(V$p); lab <- LAYOUT[[g]]; tt <- TOT[[g]]; y_top <- YTOP[[g]]
  top <- V$st |> dplyr::filter(start) |> dplyr::group_by(x) |> dplyr::summarise(t = max(ymax), .groups = "drop") |> dplyr::arrange(x)
  record_check(paste0(g, "_stack_top_equals_total_every_listing"), identical(top$x, tt$listing_date) && all(top$t == tt$total))
  record_check(paste0(g, "_bands_equal_hub_values"), {
    s <- V$st |> dplyr::filter(start) |> dplyr::mutate(v = ymax - ymin)
    m <- dplyr::inner_join(s, data_fig[[g]], by = c("x" = "listing_date", "group")); nrow(m) == nrow(data_fig[[g]]) && all(m$v == m$value)
  })
  record_check(paste0(g, "_dots_equal_totals"), isTRUE(all.equal(as.numeric(dplyr::arrange(b$data[[4]], x)$y), as.numeric(tt$total))))
  record_check(paste0(g, "_labels_drawn"), setequal(b$data[[3]]$label, LABS[[g]]$text) && nrow(b$data[[3]]) == nrow(LABS[[g]]))
  record_check(paste0(g, "_latest_total_drawn"), identical(b$data[[5]]$label, fmt_n(dplyr::last(tt$total))))
  record_check(paste0(g, "_first_listing_is_14_April"), min(tt$listing_date) == D0 && all(V$st$x >= D0))
  dx <- X_DAYS / PANEL[[g]][["w"]]; dy <- y_top / PANEL[[g]][["h"]]; ob <- obstacles(g, dx, dy)
  R <- lapply(seq_len(nrow(lab)), function(q) {
    xr <- box_x(as.numeric(lab$step_date[q]), lab$side[q], lab$w_in[q], dx)
    c(xr, lab$y_lab[q] - lab$h_in[q] * dy / 2, lab$y_lab[q] + lab$h_in[q] * dy / 2) })
  n <- length(R); s <- as.numeric(lab$step_date)
  record_check(paste0(g, "_boxes_clear_stacked_area"), all(vapply(R, function(r) r[3] > curve_top(g, r[1], r[2]), TRUE)))
  record_check(paste0(g, "_boxes_clear_each_other"),
               n < 2 || !any(apply(utils::combn(n, 2), 2, function(pq) rect_hit(R[[pq[1]]], R[[pq[2]]]))))
  record_check(paste0(g, "_boxes_clear_dots"), !any(vapply(R, function(r) any(vapply(ob$dots, function(d) rect_hit(r, d), TRUE)), TRUE)))
  record_check(paste0(g, "_boxes_clear_latest_total"), !any(vapply(R, function(r) rect_hit(r, ob$end), TRUE)))
  record_check(paste0(g, "_boxes_inside_panel"), all(vapply(R, function(r)
    r[1] >= as.numeric(X_LIM[1]) && r[2] <= as.numeric(X_LIM[2]) && r[4] <= y_top, TRUE)))
  record_check(paste0(g, "_leaders_go_up_from_dot_clear_of_area"),
               all(lab$y_lab > lab$y_dot) && all(vapply(s, function(x) curve_top(g, x - 0.5, x + 0.5), 0) <= lab$y_dot))
  record_check(paste0(g, "_leaders_clear_other_boxes_and_latest_total"), !any(vapply(seq_len(n), function(q)
    any(vapply(setdiff(seq_len(n), q), function(o) seg_hits_rect(s[q], lab$y_dot[q], lab$y_lab[q], R[[o]]), TRUE)) ||
      seg_hits_rect(s[q], lab$y_dot[q], lab$y_lab[q], ob$end), TRUE)))
  record_check(paste0(g, "_latest_total_inside_figure"),
               ob$end[2] <= as.numeric(X_LIM[2]) + (14 - 1) / 72 * dx && ob$end[4] <= y_top)
  lab |> dplyr::mutate(fig = g, x0 = vapply(R, `[`, 0, 1), x1 = vapply(R, `[`, 0, 2), y0 = vapply(R, `[`, 0, 3),
                       y1 = vapply(R, `[`, 0, 4), clearance = y0 - mapply(function(a, b) curve_top(g, a, b), x0, x1))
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

## ---- Legend text ------------------------------------------------------------------------------
fy_sites <- parts_site |> dplyr::filter(component %in% c("earlier_first_year", "later_first_year")) |>
  dplyr::group_by(step_date, component) |>
  dplyr::summarise(s = paste(sort(site_id), collapse = ", "), dsy = sum(d_site_years), .groups = "drop")
fy_text <- paste(sprintf("%s, %s for %s (%s%s site-%s)", day_text(fy_sites$step_date),
                         ifelse(fy_sites$component == "earlier_first_year", "earlier first_year", "later first_year"),
                         fy_sites$s, ifelse(fy_sites$dsy > 0, "+", "−"), fmt_n(abs(fy_sites$dsy)),
                         ifelse(abs(fy_sites$dsy) == 1, "year", "years")), collapse = "; ")
gww_text <- paste0(
  "AU-GWW (TERN) is absent from the 24 and 30 November 2026 listings because the Shuttle's TERN plugin skipped it ",
  "(metadata validation error in BadmSiteGeneralInfo: empty site_name), not because TERN withdrew it; in this figure it is ",
  "carried forward from its last listing (20 September 2026, ", GWW_ROW$fy, "-", GWW_ROW$ly, ", ", GWW_ROW$sy,
  " site-years) as still present on 24 and 30 November. ")
common <- paste0(
  "Dots mark the ", length(GD), " listings from 14 April 2026 to ", day_text(LATEST),
  " (one per calendar day, the last file that day); each listing's value holds until the next (steps). Stacked by hub ",
  "(data_hub field). A site's site-years are last_year - first_year + 1. ")
merge_text <- function(g) {
  mg <- Filter(function(st) length(st) > 1, GROUPS[[g]])
  if (!length(mg)) return("")
  paste0("Labels at steps that are close together would overlap with the y-axis limit at most ", Y_CAP,
         " times the latest total, so ", length(mg), " pairs of steps share one label, headed by its dates and drawn at ",
         "the later step (", paste(vapply(mg, function(st) sub(":$", "", range_text(st)), ""), collapse = "; "),
         "); a merged label counts each site once. ")
}
legend_g <- list(
  G1 = paste0("Sites added to the FLUXNET Shuttle since 14 April 2026, cumulative, stacked by hub, from 0 on 14 April. ",
              "A site counts from the first listing that includes it if it was not in the 14 April listing; no site was ",
              "removed after 14 April (with AU-GWW carried forward), so the total equals the change in sites listed since ",
              "14 April (", fmt_n(change_sites), "). Labels give the sites added at every step at which sites were added, by hub. ", merge_text("G1"),
              "The bold number is the total at the latest listing. ", common, gww_text),
  G2 = paste0("Site-years added to the FLUXNET Shuttle since 14 April 2026, cumulative, stacked by hub, from 0 on 14 April: ",
              "each hub's site-years listed minus its site-years on 14 April. This counts the site-years of new sites, ",
              "extended records ('extended' means last_year increased) and changes in first_year (", fy_text, "). ",
              "Labels name the sites added and the sites extended at every step at which site-years changed; first_year ",
              "changes are not named in the labels. ", merge_text("G2"), "The total at the latest listing equals the change in site-years listed ",
              "since 14 April (", fmt_n(change_sy), "); the bold number is that total. ", common, gww_text),
  G3 = paste0("Site-years listed on the FLUXNET Shuttle, stacked by hub, 14 April 2026 to ", day_text(LATEST), ". ",
              "Candidate A2 with the axis starting at the 14 April listing (the 28 March and 2 April listings are not shown) ",
              "and without A2's merged 2 to 14 April label. Bold numbers are the totals at the 14 April listing (joined to its ",
              "dot by a leader) and at the latest listing. Labels name what arrived at the steps labelled in A and A2 after ",
              "14 April (the six largest steps by change in site-years over all 12 listings); a part is named if it ",
              "involves at least 10 sites; 'extended' means last_year increased. ", common, gww_text),
  G4 = paste0("Sites listed on the FLUXNET Shuttle, stacked by hub, 14 April 2026 to ", day_text(LATEST), ". As G3, for sites. ",
              "Bold numbers are the totals at the 14 April listing (joined to its dot by a leader) and at the latest listing. ",
              "Labels give the sites added at every step at which sites were added, by hub. ", merge_text("G4"), common, gww_text))
BASES <- c(G1 = "cand_G1_sites_added_by_hub", G2 = "cand_G2_siteyears_added_by_hub",
           G3 = "cand_G3_siteyears_by_hub_from_14apr", G4 = "cand_G4_sites_by_hub_from_14apr")
NOTES <- c(G1 = "Candidate G1 (after Dario's comments).", G2 = "Candidate G2 (after Dario's comments).",
           G3 = "Candidate G3: A2 from 14 April without the merged April label.", G4 = "Candidate G4: G3 for sites, with G1's labels.")

## ---- Build, check and save ------------------------------------------------------------------------
GEOM <- list()
for (g in names(LABS)) {
  V <- build_g(g, LAYOUT[[g]], YTOP[[g]])
  GEOM[[g]] <- check_fig(g, V)
  save_fig(V$p, BASES[[g]], c(FILES[DATES >= D0 | DATES == GWW_LAST], GROWTH, COMP), legend_g[[g]],
           notes = paste(NOTES[[g]], "AU-GWW carried forward from the 20 September 2026 listing into the 24 and 30 November",
                         "listings (skipped by the Shuttle TERN plugin; see SHUTTLE_MONITOR/logs/shuttle_listall_20261130T111830.log).",
                         paste0("Label positions from a search over label sides and stacking order on measured label sizes; y-axis limit ", fmt_n(YTOP[[g]]), "."),
                         if (length(MERGES[[g]])) paste0("Merged labels: ", paste(MERGES[[g]], collapse = "; "), ".") else ""))
}

## ---- Contact sheet --------------------------------------------------------------------------------
cs_path <- sm_assert_writable(file.path(OUT, "contact_sheet_G.png"))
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
write_meta(cs_path, c(file.path(OUT, paste0(BASES, ".png")), SCRIPT), notes = "Contact sheet of candidates G1-G4.")

## ---- Report helpers -------------------------------------------------------------------------------
cat("\n==== CHECKS (", length(checks), ") ====\n"); print(unlist(checks))
cat("\n==== TOTALS ====\n"); for (g in names(TOT)) cat(g, ":", paste(format(TOT[[g]]$listing_date), TOT[[g]]$total, collapse = " | "), "\n")
cat("change_sites =", change_sites, " change_sy =", change_sy, "\n")
cat("\n==== PARTS (with AU-GWW carried) ====\n"); print(as.data.frame(parts |> dplyr::select(-previous_date)))
cat("\n==== first_year sites ====\n"); print(as.data.frame(fy_sites))
cat("\n==== LABELS / LAYOUT ====\n")
print(as.data.frame(dplyr::bind_rows(GEOM) |> dplyr::transmute(fig, step = format(step_date), text = gsub("\n", " / ", text),
  side, y_dot, y_lab = round(y_lab), x0 = format(as.Date(x0)), x1 = format(as.Date(x1)), clearance = round(clearance))))
print(YTOP); print(do.call(rbind, PANEL))
cat("AU-GWW record:", GWW_ROW$fy, GWW_ROW$ly, GWW_ROW$sy, "\n")
