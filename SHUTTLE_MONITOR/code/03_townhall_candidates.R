## NOTE (2026-12-02): the figures this script made are archived in
## SHUTTLE_MONITOR/figures/archive/2026-12-02/. Its output path is unchanged, so a
## rerun would write new copies to figures/townhall_candidates/.
##
## 03_townhall_candidates.R -- candidate figures for the AmeriFlux townhall
##
## Side project, NOT part of the paper pipeline. Message: "the FLUXNET Shuttle
## keeps getting new data". Uses the same listings as 02_growth.R (the files
## named in tables/shuttle_growth.csv: one per day, the last file that day,
## listings with a whole hub missing omitted) and reads them only. Because the
## 12 April listing is omitted, 2 April is compared directly with 14 April.
##
## Writes to SHUTTLE_MONITOR/figures/townhall_candidates/:
##   cand_A_siteyears_by_hub   site-years over time, stacked by hub, step labels
##   cand_B_sites_by_hub       as A, sites
##   cand_C_siteyears_per_hub  one panel per hub (free y), step labels
##   cand_D_siteyears_by_igbp  three-segment horizontal bars by IGBP class
##   cand_E_siteyears_by_continent  as D, by continent
##   cand_F_map_first_listed   world map of sites by first listing
## each as .pdf, .png, .legend.txt, .meta.json; plus contact_sheet.png and
## tables/townhall_step_components.csv (the counts behind every label).
##
## Run from the repo root: Rscript SHUTTLE_MONITOR/code/03_townhall_candidates.R

source("SHUTTLE_MONITOR/code/00_config.R")
suppressPackageStartupMessages({
  library(ggplot2)
  library(sf)
})

OUT <- file.path(SM_ROOT, "figures", "townhall_candidates")
fs::dir_create(OUT)
SCRIPT <- "SHUTTLE_MONITOR/code/03_townhall_candidates.R"
GROWTH <- file.path(SM_TABLES, "shuttle_growth.csv")

## Same hub colours as 02_growth.R (Okabe-Ito; validated there).
HUB_COLOURS <- c(AmeriFlux = "#0072B2", ICOS = "#E69F00", TERN = "#009E73")
HUBS <- SM_EXPECTED_HUBS
## Three-period sequence. D and E: neutral light / mid / dark greys.
PERIOD_LEVELS <- c("Listed 28 Mar", "Added by 28 Apr", "Added after 28 Apr")
PERIOD_GREYS  <- setNames(c("#D4D4D4", "#8C8C8C", "#303030"), PERIOD_LEVELS)
## F: one-hue sequential (purple), light -> dark, so the points stand out from grey land.
MAP_LEVELS  <- c("28 March", "By 28 April", "After 28 April")
MAP_COLOURS <- setNames(c("#BCBDDC", "#807DBA", "#3F007D"), MAP_LEVELS)

## Paper IGBP order and colours: read (not sourced) from R/plot_constants.R, so
## nothing else in that file runs and nothing in R/ is changed.
igbp_env <- new.env()
for (e in parse("R/plot_constants.R")) {
  if (is.call(e) && identical(e[[1]], as.name("<-")) &&
      as.character(e[[2]]) %in% c("PAPER_IGBP_ORDER", "PAPER_IGBP_COLOURS")) eval(e, igbp_env)
}
IGBP_ORDER <- igbp_env$PAPER_IGBP_ORDER
IGBP_COLOURS <- igbp_env$PAPER_IGBP_COLOURS
stopifnot(length(IGBP_ORDER) == 15, all(IGBP_ORDER %in% names(IGBP_COLOURS)))

## Text sizes: axis text >= 18 pt, other text >= 16 pt.
PT_AXIS <- 18; PT_TEXT <- 16
GEOM_PT <- PT_TEXT / ggplot2::.pt
INK <- "#2B2B2B"; INK2 <- "#555555"
FIG_W <- 10; FIG_H <- 5.6

theme_townhall <- function() {
  theme_minimal(base_size = PT_TEXT) +
    theme(text = element_text(colour = INK, size = PT_TEXT),
          axis.text = element_text(size = PT_AXIS, colour = INK2),
          axis.title = element_text(size = PT_TEXT, colour = INK),
          legend.text = element_text(size = PT_TEXT), legend.title = element_blank(),
          strip.text = element_text(size = PT_TEXT, face = "bold", hjust = 0, colour = INK),
          panel.grid.minor = element_blank(), panel.grid.major.x = element_blank(),
          panel.grid.major.y = element_line(colour = "#E6E6E6", linewidth = 0.3),
          plot.background = element_rect(fill = "white", colour = NA),
          panel.background = element_rect(fill = "white", colour = NA))
}
fmt_n <- function(v) format(v, big.mark = ",", scientific = FALSE, trim = TRUE)
day_text <- function(d) paste(as.integer(format(d, "%d")), format(d, "%B %Y"))

## ---- Listings (the ones 02_growth.R used) -------------------------------------
growth <- readr::read_csv(GROWTH, show_col_types = FALSE)
used <- growth |> dplyr::distinct(listing_date, listing_file) |> dplyr::arrange(listing_date)
stopifnot(!anyDuplicated(used$listing_date))
DATES <- used$listing_date
FILES <- used$listing_file
L <- lapply(FILES, function(f) {
  read_listing(f) |>
    dplyr::mutate(fy = as.integer(first_year), ly = as.integer(last_year), sy = ly - fy + 1L)
})
names(L) <- format(DATES)
message("Listings: ", length(L), " (", format(min(DATES)), " to ", format(max(DATES)), ")")
D_FIRST <- as.Date("2026-03-28"); D_APR <- as.Date("2026-04-28")
stopifnot(D_FIRST == min(DATES), D_APR %in% DATES)
LATEST <- max(DATES)

## Per listing and hub totals; must equal tables/shuttle_growth.csv.
tot <- dplyr::bind_rows(lapply(seq_along(L), function(i)
  L[[i]] |> dplyr::filter(data_hub %in% HUBS) |>
    dplyr::group_by(data_hub) |>
    dplyr::summarise(n_sites = dplyr::n(), n_site_years = sum(sy), .groups = "drop") |>
    dplyr::mutate(listing_date = DATES[i])))
chk_growth <- dplyr::full_join(tot, growth |> dplyr::select(listing_date, data_hub, g_sites = n_sites, g_sy = n_site_years),
                               by = c("listing_date", "data_hub"))
stopifnot(all(chk_growth$n_sites == chk_growth$g_sites), all(chk_growth$n_site_years == chk_growth$g_sy))

## ---- Step components: what changed between consecutive listings, per hub ------
## added / removed sites; "extended" = last_year increased (only that);
## earlier_first_year / later_first_year; last_year_decreased.
comp <- dplyr::bind_rows(lapply(2:length(L), function(i) {
  o <- L[[i - 1]]; n <- L[[i]]
  j <- dplyr::inner_join(o, n, by = "site_id", suffix = c("_o", "_n"))
  if (any(j$data_hub_o != j$data_hub_n)) stop("A site changed data_hub between ", DATES[i - 1], " and ", DATES[i])
  dplyr::bind_rows(lapply(HUBS, function(h) {
    add <- n |> dplyr::filter(data_hub == h, !site_id %in% o$site_id)
    rem <- o |> dplyr::filter(data_hub == h, !site_id %in% n$site_id)
    jj  <- j |> dplyr::filter(data_hub_n == h)
    ext <- jj |> dplyr::filter(ly_n > ly_o)
    lyd <- jj |> dplyr::filter(ly_n < ly_o)
    fye <- jj |> dplyr::filter(fy_n < fy_o)
    fyl <- jj |> dplyr::filter(fy_n > fy_o)
    tibble::tribble(
      ~component,            ~n_sites,   ~d_sites,    ~d_site_years,             ~sites,                       ~new_last_years,
      "added",               nrow(add),  nrow(add),   sum(add$sy),               paste(add$site_id, collapse = ";"), "",
      "removed",             nrow(rem), -nrow(rem),  -sum(rem$sy),               paste(rem$site_id, collapse = ";"), "",
      "extended",            nrow(ext),  0L,          sum(ext$ly_n - ext$ly_o),  paste(ext$site_id, collapse = ";"),
                                                                                 paste(sort(unique(ext$ly_n)), collapse = ";"),
      "last_year_decreased", nrow(lyd),  0L,          sum(lyd$ly_n - lyd$ly_o),  paste(lyd$site_id, collapse = ";"), "",
      "earlier_first_year",  nrow(fye),  0L,          sum(fye$fy_o - fye$fy_n),  paste(fye$site_id, collapse = ";"), "",
      "later_first_year",    nrow(fyl),  0L,          sum(fyl$fy_o - fyl$fy_n),  paste(fyl$site_id, collapse = ";"), ""
    ) |> dplyr::mutate(step_date = DATES[i], previous_date = DATES[i - 1], data_hub = h, .before = 1)
  }))
})) |> dplyr::filter(n_sites > 0)

## Components must add up to the change in each hub's totals.
dsum <- comp |> dplyr::group_by(step_date, data_hub) |>
  dplyr::summarise(d_sites = sum(d_sites), d_sy = sum(d_site_years), .groups = "drop")
dtot <- tot |> dplyr::arrange(data_hub, listing_date) |> dplyr::group_by(data_hub) |>
  dplyr::mutate(d_sites = n_sites - dplyr::lag(n_sites), d_sy = n_site_years - dplyr::lag(n_site_years)) |>
  dplyr::ungroup() |> dplyr::filter(!is.na(d_sites), d_sites != 0 | d_sy != 0) |>
  dplyr::select(step_date = listing_date, data_hub, t_sites = d_sites, t_sy = d_sy)
chk_comp <- dplyr::full_join(dsum, dtot, by = c("step_date", "data_hub"))
stopifnot(!anyNA(chk_comp), all(chk_comp$d_sites == chk_comp$t_sites), all(chk_comp$d_sy == chk_comp$t_sy))

## Independent check against compare_listings() (00_config.R, the history rules).
ev <- dplyr::bind_rows(lapply(2:length(L), function(i)
  compare_listings(L[[i - 1]], L[[i]], as.POSIXct(DATES[i - 1]), as.POSIXct(DATES[i])) |>
    dplyr::mutate(step_date = DATES[i])))
ev_cnt <- ev |>
  dplyr::filter(change_type %in% c("added", "removed") |
                  (change_type == "last_year" & suppressWarnings(as.integer(new_value) > as.integer(old_value)))) |>
  dplyr::mutate(component = dplyr::recode(change_type, last_year = "extended")) |>
  dplyr::count(step_date, data_hub, component, name = "n_ev")
chk_ev <- dplyr::full_join(comp |> dplyr::filter(component %in% c("added", "removed", "extended")) |>
                             dplyr::select(step_date, data_hub, component, n_sites),
                           ev_cnt, by = c("step_date", "data_hub", "component"))
stopifnot(!anyNA(chk_ev), all(chk_ev$n_sites == chk_ev$n_ev))
message("Step components agree with totals and with compare_listings().")

comp_path <- sm_assert_writable(file.path(SM_TABLES, "townhall_step_components.csv"))
readr::write_csv(comp |> dplyr::mutate(step_date = format(step_date), previous_date = format(previous_date)), comp_path)
write_meta(comp_path, c(FILES, SCRIPT),
           notes = paste("One row per step (consecutive listings used by 02_growth.R), hub and component.",
                         "2026-04-02 is compared directly with 2026-04-14 (12 April listing omitted: no AmeriFlux rows).",
                         "extended = last_year increased; d_site_years per component sums to the hub's change in site-years."))

## ---- Label text ------------------------------------------------------------------
## A component is named if it involves >= 10 sites. A step with none named
## names its (at most 2) largest components. For a per-hub panel the hub name
## is dropped. measure = "sy" uses all components; "sites" uses added/removed only.
comp_phrase <- function(r, with_hub = TRUE, compact = FALSE) {
  hub <- if (with_hub) paste0(r$data_hub, " ") else ""
  s <- function(k) if (k == 1) "site" else "sites"
  switch(r$component,
    added   = sprintf("+%s %s%s", fmt_n(r$n_sites), hub, s(r$n_sites)),
    removed = sprintf(if (compact) "\u2212%s %s%s\nremoved" else "\u2212%s %s%s removed", fmt_n(r$n_sites), hub, s(r$n_sites)),
    extended = {
      yrs <- strsplit(r$new_last_years, ";")[[1]]
      sprintf(if (compact) "%s %s%s\nextended\nto %s" else "%s %s%s extended\nto %s",
              fmt_n(r$n_sites), hub, s(r$n_sites), paste(yrs, collapse = " or "))
    },
    sprintf("%s %s%s: %s", fmt_n(r$n_sites), hub, s(r$n_sites), r$component))
}
step_label <- function(cc, measure = c("sy", "sites"), with_hub = TRUE, min_sites = 10, compact = FALSE) {
  measure <- match.arg(measure)
  if (measure == "sites") cc <- cc |> dplyr::filter(component %in% c("added", "removed"))
  cc <- cc |> dplyr::mutate(w = if (measure == "sy") abs(d_site_years) else abs(d_sites)) |>
    dplyr::arrange(dplyr::desc(w), dplyr::desc(n_sites))
  named <- cc |> dplyr::filter(n_sites >= min_sites)
  if (nrow(named) == 0) named <- utils::head(cc, 2)
  list(text = paste(vapply(seq_len(nrow(named)), function(k) comp_phrase(named[k, ], with_hub, compact), ""), collapse = "\n"),
       named = named)
}
## Choose the n largest steps by |change| (of the plotted measure).
pick_steps <- function(cc, measure, n) {
  v <- if (measure == "sy") "d_site_years" else "d_sites"
  cc |> dplyr::group_by(step_date) |> dplyr::summarise(d = sum(.data[[v]]), .groups = "drop") |>
    dplyr::filter(d != 0) |> dplyr::arrange(dplyr::desc(abs(d))) |> utils::head(n) |> dplyr::pull(step_date)
}

## ---- Step-area helper (A, B, C) --------------------------------------------------
step_frame <- function(d) {      # d: listing_date, data_hub, value (all hubs, all dates)
  d |> dplyr::mutate(data_hub = factor(data_hub, levels = HUBS)) |>
    dplyr::arrange(listing_date, data_hub) |>
    dplyr::group_by(listing_date) |> dplyr::mutate(ymax = cumsum(value), ymin = ymax - value) |>
    dplyr::group_by(data_hub) |> dplyr::arrange(listing_date, .by_group = TRUE) |>
    dplyr::reframe(
      x = as.Date(c(rbind(listing_date, dplyr::lead(listing_date, default = dplyr::last(listing_date))))[-(2 * dplyr::n())]),
      ymin = c(rbind(ymin, ymin))[-(2 * dplyr::n())],
      ymax = c(rbind(ymax, ymax))[-(2 * dplyr::n())])
}

## Labels drawn as flags: a thin leader rises from the step's dot to y_lab; the
## text sits beside the top of the leader (right of it if side = "r", left if "l").
flag_layers <- function(lab) {
  lab <- lab |> dplyr::mutate(x_txt = step_date + ifelse(side == "r", 3, -3), hj = ifelse(side == "r", 0, 1))
  list(
    geom_segment(data = lab, aes(x = step_date, xend = step_date, y = y_dot, yend = y_lab),
                 colour = INK2, linewidth = 0.4),
    geom_text(data = lab, aes(x = x_txt, y = y_lab, label = text, hjust = hj), vjust = 0.5,
              size = GEOM_PT, colour = INK, lineheight = 0.9)
  )
}

x_scale <- function(lim) scale_x_date(limits = lim, date_breaks = "2 months", date_labels = "%b",
                                      expand = expansion(mult = c(0, 0)))
X_LIM <- c(as.Date("2026-02-20"), as.Date("2026-12-31"))

save_fig <- function(p, base, inputs, legend_text, notes = "", w = FIG_W, h = FIG_H) {
  png_path <- sm_assert_writable(file.path(OUT, paste0(base, ".png")))
  pdf_path <- sm_assert_writable(file.path(OUT, paste0(base, ".pdf")))
  ggsave(png_path, p, width = w, height = h, dpi = 200, bg = "white")
  ## cairo_pdf is unavailable on this machine; Quartz PDF embeds Helvetica.
  grDevices::quartz(type = "pdf", file = pdf_path, width = w, height = h, bg = "white")
  print(p); invisible(grDevices::dev.off())
  writeLines(strwrap(legend_text, 100), sm_assert_writable(file.path(OUT, paste0(base, ".legend.txt"))))
  write_meta(png_path, unique(c(inputs, SCRIPT)), notes)
  png_path
}

checks <- list()
record_check <- function(name, ok) {
  checks[[name]] <<- ok
  if (!isTRUE(ok)) stop("Check failed: ", name, call. = FALSE)
}
## Compare the labels drawn in a built plot with the expected texts.
check_plot_labels <- function(p, layer, expected, name) {
  got <- ggplot_build(p)$data[[layer]]$label
  record_check(name, setequal(got, expected) && length(got) == length(expected))
}

common_listing_note <- paste0(
  "Listings: the ", length(FILES), " used by 02_growth.R (one per calendar day, the last file that day), ",
  day_text(min(DATES)), " to ", day_text(LATEST), "; the 12 April 2026 listing (no AmeriFlux rows) is omitted, ",
  "so 2 April is compared directly with 14 April. Site-years per site = last_year - first_year + 1.")

## ---- A and B: stacked by hub over time ---------------------------------------
make_ab <- function(measure, placement, ylim_top, y_breaks, y_title) {
  val <- if (measure == "sy") "n_site_years" else "n_sites"
  d <- tot |> dplyr::transmute(listing_date, data_hub, value = .data[[val]])
  st <- step_frame(d)
  totals <- d |> dplyr::group_by(listing_date) |> dplyr::summarise(total = sum(value), .groups = "drop")
  steps <- pick_steps(comp, measure, nrow(placement))
  stopifnot(setequal(steps, placement$step_date))
  labs_tbl <- dplyr::bind_rows(lapply(steps, function(s) {
    sl <- step_label(comp |> dplyr::filter(step_date == s), measure)
    tibble::tibble(step_date = s, text = sl$text, named = list(sl$named))
  })) |>
    dplyr::left_join(placement, by = "step_date") |>
    dplyr::left_join(totals |> dplyr::rename(step_date = listing_date, y_dot = total), by = "step_date")
  ends <- totals |> dplyr::filter(listing_date %in% c(min(listing_date), max(listing_date))) |>
    dplyr::mutate(hj = ifelse(listing_date == min(listing_date), 1, 0),
                  x = listing_date + ifelse(listing_date == min(listing_date), -3, 3), label = fmt_n(total))
  p <- ggplot() +
    geom_ribbon(data = st, aes(x, ymin = ymin, ymax = ymax, fill = data_hub),
                colour = "white", linewidth = 0.4, outline.type = "upper") +
    flag_layers(labs_tbl) +
    geom_point(data = totals, aes(listing_date, total), colour = INK, size = 2) +
    geom_text(data = ends, aes(x, total, label = label, hjust = hj), vjust = 0.5,
              size = GEOM_PT, colour = INK, fontface = "bold") +
    scale_fill_manual(values = HUB_COLOURS, name = NULL) +
    x_scale(X_LIM) +
    scale_y_continuous(labels = fmt_n, limits = c(0, ylim_top), breaks = y_breaks, expand = expansion(0)) +
    labs(x = NULL, y = y_title) +
    theme_townhall() +
    theme(legend.position = "bottom", legend.key.size = unit(16, "pt"),
          legend.margin = margin(0, 0, 0, 0), legend.box.spacing = unit(4, "pt"),
          plot.margin = margin(10, 14, 6, 8))
  list(p = p, labels = labs_tbl, totals = totals, ends = ends, layer_text = 3, layer_ends = 5)
}

## Placement (data units) chosen by eye; positions only -- texts and counts come from comp.
place_A <- tibble::tribble(
  ~step_date,              ~y_lab, ~side,
  as.Date("2026-04-02"),   11800,  "r",
  as.Date("2026-04-14"),   10500,  "r",
  as.Date("2026-04-28"),    9250,  "r",
  as.Date("2026-06-01"),    8450,  "r",
  as.Date("2026-09-01"),    7150,  "l",
  as.Date("2026-11-24"),    9800,  "l")
A <- make_ab("sy", place_A, ylim_top = 12500, y_breaks = seq(0, 6000, 2000), y_title = "Site-years listed")

place_B <- tibble::tribble(
  ~step_date,              ~y_lab, ~side,
  as.Date("2026-04-02"),   1490,  "r",
  as.Date("2026-04-14"),   1340,  "r",
  as.Date("2026-04-28"),   1190,  "r",
  as.Date("2026-06-01"),   1090,  "r",
  as.Date("2026-06-24"),    990,  "r",
  as.Date("2026-09-01"),    900,  "r")
B <- make_ab("sites", place_B, ylim_top = 1550, y_breaks = seq(0, 800, 200), y_title = "Sites listed")

for (nm in c("A", "B")) {
  X <- get(nm); meas <- if (nm == "A") "n_site_years" else "n_sites"
  b <- ggplot_build(X$p)
  ## dots = per-listing totals = shuttle_growth.csv
  g_tot <- growth |> dplyr::group_by(listing_date) |> dplyr::summarise(t = sum(.data[[meas]]), .groups = "drop")
  pts <- b$data[[4]] |> dplyr::arrange(x)
  record_check(paste0(nm, "_dots_match_growth"),
               isTRUE(all.equal(as.numeric(pts$y), as.numeric(g_tot$t))) &&
                 isTRUE(all.equal(as.numeric(pts$x), as.numeric(g_tot$listing_date))))
  record_check(paste0(nm, "_latest_total_matches_growth"),
               X$ends$total[X$ends$listing_date == LATEST] == g_tot$t[g_tot$listing_date == LATEST])
  check_plot_labels(X$p, X$layer_text, X$labels$text, paste0(nm, "_step_labels_drawn"))
  check_plot_labels(X$p, X$layer_ends, fmt_n(X$ends$total), paste0(nm, "_end_totals_drawn"))
}

leg_steps <- function(X, what) {
  paste0("Labels name what arrived at the ", nrow(X$labels), " largest steps in ", what,
         ": a part of a step is named if it involves at least 10 sites (otherwise the step's largest part(s)); ",
         "'extended' means last_year increased. The counts behind every label are in ",
         "SHUTTLE_MONITOR/tables/townhall_step_components.csv. ")
}
save_fig(A$p, "cand_A_siteyears_by_hub", c(FILES, GROWTH, comp_path),
  paste0("Site-years listed on the FLUXNET Shuttle, stacked by hub (AmeriFlux, ICOS, TERN; data_hub field), ",
         day_text(min(DATES)), " to ", day_text(LATEST), ". Each listing's value holds until the next listing (steps); ",
         "dots mark the listings; bold numbers are the totals at the first and latest listing. ",
         leg_steps(A, "site-years"), common_listing_note),
  notes = "Candidate A for the AmeriFlux townhall. Label positions set by hand; texts and counts computed.")
save_fig(B$p, "cand_B_sites_by_hub", c(FILES, GROWTH, comp_path),
  paste0("Sites listed on the FLUXNET Shuttle, stacked by hub (AmeriFlux, ICOS, TERN; data_hub field), ",
         day_text(min(DATES)), " to ", day_text(LATEST), ". Each listing's value holds until the next listing (steps); ",
         "dots mark the listings; bold numbers are the totals at the first and latest listing. ",
         leg_steps(B, "sites"), "Only sites added or removed change the site count, so only those are named. ",
         common_listing_note),
  notes = "Candidate B for the AmeriFlux townhall. Label positions set by hand; texts and counts computed.")

## ---- C: one panel per hub --------------------------------------------------------
place_C <- tibble::tribble(
  ~data_hub,   ~step_date,             ~y_frac, ~side,
  "AmeriFlux", as.Date("2026-04-14"),  0.92,    "r",
  "AmeriFlux", as.Date("2026-06-01"),  0.80,    "r",
  "AmeriFlux", as.Date("2026-09-01"),  0.72,    "r",
  "ICOS",      as.Date("2026-04-02"),  0.94,    "r",
  "ICOS",      as.Date("2026-04-28"),  0.84,    "r",
  "ICOS",      as.Date("2026-09-01"),  0.70,    "r",
  "TERN",      as.Date("2026-04-14"),  0.90,    "r",
  "TERN",      as.Date("2026-11-24"),  0.78,    "l")
C_TOP <- c(AmeriFlux = 4600, ICOS = 5200, TERN = 700)
c_st <- dplyr::bind_rows(lapply(HUBS, function(h) {
  step_frame(tot |> dplyr::filter(data_hub == h) |> dplyr::transmute(listing_date, data_hub, value = n_site_years))
}))
c_tot <- tot |> dplyr::transmute(listing_date, data_hub, total = n_site_years)
c_lab <- dplyr::bind_rows(lapply(seq_len(nrow(place_C)), function(k) {
  r <- place_C[k, ]
  cc <- comp |> dplyr::filter(data_hub == r$data_hub, step_date == r$step_date)
  sl <- step_label(cc, "sy", with_hub = FALSE, compact = TRUE)
  tibble::tibble(data_hub = r$data_hub, step_date = r$step_date, text = sl$text, named = list(sl$named),
                 y_lab = r$y_frac * C_TOP[[r$data_hub]], side = r$side)
})) |> dplyr::left_join(c_tot |> dplyr::rename(step_date = listing_date, y_dot = total), by = c("data_hub", "step_date"))
## The steps labelled per hub are that hub's largest 3 by |change in site-years|.
for (h in HUBS) {
  top3 <- pick_steps(comp |> dplyr::filter(data_hub == h), "sy", 3)
  record_check(paste0("C_", h, "_labelled_steps_are_largest"), setequal(top3, place_C$step_date[place_C$data_hub == h]))
}
c_ends <- c_tot |> dplyr::group_by(data_hub) |>
  dplyr::filter(listing_date %in% range(listing_date)) |>
  dplyr::mutate(first = listing_date == min(listing_date)) |> dplyr::ungroup() |>
  dplyr::mutate(hj = ifelse(first, 1, 0), x = listing_date + ifelse(first, -4, 4), label = fmt_n(total))
c_blank <- tibble::tibble(data_hub = HUBS, listing_date = min(DATES), y = unname(C_TOP[HUBS]))
## First and latest totals go in the panel titles (the panels are too narrow for end labels).
c_strip <- c_ends |> dplyr::group_by(data_hub) |>
  dplyr::summarise(strip = sprintf("%s\n%s \u2192 %s", dplyr::first(data_hub), label[first], label[!first]), .groups = "drop")
STRIP <- setNames(c_strip$strip, c_strip$data_hub)
facet_hub <- function(d) d |> dplyr::mutate(data_hub = factor(data_hub, levels = HUBS))
pC <- ggplot() +
  geom_blank(data = facet_hub(c_blank), aes(listing_date, y)) +
  geom_ribbon(data = facet_hub(c_st), aes(x, ymin = ymin, ymax = ymax, fill = data_hub),
              colour = "white", linewidth = 0.4, outline.type = "upper", show.legend = FALSE) +
  flag_layers(facet_hub(c_lab)) +
  geom_point(data = facet_hub(c_tot), aes(listing_date, total), colour = INK, size = 1.6) +
  facet_wrap(~data_hub, nrow = 1, scales = "free_y", labeller = labeller(data_hub = STRIP)) +
  scale_fill_manual(values = HUB_COLOURS) +
  scale_x_date(limits = c(as.Date("2026-03-10"), as.Date("2027-01-05")),
               breaks = as.Date(c("2026-04-01", "2026-08-01", "2026-12-01")), date_labels = "%b",
               expand = expansion(0)) +
  scale_y_continuous(labels = fmt_n, limits = c(0, NA), expand = expansion(mult = c(0, 0)),
                     breaks = function(l) { b <- scales::breaks_extended(4)(c(0, l[2] * 0.6)); b[b <= l[2] * 0.62] }) +
  labs(x = NULL, y = "Site-years listed") +
  theme_townhall() +
  theme(panel.spacing = unit(22, "pt"), plot.margin = margin(10, 12, 6, 8),
        strip.text = element_text(size = PT_TEXT + 2, face = "bold", hjust = 0, lineheight = 1.05))
bC <- ggplot_build(pC)
record_check("C_step_labels_drawn", setequal(bC$data[[4]]$label, c_lab$text))
record_check("C_strip_totals", all(vapply(HUBS, function(h) {
  e <- c_ends |> dplyr::filter(data_hub == h)
  STRIP[[h]] == sprintf("%s\n%s \u2192 %s", h, fmt_n(e$total[e$first]), fmt_n(e$total[!e$first]))
}, logical(1))))
record_check("C_latest_by_hub_match_growth", {
  gl <- growth |> dplyr::filter(listing_date == LATEST)
  ce <- c_ends |> dplyr::filter(listing_date == LATEST)
  all(ce$total[match(gl$data_hub, ce$data_hub)] == gl$n_site_years)
})
save_fig(pC, "cand_C_siteyears_per_hub", c(FILES, GROWTH, comp_path),
  paste0("Site-years listed on the FLUXNET Shuttle, one panel per hub (data_hub field; each panel has its own y axis), ",
         day_text(min(DATES)), " to ", day_text(LATEST), ". Steps hold each listing's value until the next; dots mark ",
         "listings; the panel title gives the hub's totals at the first and latest listing (first \u2192 latest). In each panel, labels name what ",
         "arrived at that hub's largest steps in site-years (up to 3): a part is named if it involves at least 10 sites ",
         "(otherwise the step's largest part(s)); 'extended' means last_year increased. Counts: ",
         "SHUTTLE_MONITOR/tables/townhall_step_components.csv. ", common_listing_note),
  notes = "Candidate C for the AmeriFlux townhall. Label positions set by hand; texts and counts computed.")

## ---- D and E: three-segment bars --------------------------------------------------
## Each site is attributed to ONE group (its IGBP class in the latest listing it
## appears in, or its continent), and each segment is that group's change in
## site-years between the listing dates: 28 Mar; 28 Mar -> 28 Apr; 28 Apr -> latest.
site_sy <- function(i) L[[i]] |> dplyr::select(site_id, sy)
all_sites <- dplyr::bind_rows(lapply(seq_along(L), function(i) L[[i]] |> dplyr::mutate(k = i))) |>
  dplyr::group_by(site_id) |> dplyr::filter(k == max(k)) |> dplyr::ungroup() |>
  dplyr::select(site_id, igbp, data_hub, last_listed = k)
i_first <- which(DATES == D_FIRST); i_apr <- which(DATES == D_APR); i_last <- length(L)
per_site <- all_sites |>
  dplyr::left_join(site_sy(i_first) |> dplyr::rename(sy_first = sy), by = "site_id") |>
  dplyr::left_join(site_sy(i_apr)   |> dplyr::rename(sy_apr = sy),   by = "site_id") |>
  dplyr::left_join(site_sy(i_last)  |> dplyr::rename(sy_last = sy),  by = "site_id") |>
  dplyr::mutate(dplyr::across(c(sy_first, sy_apr, sy_last), ~ tidyr::replace_na(.x, 0L)),
                seg1 = sy_first, seg2 = sy_apr - sy_first, seg3 = sy_last - sy_apr,
                removed_after_apr = sy_apr > 0 & !site_id %in% L[[i_last]]$site_id)
## Only the after-April segment may contain negative per-site contributions; split it
## into gains (drawn) and losses (removed sites; shown as an outlined box and in the label).
if (any(per_site$seg1 < 0 | per_site$seg2 < 0)) stop("Negative per-site contribution before 28 April.")
neg3 <- per_site |> dplyr::filter(seg3 < 0)
if (any(!neg3$removed_after_apr)) stop("Negative after-April contribution not due to removal: ",
                                       paste(neg3$site_id[!neg3$removed_after_apr], collapse = ", "))

## Continent from the site_id country prefix (ISO 3166-1 alpha-2), via countrycode
## UN regions; the Americas are split into South America (UN "South America")
## and North America (everything else: Northern America, Central America, Caribbean).
HAND_COUNTRY <- c(UK = "GB")   # assigned by hand: "UK" is not an ISO alpha-2 code
CONTINENTS <- c("Africa", "Asia", "Europe", "North America", "South America", "Oceania")
prefix <- sub("-.*$", "", per_site$site_id)
iso2 <- ifelse(prefix %in% names(HAND_COUNTRY), HAND_COUNTRY[prefix], prefix)
un_reg <- countrycode::countrycode(iso2, "iso2c", "un.region.name", warn = FALSE)
un_int <- countrycode::countrycode(iso2, "iso2c", "un.regionintermediate.name", warn = FALSE)
per_site$continent <- dplyr::case_when(un_reg == "Americas" & un_int %in% "South America" ~ "South America",
                                       un_reg == "Americas" ~ "North America", TRUE ~ un_reg)
per_site$prefix <- prefix
if (anyNA(per_site$continent) || !all(per_site$continent %in% CONTINENTS)) {
  stop("Unassigned continent for prefix(es): ", paste(unique(prefix[is.na(per_site$continent)]), collapse = ", "))
}
prefix_map <- per_site |> dplyr::distinct(prefix, continent) |> dplyr::arrange(continent, prefix) |>
  dplyr::mutate(iso2 = ifelse(prefix %in% names(HAND_COUNTRY), HAND_COUNTRY[prefix], prefix),
                country = countrycode::countrycode(iso2, "iso2c", "country.name"),
                by_hand = prefix %in% names(HAND_COUNTRY))

## IGBP classes that differ between listings for a site (reported).
igbp_changes <- dplyr::bind_rows(lapply(seq_along(L), function(i) L[[i]] |> dplyr::select(site_id, igbp) |>
                                          dplyr::mutate(listing_date = DATES[i]))) |>
  dplyr::group_by(site_id) |> dplyr::filter(dplyr::n_distinct(igbp) > 1) |>
  dplyr::summarise(classes = paste(unique(igbp), collapse = " -> "),
                   first_changed = min(listing_date[igbp != dplyr::first(igbp)]), .groups = "drop")

seg_table <- function(group_col) {
  per_site |> dplyr::group_by(group = .data[[group_col]]) |>
    dplyr::summarise(seg1 = sum(seg1), seg2 = sum(seg2), seg3_gain = sum(pmax(seg3, 0L)), seg3_loss = sum(pmin(seg3, 0L)),
                     n_removed = sum(removed_after_apr), removed_sites = paste(site_id[removed_after_apr], collapse = ";"),
                     total = sum(sy_last), .groups = "drop") |>
    dplyr::mutate(seg3 = seg3_gain + seg3_loss)
}
make_bars <- function(st, order_levels, chip_colours = NULL, x_max) {
  long <- st |> dplyr::select(group, seg1, seg2, seg3 = seg3_gain) |>
    tidyr::pivot_longer(c(seg1, seg2, seg3), names_to = "seg", values_to = "v") |>
    dplyr::mutate(period = factor(PERIOD_LEVELS[as.integer(sub("seg", "", seg))], levels = PERIOD_LEVELS),
                  group = factor(group, levels = rev(order_levels))) |>
    dplyr::arrange(group, period) |>
    dplyr::group_by(group) |> dplyr::mutate(xmax = cumsum(v), xmin = xmax - v) |> dplyr::ungroup()
  if (any(long$v < 0)) stop("Negative drawn segment(s): ", paste(long$group[long$v < 0], long$period[long$v < 0], collapse = "; "))
  st2 <- st |> dplyr::mutate(group = factor(group, levels = rev(order_levels)),
                             gross = seg1 + seg2 + seg3_gain,
                             label = ifelse(seg3_loss < 0,
                                            sprintf("%s (%d site%s removed, \u2212%s)", fmt_n(total), n_removed,
                                                    ifelse(n_removed == 1, "", "s"), fmt_n(-seg3_loss)),
                                            fmt_n(total)))
  y_of <- function(g) as.integer(factor(g, levels = rev(order_levels)))
  lost <- st2 |> dplyr::filter(seg3_loss < 0)
  p <- ggplot(long) +
    geom_rect(aes(xmin = xmin, xmax = xmax, ymin = y_of(group) - 0.36, ymax = y_of(group) + 0.36, fill = period),
              colour = "white", linewidth = 0.5) +
    geom_text(data = st2, aes(x = gross + x_max * 0.012, y = y_of(group), label = label),
              hjust = 0, vjust = 0.5, size = GEOM_PT, colour = INK) +
    geom_rect(data = lost, aes(xmin = total, xmax = gross, ymin = y_of(group) - 0.36, ymax = y_of(group) + 0.36),
              fill = "white", colour = INK, linewidth = 0.3, linetype = "22", inherit.aes = FALSE)
  if (!is.null(chip_colours)) {
    chips <- tibble::tibble(group = order_levels, col = unname(chip_colours[order_levels]))
    p <- p + geom_point(data = chips, aes(x = -x_max * 0.022, y = y_of(group)), shape = 22, size = 4.2,
                        fill = chips$col, colour = "#7A7A7A", stroke = 0.3)
  }
  p + scale_fill_manual(values = PERIOD_GREYS, breaks = PERIOD_LEVELS, name = NULL) +
    scale_y_continuous(breaks = seq_along(order_levels), labels = rev(order_levels), expand = expansion(add = 0.6)) +
    scale_x_continuous(labels = fmt_n, limits = c(if (is.null(chip_colours)) 0 else -x_max * 0.045, x_max),
                       breaks = function(l) { b <- scales::breaks_extended(4)(c(0, x_max)); b[b >= 0 & b <= x_max * 0.85] },
                       expand = expansion(0)) +
    labs(x = "Site-years listed", y = NULL) +
    theme_townhall() +
    theme(panel.grid.major.y = element_blank(), panel.grid.major.x = element_line(colour = "#E6E6E6", linewidth = 0.3),
          axis.text.y = element_text(size = PT_AXIS, colour = INK, hjust = 1),
          legend.position = "top", legend.justification = "left", legend.key.size = unit(16, "pt"),
          legend.margin = margin(0, 0, 0, 0), legend.box.spacing = unit(4, "pt"),
          plot.margin = margin(8, 14, 6, 8))
}

st_igbp <- seg_table("igbp")
stopifnot(all(st_igbp$group %in% IGBP_ORDER))
igbp_levels <- IGBP_ORDER[IGBP_ORDER %in% st_igbp$group]
pD <- make_bars(st_igbp, igbp_levels, IGBP_COLOURS, x_max = 1500)
st_cont <- seg_table("continent")
cont_levels <- st_cont |> dplyr::arrange(dplyr::desc(total)) |> dplyr::pull(group)
pE <- make_bars(st_cont, cont_levels, NULL, x_max = 3800)

## Checks: segments vs per-listing totals.
growth_tot <- function(d) sum(growth$n_site_years[growth$listing_date == d])
for (nm in c("D", "E")) {
  st <- if (nm == "D") st_igbp else st_cont
  record_check(paste0(nm, "_seg1_sum_equals_28Mar_total"), sum(st$seg1) == growth_tot(D_FIRST))
  record_check(paste0(nm, "_seg1_plus_seg2_equals_28Apr_total"), sum(st$seg1 + st$seg2) == growth_tot(D_APR))
  record_check(paste0(nm, "_bars_sum_equals_latest_total"), sum(st$seg1 + st$seg2 + st$seg3) == growth_tot(LATEST))
  record_check(paste0(nm, "_bar_totals_equal_segment_sums"), all(st$total == st$seg1 + st$seg2 + st$seg3))
  b <- ggplot_build(if (nm == "D") pD else pE)
  drawn <- b$data[[2]]$label
  record_check(paste0(nm, "_drawn_totals"), nrow(b$data[[2]]) == nrow(st) &&
                 setequal(sub(" .*$", "", drawn), fmt_n(st$total)))
  ## drawn rectangles: per group, light + mid + dark (gains) - removed box = latest total
  rr <- b$data[[1]] |> dplyr::mutate(w = xmax - xmin) |> dplyr::group_by(y = round((ymin + ymax) / 2)) |>
    dplyr::summarise(drawn = sum(w), .groups = "drop")
  lost_w <- if (nrow(b$data[[3]])) b$data[[3]] |> dplyr::mutate(y = round((ymin + ymax) / 2), lw = xmax - xmin) |>
    dplyr::select(y, lw) else tibble::tibble(y = numeric(), lw = numeric())
  rr <- dplyr::left_join(rr, lost_w, by = "y") |> dplyr::mutate(lw = tidyr::replace_na(lw, 0), net = drawn - lw)
  lev <- if (nm == "D") igbp_levels else cont_levels
  exp_tot <- st$total[match(rev(lev)[rr$y], st$group)]
  x_lim_max <- if (nm == "D") 1500 else 3800
  record_check(paste0(nm, "_number_anchors_inside_axis"), all(b$data[[2]]$x < x_lim_max * 0.9))
  record_check(paste0(nm, "_drawn_segments_net_equal_totals"), isTRUE(all.equal(rr$net, as.numeric(exp_tot))))
}
## D: group totals at the latest listing equal the latest listing's own IGBP totals.
latest_igbp <- L[[i_last]] |> dplyr::count(igbp, wt = sy, name = "sy")
record_check("D_latest_by_class_matches_latest_listing",
             all(st_igbp$total[match(latest_igbp$igbp, st_igbp$group)] == latest_igbp$sy))
## Segment 1 by the 28 March listing's own IGBP classes, for the report.
first_own_igbp <- L[[i_first]] |> dplyr::count(igbp, wt = sy, name = "sy_28mar_own_class")

seg_legend <- function(what) paste0(
  "Site-years listed on the FLUXNET Shuttle by ", what, ", as of ", day_text(LATEST), ". Each bar has three segments: ",
  "site-years listed on 28 March 2026 (light), added by 28 April 2026 (mid), and added after 28 April 2026 (dark). ",
  "Each site is counted in one ", what, " throughout, and each segment is the change in that group's site-years between ",
  "listings, so a site that gained years after 28 April contributes to the dark segment as well. Numbers give the total at ",
  "the latest listing. Site-years of sites listed on 28 April but absent from the latest listing are not part of the ",
  "dark segment; where a bar has any, they are drawn as a dashed white box at the bar's end (bar minus box = latest total) ",
  "and named in its number. ")
save_fig(pD, "cand_D_siteyears_by_igbp", c(FILES, GROWTH, "R/plot_constants.R"),
  paste0(seg_legend("IGBP class"), "Classes in the paper's IGBP order; the square beside each class is its paper colour ",
         "(PAPER_IGBP_COLOURS, R/plot_constants.R). A site's class is its igbp value in the latest listing in which it ",
         "appears (", nrow(igbp_changes), " sites change class between listings). ", common_listing_note),
  notes = "Candidate D. IGBP order and colours read from R/plot_constants.R (PAPER_IGBP_ORDER, PAPER_IGBP_COLOURS); CLAUDE.md itself has no IGBP palette.")
save_fig(pE, "cand_E_siteyears_by_continent", c(FILES, GROWTH),
  paste0(seg_legend("continent"), "Continent from the country code in the site_id prefix (ISO 3166-1 alpha-2, ",
         "UN regions via the countrycode package; 'UK' assigned to the United Kingdom by hand; North America includes ",
         "Central America and the Caribbean). Continents ordered by total. ", common_listing_note),
  notes = "Candidate E. Continent from the site_id country prefix, as the task asked (country code, not hub).")

## ---- F: world map by first listing ------------------------------------------------
first_k <- dplyr::bind_rows(lapply(seq_along(L), function(i) tibble::tibble(site_id = L[[i]]$site_id, k = i))) |>
  dplyr::group_by(site_id) |> dplyr::summarise(k_first = min(k), .groups = "drop")
map_sites <- L[[i_last]] |>
  dplyr::select(site_id, data_hub, location_lat, location_long) |>
  dplyr::left_join(first_k, by = "site_id") |>
  dplyr::mutate(when = factor(dplyr::case_when(DATES[k_first] == D_FIRST ~ MAP_LEVELS[1],
                                               DATES[k_first] <= D_APR ~ MAP_LEVELS[2],
                                               TRUE ~ MAP_LEVELS[3]), levels = MAP_LEVELS),
                lat = as.numeric(location_lat), lon = as.numeric(location_long)) |>
  dplyr::arrange(when)          # after-April sites drawn last, i.e. on top
stopifnot(!anyNA(map_sites$lat), !anyNA(map_sites$lon))
n_when <- table(map_sites$when)
map_labels <- setNames(sprintf("%s (%s sites)", MAP_LEVELS, fmt_n(as.integer(n_when[MAP_LEVELS]))), MAP_LEVELS)
## Not drawn: sites in an earlier listing but not in the latest one.
not_latest <- setdiff(unlist(lapply(L, `[[`, "site_id")), L[[i_last]]$site_id)

EQE <- "+proj=eqearth +lon_0=0 +datum=WGS84 +units=m +no_defs"
world <- rnaturalearth::ne_countries(scale = "small", returnclass = "sf") |>
  dplyr::filter(continent != "Antarctica") |> sf::st_transform(EQE)
pts <- sf::st_as_sf(map_sites, coords = c("lon", "lat"), crs = 4326) |> sf::st_transform(EQE)
bb <- sf::st_bbox(world)
pF <- ggplot() +
  geom_sf(data = world, fill = "#E4E4E4", colour = "white", linewidth = 0.2) +
  geom_sf(data = pts, aes(fill = when), shape = 21, size = 2.6, colour = "white", stroke = 0.35) +
  scale_fill_manual(values = MAP_COLOURS, labels = map_labels, name = "First listed:", drop = FALSE) +
  coord_sf(crs = EQE, datum = NA, expand = FALSE,
           xlim = c(bb["xmin"], bb["xmax"]), ylim = c(-6.3e6, bb["ymax"])) +
  guides(fill = guide_legend(override.aes = list(size = 5))) +
  theme_void(base_size = PT_TEXT) +
  theme(text = element_text(colour = INK, size = PT_TEXT),
        legend.position = "bottom", legend.text = element_text(size = PT_TEXT),
        legend.title = element_text(size = PT_TEXT), legend.margin = margin(4, 0, 0, 0),
        plot.background = element_rect(fill = "white", colour = NA), plot.margin = margin(6, 6, 6, 6))
record_check("F_points_equal_latest_sites", nrow(map_sites) == sum(growth$n_sites[growth$listing_date == LATEST]))
record_check("F_after_april_drawn_last", all(diff(as.integer(map_sites$when)) >= 0))
record_check("F_categories_match_site_counts", {
  s_first <- sum(growth$n_sites[growth$listing_date == D_FIRST])
  in_first <- sum(map_sites$site_id %in% L[[i_first]]$site_id)
  as.integer(n_when[1]) == in_first && in_first <= s_first
})
save_fig(pF, "cand_F_map_first_listed", c(FILES, GROWTH),
  paste0("The ", fmt_n(nrow(map_sites)), " sites in the latest FLUXNET Shuttle listing (", day_text(LATEST), "), ",
         "coloured by the first listing in which each appears: 28 March 2026, by 28 April 2026 (2, 14 or 28 April), ",
         "or after 28 April 2026; sites first listed after 28 April are drawn on top. Coordinates from the latest ",
         "listing. Sites listed earlier but not in the latest listing (", length(not_latest), ": ",
         paste(not_latest, collapse = ", "), ") are not shown. Equal Earth projection; country outlines from ",
         "Natural Earth (1:110m, via rnaturalearth), Antarctica omitted. ", common_listing_note),
  notes = "Candidate F. Natural Earth 1:110m country polygons from the installed rnaturalearth/rnaturalearthdata packages (no download).")

## ---- Contact sheet ----------------------------------------------------------------
cands <- c(A = "cand_A_siteyears_by_hub", B = "cand_B_sites_by_hub", C = "cand_C_siteyears_per_hub",
           D = "cand_D_siteyears_by_igbp", E = "cand_E_siteyears_by_continent", F = "cand_F_map_first_listed")
cs_path <- sm_assert_writable(file.path(OUT, "contact_sheet.png"))
grDevices::png(cs_path, width = 18, height = 7.6, units = "in", res = 120, bg = "white")
grid::grid.newpage()
lay <- grid::grid.layout(2, 3)
grid::pushViewport(grid::viewport(layout = lay))
for (k in seq_along(cands)) {
  img <- png::readPNG(file.path(OUT, paste0(cands[[k]], ".png")))
  grid::pushViewport(grid::viewport(layout.pos.row = (k - 1) %/% 3 + 1, layout.pos.col = (k - 1) %% 3 + 1))
  grid::grid.rect(gp = grid::gpar(col = NA, fill = "white"))
  grid::grid.raster(img, x = 0.5, y = 0.46, height = grid::unit(0.86, "npc"))
  grid::grid.rect(x = 0.5, y = 0.46, width = grid::unit(0.86 * FIG_W / FIG_H, "snpc"), height = grid::unit(0.86, "npc"),
                  gp = grid::gpar(col = "#BBBBBB", fill = NA, lwd = 0.8))
  grid::grid.text(paste0(names(cands)[k], "  ", cands[[k]]), x = 0.03, y = 0.955, hjust = 0,
                  gp = grid::gpar(fontsize = 16, fontface = "bold", col = INK))
  grid::popViewport()
}
invisible(grDevices::dev.off())
write_meta(cs_path, c(file.path(OUT, paste0(cands, ".png")), SCRIPT),
           notes = "Contact sheet of townhall candidates A-F (thumbnails of the PNGs).")

## ---- Report helpers -----------------------------------------------------------------
cat("\n==== CHECKS ====\n"); print(unlist(checks))
cat("\n==== LABELS ====\n")
for (nm in c("A", "B")) {
  X <- get(nm)
  for (k in seq_len(nrow(X$labels))) cat(nm, format(X$labels$step_date[k]), "|", gsub("\n", " / ", X$labels$text[k]), "\n")
  print(as.data.frame(X$ends |> dplyr::select(listing_date, total)))
}
for (k in seq_len(nrow(c_lab))) cat("C", c_lab$data_hub[k], format(c_lab$step_date[k]), "|", gsub("\n", " / ", c_lab$text[k]), "\n")
print(as.data.frame(c_ends |> dplyr::select(data_hub, listing_date, total)))
cat("\n==== COMPONENTS ====\n"); print(as.data.frame(comp |> dplyr::select(-sites)), right = FALSE)
cat("\n==== D (IGBP) ====\n"); print(as.data.frame(st_igbp |> dplyr::arrange(factor(group, levels = IGBP_ORDER))))
print(as.data.frame(first_own_igbp))
cat("\n==== E (continent) ====\n"); print(as.data.frame(st_cont |> dplyr::arrange(dplyr::desc(total))))
print(as.data.frame(prefix_map), right = FALSE)
cat("\n==== IGBP changes ====\n"); print(as.data.frame(igbp_changes))
cat("\n==== F ====\n"); print(n_when); cat("Not in latest:", not_latest, "\n")
neg <- per_site |> dplyr::filter(seg1 < 0 | seg2 < 0 | seg3 < 0)
cat("\n==== Per-site negative contributions ====\n"); print(as.data.frame(neg |> dplyr::select(site_id, igbp, continent, seg1, seg2, seg3)))
