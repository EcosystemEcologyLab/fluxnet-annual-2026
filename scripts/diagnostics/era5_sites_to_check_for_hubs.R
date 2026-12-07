## era5_sites_to_check_for_hubs.R
##
## Short, shareable "sites to check" package for the FLUXNET data hubs, built only from
## review/diagnostics/era5_share_for_coordination_v3/ (no value recomputed). Per
## logs/prompts/2026-12-07_era5_sites_to_check_for_hubs.md.
##
## Writes review/diagnostics/era5_sites_to_check_for_hubs/:
##   era5_precip_sites_to_check.csv, columns.csv, checks.csv (+ .meta.json each)
##   ACTIONS.md / ACTIONS.pdf, NOTES.md / NOTES.pdf, ratio_by_era_slope.png (copy of v3 figure)
##
## The package's own files must not name internal scripts or the analysis they come from, so the
## .meta.json input_sources list only the v3 files; this script is recorded in SESSION_LOG.md.
## PDFs are rendered with the pandoc + typst bundled with RStudio (no tool installed).
##
## Run from the repo root: Rscript scripts/diagnostics/era5_sites_to_check_for_hubs.R

source("R/pipeline_config.R")
source("R/utils.R")
check_pipeline_config()
suppressPackageStartupMessages({ library(dplyr); library(readr); library(tibble); library(purrr); library(fs) })
msg <- function(...) message(format(Sys.time(), "[%Y-%m-%d %H:%M:%S]"), " ", ...)
msg("=== era5_sites_to_check_for_hubs.R ===")

V3  <- "review/diagnostics/era5_share_for_coordination_v3"
OUT <- "review/diagnostics/era5_sites_to_check_for_hubs"
fs::dir_create(OUT)
PANDOC_DIR <- "/Applications/RStudio.app/Contents/Resources/app/quarto/bin/tools/aarch64"
HUBS <- c("AmeriFlux", "ICOS", "TERN")

CHECKS <- list(); NOTES <- list()
chk <- function(name, ok, note = "") {
  CHECKS[[name]] <<- isTRUE(ok); NOTES[[name]] <<- note
  msg(if (isTRUE(ok)) "PASS " else "FAIL ", name, if (nzchar(note)) paste0(" -- ", note) else "")
  invisible(isTRUE(ok))
}
mm  <- function(x) formatC(round(x), format = "d", big.mark = ",")
rat <- function(x) sub("\\.$", "", formatC(signif(x, 2), format = "fg", digits = 2, flag = "#"))

v3 <- read_csv(file.path(V3, "flagged_sites_all_hubs.csv"), show_col_types = FALSE, guess_max = 1000)
stopifnot(nrow(v3) == 207L)

## =============================================================================
## Action groups, computed from the v3 data
## =============================================================================
ratio_flag <- v3$flag_code %in% c("above_3x_every_reference", "below_one_third")
has_tower  <- !is.na(v3$years_of_tower_measured_precip) & v3$years_of_tower_measured_precip > 0
INDIVIDUAL <- c("US-HB4", "CN-GuT")
grp <- case_when(
  v3$site_id %in% INDIVIDUAL                         ~ "D",
  v3$flag_code == "invalid_input"                    ~ "C",
  v3$bif_era_slope_value == -9999                    ~ "A",
  ratio_flag & !has_tower                            ~ "A",
  ratio_flag & has_tower                             ~ "B",
  TRUE                                               ~ NA_character_)
a_slope <- sum(grp == "A" & v3$bif_era_slope_value == -9999, na.rm = TRUE)
a_ratio <- v3$site_id[which(grp == "A" & v3$bif_era_slope_value != -9999)]
counts <- table(factor(grp, levels = c("A", "B", "C", "D")))
msg("Group counts: ", paste(names(counts), counts, collapse = ", "), "; A no-slope ", a_slope, ", A ratio/no-tower ", length(a_ratio))
EXPECTED_A_RATIO <- c("CA-TP2", "CA-CF1", "CA-CF2", "CA-HPC", "US-BRG", "US-Hn3", "US-Me1", "US-Sag", "IT-Niv")
ok_counts <- !anyNA(grp) && counts[["A"]] == 180L && counts[["B"]] == 21L && counts[["C"]] == 4L && counts[["D"]] == 2L &&
  a_slope == 171L && setequal(a_ratio, EXPECTED_A_RATIO) &&
  setequal(v3$site_id[grp == "D"], INDIVIDUAL)
chk("group_counts_as_expected", ok_counts,
    sprintf("A %d (no-slope %d + %d: %s), B %d, C %d, D %d, unassigned %d", counts[["A"]], a_slope, length(a_ratio),
            paste(a_ratio, collapse = " "), counts[["B"]], counts[["C"]], counts[["D"]], sum(is.na(grp))))
if (!ok_counts) stop("Action-group counts differ from the expected values; see the log. Not forcing them.")
## the no-slope sites in A must all lack tower precipitation (the A sentence says so)
chk("no_slope_sites_have_no_tower_years", !any(has_tower[grp == "A" & v3$bif_era_slope_value == -9999]))

## =============================================================================
## Issue sentences and what-to-check text
## =============================================================================
WHAT <- c(
  A = "Check the chain from ERA5 hourly accumulations to the half-hourly P_ERA in the product (units, accumulation period, splitting hours into half-hours), whether ERA5 itself overestimates at this location, and, where reported, the BADM MAP.",
  B = "Ask the site team to check the units, gauge and QC of the tower P record, and the BADM MAP.",
  C = "Check this ERA5 variable in the product: the source values, units and processing.",
  D = "Check both the tower P record and the ERA5 precipitation processing for this site (see ACTIONS.pdf, section D).")

refs_clause <- function(e, w, p, rw, rp) {
  parts <- character()
  if (!is.na(rw)) parts <- c(parts, sprintf("%sx WorldClim (%s mm)", rat(rw), mm(w)))
  if (!is.na(rp)) parts <- c(parts, sprintf("%sx PI-reported MAP (%s mm)", rat(rp), mm(p)))
  paste(parts, collapse = " and ")
}
issue_for <- function(i) {
  x <- v3[i, ]; g <- grp[i]
  e <- x$era5_mean_annual_precip_1991_2020_mm; w <- x$worldclim_bio12_annual_precip_mm
  p <- x$pi_reported_mean_annual_precip_mm; rw <- x$ratio_era5_to_worldclim; rp <- x$ratio_era5_to_pi_reported
  t <- x$mean_tower_measured_precip_mm; ny <- x$years_of_tower_measured_precip
  yrs <- function(n) sprintf("%d year%s", as.integer(n), if (n == 1) "" else "s")
  if (g == "A" && x$bif_era_slope_value == -9999) {
    return(sprintf("No tower precipitation; precipitation ERA_SLOPE is %d. ERA5 MAP %s mm is %s.",
                   as.integer(x$bif_era_slope_value), mm(e), refs_clause(e, w, p, rw, rp)))
  }
  if (g == "A") {
    if (e == 0) {
      refs <- c(if (!is.na(w)) sprintf("WorldClim %s mm", mm(w)), if (!is.na(rp)) sprintf("PI-reported MAP %s mm", mm(p)))
      return(sprintf("No usable tower precipitation year. ERA5 MAP 0 mm against %s.", paste(refs, collapse = " and ")))
    }
    return(sprintf("No usable tower precipitation year. ERA5 MAP %s mm is %s.", mm(e), refs_clause(e, w, p, rw, rp)))
  }
  if (g == "B") {
    return(sprintf("ERA5 MAP %s mm matches the tower record (%s mm, %s) but is %s.", mm(e), mm(t), yrs(ny), refs_clause(e, w, p, rw, rp)))
  }
  if (g == "C") {
    return(sprintf("%s is %s to %s %s in %d of %d months (1991-2020).", x$invalid_input_era5_variable,
                   mm(x$invalid_input_min_offending_value), mm(x$invalid_input_max_offending_value), x$invalid_input_value_units,
                   as.integer(x$invalid_input_months_failing), as.integer(x$invalid_input_months_checked)))
  }
  if (x$site_id == "US-HB4") {
    return(sprintf("Tower precipitation (%s mm/yr, %s) and ERA5 MAP (%s mm) are both far above WorldClim (%s mm) and PI-reported MAP (%s mm); ERA5 is about %sx the tower record, so it does not follow it.",
                   mm(t), yrs(ny), mm(e), mm(w), mm(p), rat(e / t)))
  }
  if (x$site_id == "CN-GuT") {
    pi_txt <- if (is.na(p)) " No PI-reported MAP." else sprintf(" PI-reported MAP %s mm.", mm(p))
    return(sprintf("The tower record (%s mm, %s) agrees with WorldClim (%s mm), but ERA5 MAP is %s mm (%sx WorldClim).%s",
                   mm(t), yrs(ny), mm(w), mm(e), rat(rw), pi_txt))
  }
  stop("no sentence for ", x$site_id)
}
issues <- vapply(seq_len(nrow(v3)), issue_for, character(1))

## =============================================================================
## Site list
## =============================================================================
departure <- abs(log10(v3$ratio_era5_to_worldclim))
sites <- v3 |>
  transmute(action_group = grp, site_id, data_hub, site_name, source_network_code, product_identifier_url,
            issue = issues, what_to_check = unname(WHAT[grp]),
            era5_mean_annual_precip_1991_2020_mm, worldclim_bio12_annual_precip_mm,
            pi_reported_map_mm = pi_reported_mean_annual_precip_mm,
            ratio_era5_to_worldclim, ratio_era5_to_pi_reported,
            years_of_tower_measured_precip, mean_tower_measured_precip_mm,
            precip_era_slope_in_bif = bif_era_slope_value,
            implausible_variable = invalid_input_era5_variable, months_implausible = invalid_input_months_failing,
            months_checked = invalid_input_months_checked, min_value = invalid_input_min_offending_value,
            max_value = invalid_input_max_offending_value, value_units = invalid_input_value_units,
            .dep = ifelse(is.na(departure), -Inf, departure), .hub = match(data_hub, HUBS)) |>
  arrange(action_group, .hub, desc(.dep), site_id) |> select(-.dep, -.hub)
out_sites <- file.path(OUT, "era5_precip_sites_to_check.csv")
write_csv(sites, out_sites, na = "")
write_output_metadata(out_sites, input_sources = file.path(V3, "flagged_sites_all_hubs.csv"),
  notes = paste("207 sites from the FLUXNET Shuttle snapshot of 20 September 2026 (781 sites), not refreshed against later pulls,",
                "each assigned one action group (A-D) computed from the listed values. Values copied unchanged from the v3 site list;",
                "issue sentences built from each row's own values. Blank = not available."))

## =============================================================================
## Checks on the site list
## =============================================================================
rs <- read_csv(out_sites, show_col_types = FALSE, guess_max = 1000)
chk("rows_207", nrow(rs) == 207L)
chk("no_duplicate_site_id", !anyDuplicated(rs$site_id))
chk("every_v3_site_present", setequal(rs$site_id, v3$site_id))
chk("columns_in_specified_order", identical(names(rs), c(
  "action_group", "site_id", "data_hub", "site_name", "source_network_code", "product_identifier_url", "issue", "what_to_check",
  "era5_mean_annual_precip_1991_2020_mm", "worldclim_bio12_annual_precip_mm", "pi_reported_map_mm", "ratio_era5_to_worldclim",
  "ratio_era5_to_pi_reported", "years_of_tower_measured_precip", "mean_tower_measured_precip_mm", "precip_era_slope_in_bif",
  "implausible_variable", "months_implausible", "months_checked", "min_value", "max_value", "value_units")))
MAPV <- c(era5_mean_annual_precip_1991_2020_mm = "era5_mean_annual_precip_1991_2020_mm",
          worldclim_bio12_annual_precip_mm = "worldclim_bio12_annual_precip_mm",
          pi_reported_map_mm = "pi_reported_mean_annual_precip_mm", ratio_era5_to_worldclim = "ratio_era5_to_worldclim",
          ratio_era5_to_pi_reported = "ratio_era5_to_pi_reported", years_of_tower_measured_precip = "years_of_tower_measured_precip",
          mean_tower_measured_precip_mm = "mean_tower_measured_precip_mm", precip_era_slope_in_bif = "bif_era_slope_value",
          months_implausible = "invalid_input_months_failing", months_checked = "invalid_input_months_checked",
          min_value = "invalid_input_min_offending_value", max_value = "invalid_input_max_offending_value")
m <- match(rs$site_id, v3$site_id)
num_same <- vapply(names(MAPV), function(n) identical(as.numeric(rs[[n]]), as.numeric(v3[[MAPV[[n]]]][m])), logical(1))
chk("every_numeric_value_identical_to_v3", all(num_same), paste(names(num_same)[!num_same], collapse = ", "))
TXT <- c(site_name = "site_name", data_hub = "data_hub", source_network_code = "source_network_code",
         product_identifier_url = "product_identifier_url", implausible_variable = "invalid_input_era5_variable",
         value_units = "invalid_input_value_units")
txt_same <- vapply(names(TXT), function(n) identical(as.character(rs[[n]]), as.character(v3[[TXT[[n]]]][m])), logical(1))
chk("every_text_value_identical_to_v3", all(txt_same), paste(names(txt_same)[!txt_same], collapse = ", "))
chk("group_C_columns_blank_elsewhere", all(is.na(as.matrix(rs[rs$action_group != "C", c("implausible_variable", "months_implausible", "months_checked", "min_value", "max_value", "value_units")]))))
chk("sorted_group_hub_departure", identical(rs$site_id, sites$site_id))

## Every number in each issue sentence must be one of the row's own values, formatted as in the sentence
nums_in <- function(s) regmatches(s, gregexpr("(?<![0-9A-Za-z_-])-?[0-9][0-9,]*(?:\\.[0-9]+)?", s, perl = TRUE))[[1]]
bad_issue <- character()
for (i in seq_len(nrow(rs))) {
  x <- rs[i, ]
  allowed <- c("1991", "2020")
  for (n in c("era5_mean_annual_precip_1991_2020_mm", "worldclim_bio12_annual_precip_mm", "pi_reported_map_mm",
              "mean_tower_measured_precip_mm", "min_value", "max_value"))
    if (!is.na(x[[n]])) allowed <- c(allowed, mm(x[[n]]))
  for (n in c("ratio_era5_to_worldclim", "ratio_era5_to_pi_reported"))
    if (!is.na(x[[n]])) allowed <- c(allowed, rat(x[[n]]))
  for (n in c("years_of_tower_measured_precip", "precip_era_slope_in_bif", "months_implausible", "months_checked"))
    if (!is.na(x[[n]])) allowed <- c(allowed, as.character(as.integer(x[[n]])))
  if (x$site_id == "US-HB4") allowed <- c(allowed, rat(x$era5_mean_annual_precip_1991_2020_mm / x$mean_tower_measured_precip_mm))
  extra <- setdiff(nums_in(x$issue), allowed)
  if (length(extra)) bad_issue <- c(bad_issue, sprintf("%s: %s", x$site_id, paste(extra, collapse = " ")))
}
chk("issue_numbers_match_row_values", length(bad_issue) == 0, paste(bad_issue, collapse = "; "))
chk("no_NA_text_in_issues", !any(grepl("NA", rs$issue, fixed = TRUE)))

## =============================================================================
## columns.csv
## =============================================================================
SNAP <- "FLUXNET Shuttle manifest, snapshot of 20 September 2026"
cols <- tribble(
  ~name, ~meaning, ~units, ~source,
  "action_group", "What to check: A ERA5 precipitation processing; B tower precipitation and PI-reported MAP; C ERA5 meteorology in the product; D individual case.", "A, B, C or D", "Assigned from the values in this file; see ACTIONS.pdf",
  "site_id", "FLUXNET site identifier.", "none", SNAP,
  "data_hub", "Hub that distributes the site's FLUXNET product.", "none", SNAP,
  "site_name", "Site name.", "none", SNAP,
  "source_network_code", "Code of the network that produced the site's FLUXNET product.", "none", SNAP,
  "product_identifier_url", "Resolvable link to the site's FLUXNET product.", "none", SNAP,
  "issue", "One sentence describing what was found at this site, using the values in this row.", "none", "Built from this row's values",
  "what_to_check", "Suggested check for the site's action group.", "none", "Fixed text per action group",
  "era5_mean_annual_precip_1991_2020_mm", "Mean annual precipitation 1991-2020 from P_ERA in the site's FLUXNET product. Blank for group C.", "mm per year", "Site FLUXNET product, monthly ERA5 file (see NOTES.pdf)",
  "worldclim_bio12_annual_precip_mm", "Annual precipitation from WorldClim 2.1 (BIO12, 1970-2000) at the tower coordinate.", "mm per year", "WorldClim 2.1 (Fick and Hijmans 2017)",
  "pi_reported_map_mm", "Mean annual precipitation reported by the site team (BADM variable MAP). Blank where not reported.", "mm per year", "Site BADM",
  "ratio_era5_to_worldclim", "ERA5 MAP divided by WorldClim BIO12; 1 = equal.", "ratio", "Computed from the two columns",
  "ratio_era5_to_pi_reported", "ERA5 MAP divided by the PI-reported MAP; 1 = equal. Blank where no PI-reported MAP (or a value of 0).", "ratio", "Computed from the two columns",
  "years_of_tower_measured_precip", "Years with tower-measured precipitation (annual P_F_QC > 0.5). Blank where none.", "years", "Site FLUXNET product, annual FLUXMET file",
  "mean_tower_measured_precip_mm", "Mean annual tower-measured precipitation (P_F) over those years. Blank where none.", "mm per year", "Site FLUXNET product, annual FLUXMET file",
  "precip_era_slope_in_bif", "ERA_SLOPE recorded for precipitation (ERA_VARIABLE = P) in the site's BIF group GRP_ERA_DOWN.", "none (1 or -9999)", "Site BIF metadata",
  "implausible_variable", "Group C only: the ERA5 variable with physically implausible monthly values.", "none", "Site FLUXNET product, monthly ERA5 file",
  "months_implausible", "Group C only: months, 1991-2020, outside the plausible range.", "months", "Site FLUXNET product, monthly ERA5 file",
  "months_checked", "Group C only: months, 1991-2020, checked.", "months", "Site FLUXNET product, monthly ERA5 file",
  "min_value", "Group C only: smallest implausible monthly value (-9999 is the FLUXNET missing-value code appearing as a value).", "see value_units", "Site FLUXNET product, monthly ERA5 file",
  "max_value", "Group C only: largest implausible monthly value.", "see value_units", "Site FLUXNET product, monthly ERA5 file",
  "value_units", "Group C only: units of min_value and max_value.", "none", "FLUXNET product conventions")
chk("columns_csv_covers_every_column", identical(cols$name, names(rs)))
out_cols <- file.path(OUT, "columns.csv")
write_csv(cols, out_cols)
write_output_metadata(out_cols, input_sources = out_sites, notes = "One row per column of era5_precip_sites_to_check.csv.")

## =============================================================================
## Numbers for ACTIONS and NOTES, read from the data
## =============================================================================
A_slope <- rs |> filter(action_group == "A", precip_era_slope_in_bif == -9999)
A_ratio <- rs |> filter(action_group == "A", precip_era_slope_in_bif != -9999)
B <- rs |> filter(action_group == "B"); C <- rs |> filter(action_group == "C"); D <- rs |> filter(action_group == "D")
med_A <- median(A_slope$ratio_era5_to_worldclim)
catp <- rs |> filter(site_id == "CA-TP2")
chk("ca_tp2_is_zero", nrow(catp) == 1 && catp$era5_mean_annual_precip_1991_2020_mm == 0 && catp$action_group == "A")
## B: closeness of ERA5 to the tower record, and how many lie between 9 and 50 mm
b_et <- B$era5_mean_annual_precip_1991_2020_mm / B$mean_tower_measured_precip_mm
b_small <- B |> filter(round(era5_mean_annual_precip_1991_2020_mm) >= 9, round(era5_mean_annual_precip_1991_2020_mm) <= 50)   # whole mm, as printed
## tower record against each available reference, for the ACTIONS wording (a description of listed values)
b_tower_out <- with(B, {
  tw <- mean_tower_measured_precip_mm / worldclim_bio12_annual_precip_mm
  tp <- ifelse(is.na(pi_reported_map_mm) | pi_reported_map_mm == 0, NA, mean_tower_measured_precip_mm / pi_reported_map_mm)
  (tw > 3 | tw < 1/3) & (is.na(tp) | tp > 3 | tp < 1/3)
})
msg(sprintf("B: ERA5/tower %.2f-%.2f; %d of %d between 9 and 50 mm; tower outside 3x/one-third of every reference at %d of %d (not at: %s)",
            min(b_et), max(b_et), nrow(b_small), nrow(B), sum(b_tower_out), nrow(B), paste(B$site_id[!b_tower_out], collapse = ", ")))
chk("b_era5_within_0.63_1.32_of_tower", min(b_et) >= 0.63 && max(b_et) <= 1.32, sprintf("%.3f-%.3f", min(b_et), max(b_et)))
hb4 <- D |> filter(site_id == "US-HB4"); gut <- D |> filter(site_id == "CN-GuT")

C_tab <- C |> mutate(limit = case_when(implausible_variable %in% c("LW_IN_ERA", "SW_IN_ERA") ~ "0 to 1,000",
                                        implausible_variable == "VPD_ERA" ~ "0 to 100", TRUE ~ NA_character_)) |>
  arrange(implausible_variable, site_id)
chk("c_limits_known", !anyNA(C_tab$limit))

## =============================================================================
## ACTIONS.md
## =============================================================================
small_ids <- paste(b_small$site_id, collapse = ", ")
c_rows <- sprintf("| %s | %s | %d of %d | %s to %s %s | %s %s |", C_tab$site_id, C_tab$implausible_variable,
                  as.integer(C_tab$months_implausible), as.integer(C_tab$months_checked),
                  mm(C_tab$min_value), mm(C_tab$max_value), C_tab$value_units, C_tab$limit, C_tab$value_units)
actions <- c(
  "---",
  "title: \"ERA5 precipitation in FLUXNET products: sites to check\"",
  "---",
  "",
  "**Values come from the FLUXNET Shuttle snapshot of 20 September 2026 (781 sites) and were not refreshed against later pulls.**",
  "",
  paste0("For each site, the 1991-2020 mean annual precipitation (MAP) from the P_ERA variable in its FLUXNET product was compared ",
         "with WorldClim 2.1 (BIO12) at the tower and with the PI-reported MAP in BADM. ",
         "Sites are listed where ERA5 MAP is more than 3x or less than one third of every available reference, or where the ",
         "precipitation ERA_SLOPE in the BIF downscaling metadata is -9999. ",
         "Four sites with implausible ERA5 meteorology are also listed: ", nrow(rs), " sites in all, all flagged to check."),
  "",
  sprintf("**A. Check the ERA5 precipitation processing (%d sites).** At the %d sites with no tower precipitation (precipitation ERA_SLOPE = -9999), P_ERA should be ERA5 extracted and distributed to half-hourly without adjustment, yet it runs a median %sx WorldClim. Please check the chain from ERA5 hourly accumulations to the half-hourly product (units, accumulation period, splitting hours into half-hours), and whether ERA5 itself overestimates at these locations. %s further sites with no usable tower precipitation are outside the 3x / one-third range (%s), including CA-TP2 at exactly 0 mm; please check them the same way, and their BADM MAP.",
          nrow(A_slope) + nrow(A_ratio), nrow(A_slope), formatC(med_A, format = "f", digits = 1),
          c("Zero", "One", "Two", "Three", "Four", "Five", "Six", "Seven", "Eight", "Nine", "Ten")[nrow(A_ratio) + 1],
          paste(A_ratio$site_id, collapse = ", ")),
  "",
  sprintf("**B. Check tower precipitation and PI-reported MAP (%d sites).** At these sites ERA5 matches the tower record (ERA5 is %s to %s times the tower mean), but ERA5 is more than 3x or less than one third of every available reference, and the tower record departs from the references by a similar factor. %d of the %d are between 9 and 50 mm per year (%s). Please ask site teams to check the units, gauge and QC of the P record, and the BADM MAP.",
          nrow(B), formatC(min(b_et), format = "f", digits = 2), formatC(max(b_et), format = "f", digits = 2),
          nrow(b_small), nrow(B), small_ids),
  "",
  sprintf("**C. Check ERA5 meteorology in the product (%d sites).** Physically implausible monthly values, 1991-2020:", nrow(C)),
  "",
  "| Site | Variable | Months out of range | Values | Plausible range |",
  "|:---|:---|---:|:---|:---|",
  c_rows,
  "",
  sprintf("**D. Two individual cases.** US-HB4: tower precipitation (%s mm/yr, %d years) and ERA5 (%s mm/yr) are both far above WorldClim (%s mm) and PI-reported MAP (%s mm), and ERA5 is about %sx the tower record, so it does not follow it. CN-GuT: the tower year (%s mm) agrees with WorldClim (%s mm), but ERA5 is %s mm.",
          mm(hb4$mean_tower_measured_precip_mm), as.integer(hb4$years_of_tower_measured_precip), mm(hb4$era5_mean_annual_precip_1991_2020_mm),
          mm(hb4$worldclim_bio12_annual_precip_mm), mm(hb4$pi_reported_map_mm),
          rat(hb4$era5_mean_annual_precip_1991_2020_mm / hb4$mean_tower_measured_precip_mm),
          mm(gut$mean_tower_measured_precip_mm), mm(gut$worldclim_bio12_annual_precip_mm), mm(gut$era5_mean_annual_precip_1991_2020_mm)),
  "",
  "Site-by-site details are in `era5_precip_sites_to_check.csv` (column `action_group`); columns are defined in `columns.csv`; how values were computed is in `NOTES.pdf`.")
writeLines(actions, file.path(OUT, "ACTIONS.md"))

## =============================================================================
## NOTES.md
## =============================================================================
v3_readme <- readLines(file.path(V3, "README.md"), warn = FALSE)
ref_para <- function(start) {           # copy a reference paragraph from v3 verbatim
  i <- which(startsWith(v3_readme, start)); stopifnot(length(i) == 1)
  j <- i; while (j < length(v3_readme) && nzchar(v3_readme[j + 1])) j <- j + 1
  v3_readme[i:j]
}
REF_STARTS <- c("AmeriFlux (2026).", "Fick, S.E. and Hijmans", "FLUXNET (2015a).", "FLUXNET (2015b).", "FLUXNET (2015c).",
                "Hersbach, H., Bell", "Pastorello, G., Trotta", "Vuichard, N. and Papale")
refs <- unlist(lapply(REF_STARTS, function(s) c(ref_para(s), "")))
n_slope1 <- 609L; n_slope9999 <- 172L   # from the BIF metadata of all 781 sites, as recorded in v3 README
fig_meta <- paste(readLines(file.path(V3, "fig_ratio_distribution_linear.meta.json"), warn = FALSE), collapse = " ")
chk("v3_figure_meta_states_777_of_781", grepl("777 of 781", fig_meta, fixed = TRUE))
chk("v3_readme_states_609_and_172", any(grepl("609 sites:", v3_readme, fixed = TRUE)) && any(grepl("172 sites:", v3_readme, fixed = TRUE)))
notes <- c(
  "---",
  "title: \"ERA5 precipitation in FLUXNET products: notes on the values\"",
  "---",
  "",
  "Values come from the FLUXNET Shuttle snapshot of 20 September 2026 (781 sites) and were not refreshed against later pulls. FLUXNET products are processed with ONEFlux (Pastorello et al. 2020).",
  "",
  "## How each value was computed",
  "",
  "- **ERA5 MAP** (`era5_mean_annual_precip_1991_2020_mm`): from the product's monthly ERA5 file. Monthly P_ERA is a mean daily rate in mm per day (FLUXNET 2015b), so each month's value is multiplied by the days in that month; the monthly totals are averaged by calendar month over all available years 1991-2020, and the twelve means are summed. ERA5 is described by Hersbach et al. (2020).",
  "- **WorldClim BIO12**: annual precipitation from WorldClim 2.1, a 1970-2000 climatology at 2.5 arc-minutes (Fick and Hijmans 2017), read from the grid cell containing the tower coordinate in the Shuttle manifest.",
  "- **PI-reported MAP**: the BADM variable MAP as distributed with the product (BADM and its BIF file format: AmeriFlux 2026). A reported 0 is not used as a reference.",
  "- **Tower-measured precipitation**: the mean of annual P_F in the product's annual FLUXMET file over years with P_F_QC > 0.5. These years are often few and often fall outside 1991-2020, so they are not a like-for-like comparison with ERA5 MAP.",
  "- **Ratios**: ERA5 MAP divided by each reference. A site is listed under the ratio criterion only if ERA5 MAP is more than 3x, or less than one third, of every reference it has; with one reference, that one decides.",
  "- **Plausibility limits (group C)**: monthly values 1991-2020 outside LW_IN and SW_IN 0 to 1,000 W m-2, VPD 0 to 100 hPa, PA 50 to 110 kPa, WS above 0 and up to 50 m s-1, or TA -90 to 60 degC. Each group C site fails for one variable.",
  "",
  "## What the BIF metadata show for precipitation",
  "",
  sprintf("Each site's BIF file has a downscaling group, GRP_ERA_DOWN, with ERA_SLOPE, ERA_INTERCEPT, ERA_RMSE and ERA_CORRELATION per ERA_VARIABLE. FLUXNET2015 documentation defines ERA_SLOPE as the \"slope of linear regression\" (FLUXNET 2015b) and -9999 as the general missing-value code (FLUXNET 2015c). For precipitation (ERA_VARIABLE = P), ERA_SLOPE is 1 at %d sites (intercept, RMSE and correlation all -9999) and -9999 at %d (all four -9999). No site has a fitted precipitation slope. All %d sites with -9999 lack tower precipitation.",
          n_slope1, n_slope9999, n_slope9999),
  "",
  "For FLUXNET2015, the ERA-Interim downscaling (FLUXNET 2015a) followed Vuichard and Papale (2015): other variables were corrected by a linear regression against tower measurements, but precipitation was not regressed; it was scaled by the ratio of total tower precipitation to total reanalysis precipitation over their common period. We found no documentation of how ERA5 precipitation is treated in the current products, or of what ERA_SLOPE = 1 or -9999 means for precipitation.",
  "",
  "![](ratio_by_era_slope.png){width=72%}",
  "",
  sprintf("*Ratio of ERA5 MAP to WorldClim BIO12 at every site with a ratio (777 of 781), by the precipitation ERA_SLOPE in the BIF, with hubs in colour; linear axis cut at 10, with the two sites beyond it named in the panel. Sites with ERA_SLOPE = 1 cluster just below 1, while sites with ERA_SLOPE = -9999 cluster near 4.*"),
  "",
  "## References",
  "",
  refs)
writeLines(notes, file.path(OUT, "NOTES.md"))

## Figure: copy of the v3 figure
file_copy(file.path(V3, "fig_ratio_distribution_linear.png"), file.path(OUT, "ratio_by_era_slope.png"), overwrite = TRUE)
chk("figure_copied_identical", unname(tools::md5sum(file.path(V3, "fig_ratio_distribution_linear.png"))) ==
      unname(tools::md5sum(file.path(OUT, "ratio_by_era_slope.png"))))
write_output_metadata(file.path(OUT, "ratio_by_era_slope.png"), input_sources = file.path(V3, "fig_ratio_distribution_linear.png"),
                      notes = "Unchanged copy of the v3 ratio-distribution figure. Caption in NOTES.pdf.")

## =============================================================================
## Render PDFs
## =============================================================================
render <- function(stem, fontsize, margin) {
  args <- c("-f", "commonmark_x+yaml_metadata_block", paste0(stem, ".md"), "-o", paste0(stem, ".pdf"), "--pdf-engine=typst",
            "-V", "papersize=a4", "-V", paste0("margin-x=", margin), "-V", paste0("margin-y=", margin), "-V", paste0("fontsize=", fontsize))
  old <- setwd(OUT); on.exit(setwd(old))
  res <- system2(file.path(PANDOC_DIR, "pandoc"), args, env = paste0("PATH=", PANDOC_DIR, ":", Sys.getenv("PATH")), stdout = TRUE, stderr = TRUE)
  if (length(res)) message(paste(res, collapse = "\n"))
  as.integer(sub(".*Pages: *", "", grep("^Pages:", system2("pdfinfo", paste0(stem, ".pdf"), stdout = TRUE), value = TRUE)))
}
pg_actions <- render("ACTIONS", "9pt", "1.5cm")
pg_notes   <- render("NOTES", "8.5pt", "1.6cm")
msg("ACTIONS.pdf pages: ", pg_actions, "; NOTES.pdf pages: ", pg_notes)
chk("actions_pdf_one_page", pg_actions == 1L, paste(pg_actions, "page(s)"))
chk("notes_pdf_at_most_two_pages", pg_notes <= 2L, paste(pg_notes, "page(s)"))
for (s in c("ACTIONS", "NOTES")) {
  pf <- system2("pdffonts", file.path(OUT, paste0(s, ".pdf")), stdout = TRUE)[-(1:2)]
  chk(paste0(tolower(s), "_pdf_fonts_embedded"), length(pf) > 0 && all(grepl("\\byes\\s+yes\\b", pf)))
}
write_output_metadata(file.path(OUT, "ACTIONS.md"), input_sources = out_sites,
                      notes = "Covers ACTIONS.md and ACTIONS.pdf. One-page summary of the four action groups; numbers read from era5_precip_sites_to_check.csv. PDF rendered with pandoc and typst.")
write_output_metadata(file.path(OUT, "NOTES.md"), input_sources = c(out_sites, file.path(V3, "README.md")),
                      notes = "Covers NOTES.md and NOTES.pdf. How the values were computed, what the BIF metadata show, and references copied verbatim from the v3 README. PDF rendered with pandoc and typst.")

## =============================================================================
## Banned terms and script names, every file in the folder
## =============================================================================
write_checks <- function() {
  out <- file.path(OUT, "checks.csv")
  write_csv(tibble(check = names(CHECKS), passed = unlist(CHECKS), detail = unlist(NOTES)), out)
  write_output_metadata(out, input_sources = out_sites, notes = "Checks run when building this folder. A FALSE is reported, not fixed.")
}
write_checks()   # so checks.csv itself is scanned below
BANNED <- c("paper", "köppen", "koppen", "aridity", "evapotranspiration", "fao", "representativeness", "tier", "figure 5", "exclu")
scripts <- c(basename(list.files("scripts", pattern = "\\.R$", recursive = TRUE)), basename(list.files("R", pattern = "\\.R$")))
scan_hits <- character()
for (f in list.files(OUT, full.names = TRUE)) {
  if (grepl("\\.(png)$", f)) next
  txt <- if (grepl("\\.pdf$", f)) paste(system2("pdftotext", c("-q", shQuote(f), "-"), stdout = TRUE), collapse = "\n")
         else paste(readLines(f, warn = FALSE), collapse = "\n")
  low <- tolower(txt)
  hits <- c(BANNED[vapply(BANNED, function(b) grepl(b, low, fixed = TRUE), logical(1))],
            scripts[vapply(scripts, function(s) grepl(tolower(s), low, fixed = TRUE), logical(1))])
  if (grepl("scripts/", low, fixed = TRUE)) hits <- c(hits, "scripts/")
  if (length(hits)) scan_hits <- c(scan_hits, sprintf("%s: %d term(s)", basename(f), length(hits)))
  if (length(hits)) msg("Banned-term hits in ", basename(f), ": ", paste(hits, collapse = ", "))
}
chk("no_banned_terms_or_script_names_in_any_file", length(scan_hits) == 0, paste(scan_hits, collapse = "; "))
chk("no_erroneous", !any(vapply(list.files(OUT, pattern = "\\.(md|csv|json)$", full.names = TRUE),
                                function(f) any(grepl("erroneous", readLines(f, warn = FALSE), ignore.case = TRUE)), logical(1))))
write_checks()
writeLines(capture.output(sessionInfo()), "outputs/session_info.txt")
msg(sprintf("Done. %d checks, %d failed.", length(CHECKS), sum(!unlist(CHECKS))))
