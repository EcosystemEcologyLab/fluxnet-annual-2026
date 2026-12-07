## era5_share_v3.R
##
## Reorganises the committed ERA5 precipitation hand-off package v2
## (review/diagnostics/era5_share_for_coordination_v2/, built by
## scripts/diagnostics/era5_share_v2.R, commits 119ad37 and 6e942e2) into v3, for a
## FLUXNET-literate reader new to this repository. Per
## logs/prompts/2026-12-07_era5_handoff_v3.md.
##
## NO flag or value is recomputed. Site-level values are read from the v2 CSVs and
## only renamed, stacked, joined and described. The one figure that needs data
## outside the v2 CSVs -- the ratio-distribution figure, which covers all 781
## sites, not just the 207 flagged ones -- reads the same committed tables v2's
## figure read (unchanged since v2: checked with git in the session log), and the
## values it shares with the v2 site lists are checked equal below.
##
## Outputs: review/diagnostics/era5_share_for_coordination_v3/
##   flagged_sites_all_hubs.csv (+ .meta.json)
##   koppen_panel_dropped_sites.csv (+ .meta.json)
##   column_dictionary.csv (+ .meta.json)
##   fig_ratio_distribution_linear.png (+ .meta.json)   [v2 fig1 redrawn, linear axis]
##   fig_map_flagged_sites_by_tier.png (+ .meta.json)   [v2 fig2, copied unchanged]
##   checks.csv (+ .meta.json)
## README.md / README.pdf are written separately (README.md by hand; PDF by pandoc).
##
## Run from the repo root: Rscript scripts/diagnostics/era5_share_v3.R

source("R/pipeline_config.R")
source("R/utils.R")
check_pipeline_config()
suppressPackageStartupMessages({
  library(dplyr); library(readr); library(tidyr); library(ggplot2); library(fs); library(purrr); library(tibble)
})
msg <- function(...) message(format(Sys.time(), "[%Y-%m-%d %H:%M:%S]"), " ", ...)
msg("=== era5_share_v3.R ===")

V2 <- "review/diagnostics/era5_share_for_coordination_v2"
V3 <- "review/diagnostics/era5_share_for_coordination_v3"
SCRIPT <- "scripts/diagnostics/era5_share_v3.R"
fs::dir_create(V3)
HUBS <- c("AmeriFlux", "ICOS", "TERN")

CHECKS <- list(); NOTES <- list()
chk <- function(name, ok, note = "") {
  CHECKS[[name]] <<- isTRUE(ok); NOTES[[name]] <<- note
  msg(if (isTRUE(ok)) "PASS " else "FAIL ", name, if (nzchar(note)) paste0(" -- ", note) else "")
  invisible(isTRUE(ok))   # failures are recorded and reported, not fixed silently
}

## =============================================================================
## 1. Combined flagged-site list
## =============================================================================
v2_lists <- setNames(lapply(HUBS, function(h) read_csv(file.path(V2, sprintf("site_list_%s.csv", h)), show_col_types = FALSE)), HUBS)
v2_n <- vapply(v2_lists, nrow, integer(1))
stacked <- bind_rows(lapply(HUBS, function(h) v2_lists[[h]] |> mutate(data_hub = h, .after = site_id, .v2_row = row_number())))
chk("stacked_207_rows", nrow(stacked) == 207L, sprintf("%d rows", nrow(stacked)))
chk("hub_counts_104_99_4", identical(unname(v2_n[c("AmeriFlux", "ICOS", "TERN")]), c(104L, 99L, 4L)),
    paste(sprintf("%s %d", HUBS, v2_n), collapse = ", "))
chk("no_duplicate_site_id", !anyDuplicated(stacked$site_id))

inv <- read_csv(file.path(V2, "table_invalid_inputs.csv"), show_col_types = FALSE)
chk("invalid_table_4_rows", nrow(inv) == 4L)
chk("invalid_sites_are_flagged_invalid_input",
    setequal(inv$site_id, stacked$site_id[stacked$flag == "invalid_input"]))
chk("invalid_table_hub_matches_list",
    all(inv$data_hub == stacked$data_hub[match(inv$site_id, stacked$site_id)]))
UNITS <- c(LW_IN_ERA = "W m-2", VPD_ERA = "hPa")
inv_cols <- inv |>
  transmute(site_id,
            invalid_input_era5_variable = variable,
            invalid_input_plausible_range = threshold,
            invalid_input_months_failing = n_invalid_months,
            invalid_input_months_checked = n_total_months,
            invalid_input_min_offending_value = min_offending_value,
            invalid_input_max_offending_value = max_offending_value,
            invalid_input_value_units = unname(UNITS[variable]))
chk("invalid_units_known", !anyNA(inv_cols$invalid_input_value_units))

FLAG_TEXT <- c(
  no_slope                 = "no fitted slope recorded (ERA_SLOPE = -9999)",
  above_3x_every_reference = "above 3x every reference",
  below_one_third          = "below one third of every reference",
  invalid_input            = "implausible ERA5 input (non-precipitation variable)")
TIER_TEXT <- c(
  "1" = "1: implausible ERA5 input (non-precipitation variable)",
  "2" = "2: ERA5 above 3x every reference, or below one third of every reference",
  "3" = "3: no fitted slope; ERA5 above 3x both references",
  "4" = "4: no fitted slope; ERA5 above 3x the only reference available, or above 3x one of two references",
  "5" = "5: no fitted slope; ERA5 not above 3x any available reference")

flagged <- stacked |>
  left_join(inv_cols, by = "site_id") |>
  transmute(
    site_id, data_hub, site_name,
    source_network_code = product_source_network,
    fluxnet_product_file = fluxnet_product_name,
    product_identifier_url = identifier_link,
    flag_code = flag,
    flag_description = unname(FLAG_TEXT[flag]),
    tier,
    tier_description = unname(TIER_TEXT[as.character(tier)]),
    era5_mean_annual_precip_1991_2020_mm = era5_map_mm,
    worldclim_bio12_annual_precip_mm = bio12_mm,
    pi_reported_mean_annual_precip_mm = badm_map_mm,
    ratio_era5_to_worldclim = ratio_era5_to_bio12,
    ratio_era5_to_pi_reported = ratio_era5_to_badm,
    years_of_tower_measured_precip = n_years_measured,
    mean_tower_measured_precip_mm = mean_measured_precip_mm,
    bif_era_slope_value = era_slope,
    shared_era5_value_group = shared_value_group,
    invalid_input_era5_variable, invalid_input_plausible_range,
    invalid_input_months_failing, invalid_input_months_checked,
    invalid_input_min_offending_value, invalid_input_max_offending_value, invalid_input_value_units,
    .hub_order = match(data_hub, HUBS), .v2_row = .v2_row)
chk("flag_text_complete", !anyNA(flagged$flag_description) && !anyNA(flagged$tier_description))

## Sort: hub, then tier, then departure from parity, largest first -- exactly v2's
## within-hub order (v2 sorted each hub file by tier, then abs(log10(ratio to BIO12))
## descending). Check that the v2 order equals that rule recomputed, then keep it.
departure <- abs(log10(flagged$ratio_era5_to_worldclim))
resort <- order(flagged$.hub_order, flagged$tier, -ifelse(is.na(departure), -Inf, departure), flagged$.v2_row)
v2_order <- order(flagged$.hub_order, flagged$.v2_row)
chk("v2_order_equals_hub_tier_departure_rule", identical(resort, v2_order))
flagged <- flagged[v2_order, ] |> select(-.hub_order, -.v2_row)

out_flagged <- file.path(V3, "flagged_sites_all_hubs.csv")
write_csv(flagged, out_flagged, na = "")
write_output_metadata(out_flagged,
  input_sources = c(file.path(V2, sprintf("site_list_%s.csv", HUBS)), file.path(V2, "table_invalid_inputs.csv"), SCRIPT),
  notes = paste("All 207 sites flagged in the ERA5 precipitation hand-off package v2 (AmeriFlux 104, ICOS 99, TERN 4),",
                "stacked from v2's three per-hub site lists with a data_hub column added, columns renamed to be self-explanatory,",
                "flag and tier codes spelled out, and the four invalid-input sites' details from v2's table_invalid_inputs.csv",
                "added as columns (blank for all other sites). No value recomputed. Values from the 20 September 2026 FLUXNET",
                "Shuttle snapshot (fluxnet_shuttle_snapshot_20260920T102211.csv); not refreshed against later Shuttle pulls.",
                "Blank = not available / not applicable. Sorted by hub, then tier, then departure from parity",
                "(abs(log10(ratio_era5_to_worldclim)), largest first), as in v2. See column_dictionary.csv and README.md."))
msg("Saved ", out_flagged)

## =============================================================================
## 2. Koppen-panel dropped sites
## =============================================================================
kp2 <- read_csv(file.path(V2, "table_koppen_panel_dropped.csv"), show_col_types = FALSE)
chk("koppen_31_rows", nrow(kp2) == 31L, sprintf("%d rows", nrow(kp2)))
KP_RULE <- c(
  excluded_grp_era_down    = "no PI-reported Koppen class, and no fitted slope recorded (ERA_SLOPE = -9999)",
  excluded_p_era_ratio_low = "no PI-reported Koppen class, and ERA5 below one third of every reference")
koppen <- kp2 |>
  transmute(site_id, data_hub,
            source_network_code = product_source_network,
            koppen_panel_drop_rule_code = panel_a_source,
            koppen_panel_drop_rule = unname(KP_RULE[panel_a_source]),
            pi_reported_mean_annual_precip_mm = badm_map_mm,
            worldclim_bio12_annual_precip_mm = bio12_mm,
            ratio_era5_koppen_panel_to_pi_reported = ratio_badm,
            ratio_era5_koppen_panel_to_worldclim = ratio_bio12,
            also_in_flagged_sites_all_hubs = if_else(site_id %in% flagged$site_id, "yes", "no"))
chk("koppen_rule_text_complete", !anyNA(koppen$koppen_panel_drop_rule))
chk("koppen_no_duplicates", !anyDuplicated(koppen$site_id))
## same reference values as the flagged list, for sites in both
both <- inner_join(koppen, flagged, by = "site_id", suffix = c(".k", ".f"))
chk("koppen_bio12_equals_flagged_list", isTRUE(all.equal(both$worldclim_bio12_annual_precip_mm.k, both$worldclim_bio12_annual_precip_mm.f)),
    sprintf("%d sites in both lists", nrow(both)))
chk("koppen_pi_map_equals_flagged_list",
    identical(is.na(both$pi_reported_mean_annual_precip_mm.k), is.na(both$pi_reported_mean_annual_precip_mm.f)) &&
      isTRUE(all.equal(both$pi_reported_mean_annual_precip_mm.k[!is.na(both$pi_reported_mean_annual_precip_mm.k)],
                       both$pi_reported_mean_annual_precip_mm.f[!is.na(both$pi_reported_mean_annual_precip_mm.f)])),
    sprintf("%d sites in both lists", nrow(both)))
rel_diff <- abs(both$ratio_era5_koppen_panel_to_worldclim / both$ratio_era5_to_worldclim - 1)
msg(sprintf("Koppen-panel vs aridity-panel ERA5 ratio to BIO12, %d sites in both lists: max relative difference %.4f%%",
            nrow(both), 100 * max(rel_diff)))
KOPPEN_REL_DIFF_MAX <- max(rel_diff)

out_koppen <- file.path(V3, "koppen_panel_dropped_sites.csv")
write_csv(koppen, out_koppen, na = "")
write_output_metadata(out_koppen,
  input_sources = c(file.path(V2, "table_koppen_panel_dropped.csv"), out_flagged, SCRIPT),
  notes = paste("The 31 sites dropped from the Koppen-Geiger panel of the network-representativeness analysis, copied from v2's",
                "table_koppen_panel_dropped.csv under self-explanatory column names, with the dropping rule spelled out and a",
                "column saying whether the site is also in flagged_sites_all_hubs.csv. No value recomputed. 20 September 2026",
                "FLUXNET Shuttle snapshot; not refreshed against later pulls. Blank = not available."))
msg("Saved ", out_koppen)

## =============================================================================
## 3. Value checks against v2 (numeric and text, column by column)
## =============================================================================
reread_f <- read_csv(out_flagged, show_col_types = FALSE, guess_max = 1000)
v2_stack <- bind_rows(lapply(HUBS, function(h) v2_lists[[h]] |> mutate(data_hub = h)))
MAP_F <- c(site_name = "site_name", product_source_network = "source_network_code",
           fluxnet_product_name = "fluxnet_product_file", identifier_link = "product_identifier_url",
           flag = "flag_code", tier = "tier", era5_map_mm = "era5_mean_annual_precip_1991_2020_mm",
           bio12_mm = "worldclim_bio12_annual_precip_mm", badm_map_mm = "pi_reported_mean_annual_precip_mm",
           ratio_era5_to_bio12 = "ratio_era5_to_worldclim", ratio_era5_to_badm = "ratio_era5_to_pi_reported",
           n_years_measured = "years_of_tower_measured_precip", mean_measured_precip_mm = "mean_tower_measured_precip_mm",
           era_slope = "bif_era_slope_value", shared_value_group = "shared_era5_value_group", data_hub = "data_hub")
chk("every_v2_column_mapped", setequal(c(names(v2_lists[[1]]), "data_hub"), c("site_id", names(MAP_F))))
m <- match(v2_stack$site_id, reread_f$site_id)
diffs <- map_dfr(names(MAP_F), function(old) {
  a <- v2_stack[[old]]; b <- reread_f[[MAP_F[[old]]]][m]
  same <- if (is.numeric(a)) identical(as.numeric(a), as.numeric(b)) else identical(as.character(a), as.character(b))
  tibble(v2_column = old, v3_column = MAP_F[[old]], type = if (is.numeric(a)) "numeric" else "text",
         n_non_missing = sum(!is.na(a)), identical = same)
})
print(as.data.frame(diffs))
chk("flagged_values_identical_to_v2", all(diffs$identical),
    paste(diffs$v3_column[!diffs$identical], collapse = ", "))
inv_check <- reread_f |> filter(!is.na(invalid_input_era5_variable))
mi <- match(inv$site_id, inv_check$site_id)
chk("invalid_values_identical_to_v2",
    identical(inv$variable, inv_check$invalid_input_era5_variable[mi]) &&
      identical(as.numeric(inv$n_invalid_months), as.numeric(inv_check$invalid_input_months_failing[mi])) &&
      identical(as.numeric(inv$n_total_months), as.numeric(inv_check$invalid_input_months_checked[mi])) &&
      identical(as.numeric(inv$min_offending_value), as.numeric(inv_check$invalid_input_min_offending_value[mi])) &&
      identical(as.numeric(inv$max_offending_value), as.numeric(inv_check$invalid_input_max_offending_value[mi])))
chk("invalid_columns_blank_elsewhere",
    all(is.na(as.matrix(reread_f[!reread_f$site_id %in% inv$site_id, grep("^invalid_input_", names(reread_f))]))))

reread_k <- read_csv(out_koppen, show_col_types = FALSE)
MAP_K <- c(data_hub = "data_hub", product_source_network = "source_network_code", panel_a_source = "koppen_panel_drop_rule_code",
           badm_map_mm = "pi_reported_mean_annual_precip_mm", ratio_badm = "ratio_era5_koppen_panel_to_pi_reported",
           bio12_mm = "worldclim_bio12_annual_precip_mm", ratio_bio12 = "ratio_era5_koppen_panel_to_worldclim")
mk <- match(kp2$site_id, reread_k$site_id)
diffs_k <- map_dfr(names(MAP_K), function(old) {
  a <- kp2[[old]]; b <- reread_k[[MAP_K[[old]]]][mk]
  tibble(v2_column = old, v3_column = MAP_K[[old]], identical =
           if (is.numeric(a)) identical(as.numeric(a), as.numeric(b)) else identical(as.character(a), as.character(b)))
})
chk("koppen_values_identical_to_v2", all(diffs_k$identical) && identical(kp2$site_id, reread_k$site_id[mk]),
    paste(diffs_k$v3_column[!diffs_k$identical], collapse = ", "))
chk("koppen_also_flagged_column_correct",
    identical(reread_k$also_in_flagged_sites_all_hubs == "yes", reread_k$site_id %in% reread_f$site_id))
msg("Koppen-dropped sites also in the flagged list: ", sum(reread_k$also_in_flagged_sites_all_hubs == "yes"), " of ", nrow(reread_k))

## Hub, flag, tier totals against the v2 summary tables
sb <- read_csv(file.path(V2, "summary_by_hub.csv"), show_col_types = FALSE)
cnt <- reread_f |> count(data_hub, flag_code) |> pivot_wider(names_from = flag_code, values_from = n, values_fill = 0)
cmp_hub <- sb |> left_join(cnt, by = "data_hub", suffix = c(".v2", ".v3"))
chk("flag_counts_by_hub_match_v2_summary",
    all(sapply(c("no_slope", "above_3x_every_reference", "below_one_third", "invalid_input"),
               function(f) all(cmp_hub[[paste0(f, ".v2")]] == coalesce(cmp_hub[[paste0(f, ".v3")]], 0L)))))
st <- read_csv(file.path(V2, "summary_tiers_by_hub.csv"), show_col_types = FALSE)
tc <- reread_f |> count(data_hub, tier) |> pivot_wider(names_from = tier, values_from = n, values_fill = 0)
chk("tier_counts_by_hub_match_v2_summary",
    all(st$tier1_invalid_input == coalesce(tc$`1`[match(st$data_hub, tc$data_hub)], 0L)) &&
      all(st$tier2_above3x_or_below_third == coalesce(tc$`2`[match(st$data_hub, tc$data_hub)], 0L)) &&
      all(st$tier3_no_slope_both_refs_above3x == coalesce(tc$`3`[match(st$data_hub, tc$data_hub)], 0L)) &&
      all(st$tier4_no_slope_one_ref_above3x == coalesce(tc$`4`[match(st$data_hub, tc$data_hub)], 0L)) &&
      all(st$tier5_no_slope_below3x == coalesce(tc$`5`[match(st$data_hub, tc$data_hub)], 0L)))
ss <- read_csv(file.path(V2, "summary_shared_values_by_hub.csv"), show_col_types = FALSE)
sc <- reread_f |> group_by(data_hub) |>
  summarise(n_sites = sum(!is.na(shared_era5_value_group)), n_groups = n_distinct(na.omit(shared_era5_value_group)))
chk("shared_value_counts_match_v2_summary",
    all(ss$n_sites_sharing_a_value == sc$n_sites[match(ss$data_hub, sc$data_hub)]) &&
      all(ss$n_groups == sc$n_groups[match(ss$data_hub, sc$data_hub)]))

## =============================================================================
## 4. Column dictionary
## =============================================================================
SNAP <- "FLUXNET Shuttle snapshot, 20 September 2026"
dict <- tribble(
  ~column_name, ~plain_language_meaning, ~units, ~how_derived, ~source_dataset,
  "site_id", "FLUXNET site identifier.", "none", "As recorded in the Shuttle manifest.", SNAP,
  "data_hub", "The data hub that distributes the site's FLUXNET product (AmeriFlux, ICOS or TERN).", "none",
    "The manifest's data_hub field (not inferred from the site ID).", SNAP,
  "site_name", "Site name.", "none", "As recorded in the Shuttle manifest.", SNAP,
  "source_network_code", "Code of the regional network that produced the site's FLUXNET product (e.g. AMF, EUF, JPF). See the glossary in README.md.", "none",
    "The manifest's product_source_network field.", SNAP,
  "fluxnet_product_file", "File name (and version) of the site's FLUXNET product used here.", "none", "The manifest's fluxnet_product_name field.", SNAP,
  "product_identifier_url", "Resolvable link to the site's FLUXNET product.", "none",
    "Built from the manifest's product_id: a doi.org link for AmeriFlux, an hdl.handle.net/11676/ link for ICOS, and the product_id itself (already a URL) for TERN.", SNAP,
  "flag_code", "Short code for the one flag the site carries: no_slope, above_3x_every_reference, below_one_third or invalid_input.", "none",
    "Read from the exclusion flags of the network-representativeness analysis (aridity panel). Each flagged site carries exactly one.", "This analysis; see README.md, 'The four tests'",
  "flag_description", "The flag spelled out in words.", "none", "Fixed text for each flag_code.", "This analysis",
  "tier", "Severity tier, 1 (most severe) to 5.", "none",
    "1 = invalid_input; 2 = above_3x_every_reference or below_one_third; 3-5 split no_slope sites by how many of their available references ERA5 exceeds 3x (both, one or the only one, none).", "This analysis; see README.md, 'Tiers'",
  "tier_description", "The tier spelled out in words.", "none", "Fixed text for each tier.", "This analysis",
  "era5_mean_annual_precip_1991_2020_mm", "Mean annual precipitation 1991-2020 from the ERA5 meteorology distributed in the site's own FLUXNET product. Blank for invalid_input sites.", "mm per year",
    "From the product's monthly ERA5 file: each month's P_ERA (a mean daily rate, mm per day) times the days in that month gives a monthly total; for each calendar month the totals are averaged over all available years 1991-2020; the 12 monthly means are summed.", "ERA5 (Hersbach et al. 2020), via the site's FLUXNET product",
  "worldclim_bio12_annual_precip_mm", "Annual precipitation from the WorldClim 2.1 climatology (variable BIO12, 1970-2000 baseline) at the tower coordinate.", "mm per year",
    "Value of the 2.5 arc-minute BIO12 grid cell containing the tower coordinate (no buffer).", "WorldClim 2.1 BIO12 (Fick and Hijmans 2017)",
  "pi_reported_mean_annual_precip_mm", "Mean annual precipitation reported by the site team in the site's BADM (variable MAP). Blank where not reported.", "mm per year",
    "The site's BADM MAP value as distributed. A reported value of 0 (one site, KE-Kpt) is shown but not used as a reference, so its ratio is blank.", "Site BADM, via the FLUXNET product",
  "ratio_era5_to_worldclim", "ERA5 mean annual precipitation divided by WorldClim BIO12. 1 = parity.", "ratio (unitless)",
    "era5_mean_annual_precip_1991_2020_mm / worldclim_bio12_annual_precip_mm.", "ERA5; WorldClim 2.1",
  "ratio_era5_to_pi_reported", "ERA5 mean annual precipitation divided by the PI-reported value. 1 = parity. Blank where no PI-reported value is used.", "ratio (unitless)",
    "era5_mean_annual_precip_1991_2020_mm / pi_reported_mean_annual_precip_mm.", "ERA5; site BADM",
  "years_of_tower_measured_precip", "Number of years with tower-measured precipitation. Blank where there is none.", "years",
    "Count of years whose annual precipitation quality flag P_F_QC exceeds 0.5 in the site's annual FLUXMET file.", "Site FLUXNET product (annual FLUXMET file)",
  "mean_tower_measured_precip_mm", "Mean annual precipitation from the tower's own measurements, over the years counted in years_of_tower_measured_precip. Blank where there is none.", "mm per year",
    "Mean of annual P_F over the years with P_F_QC > 0.5. These years are the tower's own record years and generally differ from 1991-2020.", "Site FLUXNET product (annual FLUXMET file)",
  "bif_era_slope_value", "The ERA_SLOPE value recorded for precipitation (ERA_VARIABLE = P) in the site's BIF downscaling group GRP_ERA_DOWN: 1 or -9999.", "none",
    "Read from the site's BIF file. At every site with 1, the intercept, RMSE and correlation for P are -9999; at every site with -9999, all four are -9999.", "Site BIF metadata (GRP_ERA_DOWN), via the FLUXNET product",
  "shared_era5_value_group", "Label of a group of flagged sites in the same hub whose ERA5 mean annual precipitation is numerically identical. Blank where the value is unique.", "none",
    "Sites in the same hub's flagged list with exactly equal era5_mean_annual_precip_1991_2020_mm share a label (e.g. AMF-G03, ICOS-G11).", "This analysis",
  "invalid_input_era5_variable", "For the four invalid_input sites only: the ERA5 variable that fails the plausibility screen.", "none",
    "Each site's monthly ERA5 file, 1991-2020, checked month by month against the screen's ranges; exactly one variable fails at each site.", "ERA5, via the site's FLUXNET product",
  "invalid_input_plausible_range", "For the four invalid_input sites only: the plausible range the failing variable is checked against.", "as stated in the text",
    "Fixed ranges: LW_IN and SW_IN 0-1000 W m-2; VPD 0-100 hPa; WS above 0 and up to 50 m s-1; PA 50-110 kPa; TA -90 to 60 degC.", "This analysis",
  "invalid_input_months_failing", "For the four invalid_input sites only: number of individual months, 1991-2020, in which the variable is outside the range.", "months",
    "Count of monthly values outside the range.", "ERA5, via the site's FLUXNET product",
  "invalid_input_months_checked", "For the four invalid_input sites only: number of months checked.", "months", "Months 1991-2020 present in the monthly ERA5 file.", "ERA5, via the site's FLUXNET product",
  "invalid_input_min_offending_value", "For the four invalid_input sites only: smallest out-of-range monthly value.", "see invalid_input_value_units",
    "Minimum over the failing months. -9999 is the FLUXNET missing-value code appearing as a value.", "ERA5, via the site's FLUXNET product",
  "invalid_input_max_offending_value", "For the four invalid_input sites only: largest out-of-range monthly value.", "see invalid_input_value_units",
    "Maximum over the failing months.", "ERA5, via the site's FLUXNET product",
  "invalid_input_value_units", "Units of the two offending-value columns.", "none", "Units of the failing variable in the FLUXNET monthly file.", "FLUXNET product conventions",
  "koppen_panel_drop_rule_code", "Short code of the rule that dropped the site from the Koppen-Geiger panel: excluded_grp_era_down or excluded_p_era_ratio_low.", "none",
    "Read from the Koppen-panel output of the network-representativeness analysis.", "This analysis; see README.md, 'The Koppen-panel list'",
  "koppen_panel_drop_rule", "The dropping rule spelled out in words.", "none", "Fixed text for each rule code.", "This analysis",
  "ratio_era5_koppen_panel_to_pi_reported", "ERA5 mean annual precipitation as computed for the Koppen-Geiger panel, divided by the PI-reported value. Blank where no PI-reported value is used.", "ratio (unitless)",
    "As ratio_era5_to_pi_reported, but the ERA5 value is the Koppen panel's own 1991-2020 climatology: same monthly-total averaging, using only complete calendar years with both P_ERA and TA_ERA present.", "ERA5; site BADM",
  "ratio_era5_koppen_panel_to_worldclim", "ERA5 mean annual precipitation as computed for the Koppen-Geiger panel, divided by WorldClim BIO12.", "ratio (unitless)",
    "As ratio_era5_to_worldclim, but using the Koppen panel's own ERA5 climatology (see ratio_era5_koppen_panel_to_pi_reported).", "ERA5; WorldClim 2.1",
  "also_in_flagged_sites_all_hubs", "Whether the site also appears in flagged_sites_all_hubs.csv.", "yes / no", "Site ID lookup in flagged_sites_all_hubs.csv.", "This analysis")
in_f <- dict$column_name %in% names(reread_f); in_k <- dict$column_name %in% names(reread_k)
dict <- dict |> mutate(appears_in = case_when(in_f & in_k ~ "flagged_sites_all_hubs.csv; koppen_panel_dropped_sites.csv",
                                              in_f ~ "flagged_sites_all_hubs.csv", in_k ~ "koppen_panel_dropped_sites.csv",
                                              TRUE ~ NA_character_), .after = column_name)
chk("dictionary_covers_every_column", setequal(dict$column_name, union(names(reread_f), names(reread_k))),
    paste("missing:", paste(setdiff(union(names(reread_f), names(reread_k)), dict$column_name), collapse = ", "),
          "| extra:", paste(setdiff(dict$column_name, union(names(reread_f), names(reread_k))), collapse = ", ")))
chk("dictionary_no_duplicates", !anyDuplicated(dict$column_name))
chk("dictionary_no_blank_fields", all(nzchar(as.matrix(dict))) && !anyNA(as.matrix(dict)))
out_dict <- file.path(V3, "column_dictionary.csv")
write_csv(dict, out_dict)
write_output_metadata(out_dict, input_sources = c(out_flagged, out_koppen, SCRIPT),
                      notes = "One row per column of flagged_sites_all_hubs.csv and koppen_panel_dropped_sites.csv. Short citations refer to the references in README.md.")

## =============================================================================
## 5. Figures
## =============================================================================
## Map: v2's map copied unchanged
file_copy(file.path(V2, "fig2_map_flagged_sites_by_tier.png"), file.path(V3, "fig_map_flagged_sites_by_tier.png"), overwrite = TRUE)
chk("map_copied_byte_identical",
    identical(unname(tools::md5sum(file.path(V2, "fig2_map_flagged_sites_by_tier.png"))),
              unname(tools::md5sum(file.path(V3, "fig_map_flagged_sites_by_tier.png")))))
write_output_metadata(file.path(V3, "fig_map_flagged_sites_by_tier.png"),
  input_sources = c(file.path(V2, "fig2_map_flagged_sites_by_tier.png"), SCRIPT),
  notes = paste("Byte-identical copy of v2's fig2_map_flagged_sites_by_tier.png (built by scripts/diagnostics/era5_share_v2.R, commit 6e942e2):",
                "the 207 flagged sites coloured by tier and shaped by hub; land outline from Natural Earth via rnaturalearthdata (1:50m)."))

## Ratio distribution, linear axis. Same committed inputs as v2's figure.
fig4 <- read_csv("data/snapshots/site_aridity_era5_fig4.csv", show_col_types = FALSE)
grp  <- read_csv("review/diagnostics/precip_downscaling_provenance/table_2_site_groups.csv", show_col_types = FALSE)
snap <- read_csv("data/snapshots/fluxnet_shuttle_snapshot_20260920T102211.csv", show_col_types = FALSE) |> distinct(site_id, data_hub)
chk("fig_inputs_781_sites", nrow(fig4) == 781L && nrow(grp) == 781L && nrow(snap) == 781L)
fd <- fig4 |> select(site_id, ratio = ratio_bio12, era5 = P_mm) |>
  left_join(select(grp, site_id, p_group, era_slope), by = "site_id") |> left_join(snap, by = "site_id")
## values shared with the v2 site lists must be identical
mf <- match(flagged$site_id, fd$site_id)
chk("fig_ratio_equals_flagged_list", identical(fd$ratio[mf], flagged$ratio_era5_to_worldclim))
chk("fig_slope_equals_flagged_list", identical(as.numeric(fd$era_slope[mf]), as.numeric(flagged$bif_era_slope_value)))
fd <- fd |> filter(is.finite(ratio))
X_MAX <- 10
off <- fd |> filter(ratio > X_MAX) |> arrange(desc(ratio))
PANEL <- c(not_fitted_slope1 = "ERA_SLOPE = 1 for precipitation", not_fitted_slope_9999 = "ERA_SLOPE = -9999 for precipitation (no_slope)")
fd <- fd |> mutate(panel = factor(PANEL[p_group], levels = PANEL), ratio_plot = pmin(ratio, X_MAX))
chk("fig_every_site_in_a_panel", !anyNA(fd$panel))
n_panel <- fd |> count(panel)
## One label per panel at the right edge: total n, and any sites beyond the axis cut
## (count and site IDs with their ratios).
off_txt <- off |> mutate(panel = factor(PANEL[p_group], levels = PANEL)) |> group_by(panel) |>
  summarise(off = sprintf("%d beyond %d (not drawn):\n%s", n(), X_MAX,
                          paste(sprintf("%s, ratio %s", site_id, formatC(ratio, format = "f", digits = 1, big.mark = ",")), collapse = "\n")),
            .groups = "drop")
panel_lab <- n_panel |> left_join(off_txt, by = "panel") |>
  mutate(label = if_else(is.na(off), sprintf("n = %d sites", n), sprintf("n = %d sites\n%s", n, off)))
HUB_COL <- c(AmeriFlux = "#0072B2", ICOS = "#009E73", TERN = "#D55E00")   # Okabe-Ito
p1 <- ggplot(fd |> filter(ratio <= X_MAX), aes(ratio, fill = data_hub)) +
  geom_histogram(binwidth = 0.25, boundary = 0, colour = "white", linewidth = 0.15) +
  geom_vline(xintercept = 1, linetype = "dashed", colour = "grey30", linewidth = 0.4) +
  geom_vline(xintercept = c(1 / 3, 3), linetype = "dotted", colour = "grey45", linewidth = 0.4) +
  geom_text(data = panel_lab, aes(x = X_MAX, y = Inf, label = label), inherit.aes = FALSE, hjust = 1, vjust = 1.15,
            size = 3, lineheight = 0.95, colour = "grey15") +
  facet_wrap(~ panel, ncol = 1, scales = "free_y") +
  scale_x_continuous(limits = c(0, X_MAX), breaks = c(0, 1, 3, 5, 10), expand = expansion(mult = c(0, 0.01)),
                     name = "ERA5 mean annual precipitation (1991-2020) / WorldClim BIO12 at the tower\n(linear axis; 1 = parity, dotted lines at 1/3 and 3)") +
  scale_fill_manual(values = HUB_COL, name = "Hub") +
  labs(y = "Number of sites") +
  theme_classic(base_size = 11) +
  theme(legend.position = "bottom", strip.background = element_blank(), strip.text = element_text(face = "bold", hjust = 0),
        plot.background = element_rect(fill = "white", colour = NA))
out_fig1 <- file.path(V3, "fig_ratio_distribution_linear.png")
ggsave(out_fig1, p1, width = 8, height = 6.5, dpi = 300, bg = "white")
write_output_metadata(out_fig1,
  input_sources = c("data/snapshots/site_aridity_era5_fig4.csv", "review/diagnostics/precip_downscaling_provenance/table_2_site_groups.csv",
                    "data/snapshots/fluxnet_shuttle_snapshot_20260920T102211.csv", SCRIPT),
  notes = sprintf(paste("Redraw of v2's fig1_ratio_by_slope_group_and_hub.png on a linear axis cut at %d (v2 used a log axis).",
                        "Ratio of ERA5 1991-2020 mean annual precipitation to WorldClim BIO12 for every site with a finite ratio (%d of 781:",
                        "the 4 invalid_input sites have none; CA-TP2, ratio 0, is now shown, where the log axis could not show it).",
                        "Bin width 0.25, stacked by hub. Off-scale sites listed in the panel: %s. Same committed inputs as v2's figure."),
                  X_MAX, nrow(fd), paste(sprintf("%s %.1f", off$site_id, off$ratio), collapse = ", ")))
msg("Saved ", out_fig1, "; off-scale: ", paste(off$site_id, collapse = ", "))

## Numbers quoted in the README figure caption
print(n_panel); print(off)
print(fd |> group_by(panel) |> summarise(median = median(ratio), n_le_10 = sum(ratio <= X_MAX)))

## =============================================================================
## Checks file
## =============================================================================
checks <- tibble(check = names(CHECKS), passed = unlist(CHECKS), detail = unlist(NOTES))
out_checks <- file.path(V3, "checks.csv")
write_csv(checks, out_checks)
write_output_metadata(out_checks, input_sources = SCRIPT, notes = "Checks run when building the v3 package. A FALSE is reported, not fixed.")
writeLines(capture.output(sessionInfo()), "outputs/session_info.txt")
msg(sprintf("Done. %d checks, %d failed.", nrow(checks), sum(!checks$passed)))
if (any(!checks$passed)) print(checks |> filter(!passed))
