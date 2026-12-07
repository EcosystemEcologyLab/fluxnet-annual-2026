Task: build a short, shareable version of the ERA5 precipitation hand-off for the data hubs. It is a list of sites and possible issues to examine, nothing more. Do not recompute any values; build everything from review/diagnostics/era5_share_for_coordination_v3/. Write to a new folder, review/diagnostics/era5_sites_to_check_for_hubs/. Do not modify v2 or v3.

Content rules
- No mention of the annual paper, its figures or analyses, Köppen-Geiger, aridity, potential evapotranspiration, FAO-56, representativeness, exclusion, tiers, or internal script names. The package describes only what was found in the distributed FLUXNET products and what the hubs could check.
- Say "flagged" or "to check", never "erroneous".
- State on page 1: values come from the FLUXNET Shuttle snapshot of 20 September 2026 (781 sites) and were not refreshed against later pulls.

1. Site list: era5_precip_sites_to_check.csv (207 rows, one per site)
- Assign each site one action group, computed from the v3 data (do not hard-code membership):
  A. Check ERA5 precipitation processing: all sites with precipitation ERA_SLOPE = -9999 (expected 171), plus sites outside 3x or one third of every reference that have no tower-measured precipitation year (expected 9: CA-TP2, CA-CF1, CA-CF2, CA-HPC, US-BRG, US-Hn3, US-Me1, US-Sag, IT-Niv). Expected total 180.
  B. Check tower precipitation and PI-reported MAP: sites outside 3x or one third of every reference that have a tower-measured precipitation year, excluding US-HB4 and CN-GuT (expected 21).
  C. Check ERA5 meteorology in the product: the four sites with physically implausible LW_IN_ERA or VPD_ERA (expected 4).
  D. Individual cases: US-HB4 and CN-GuT.
  If any count differs from the expected value, stop and report it in the log rather than forcing it.
- Columns, in this order: action_group (A to D), site_id, data_hub, site_name, source_network_code, product_identifier_url, issue (one plain sentence with the site's own numbers, see below), what_to_check (fixed text per group), era5_mean_annual_precip_1991_2020_mm, worldclim_bio12_annual_precip_mm, pi_reported_map_mm, ratio_era5_to_worldclim, ratio_era5_to_pi_reported, years_of_tower_measured_precip, mean_tower_measured_precip_mm, precip_era_slope_in_bif, and for group C only: implausible_variable, months_implausible, months_checked, min_value, max_value, value_units.
- issue sentence templates (round mm to whole numbers, ratios to 2 significant figures):
  A (no slope): "No tower precipitation; precipitation ERA_SLOPE is -9999. ERA5 MAP 3,163 mm is 3.8x WorldClim (830 mm) and 3.6x PI-reported MAP (880 mm)."
  A (no tower record, ratio): "No usable tower precipitation year. ERA5 MAP 0 mm against WorldClim 970 mm and PI-reported MAP 1,036 mm."
  B: "ERA5 MAP 9 mm matches the tower record (14 mm, 5 years) but is 0.015x WorldClim (611 mm) and 0.016x PI-reported MAP (550 mm)."
  C: "VPD_ERA is 1,404 to 1,928 hPa in 360 of 360 months (1991-2020)."
  D: a specific sentence for each of US-HB4 and CN-GuT as in step 2.
  Omit any clause whose value is missing.
- what_to_check text, one per group, matching step 2.
- Sort by action group, then hub, then departure from parity (largest first).

2. One-page summary: ACTIONS.md, rendered to ACTIONS.pdf (A4 or US Letter, one page; two at most if unavoidable). Use this text, filling counts and numbers from the data:

  Title: ERA5 precipitation in FLUXNET products: sites to check
  Opening (2 to 3 sentences): what was compared. For each site, the 1991-2020 mean annual precipitation (MAP) from the P_ERA variable in its FLUXNET product was compared with WorldClim 2.1 (BIO12) at the tower and the PI-reported MAP in BADM. Sites are listed where ERA5 MAP is more than 3x or less than one third of every available reference, or where the precipitation ERA_SLOPE in the BIF downscaling metadata is -9999. Four sites with implausible ERA5 meteorology are also listed. Snapshot date.
  A. Check the ERA5 precipitation processing (n sites). At the n sites with no tower precipitation, P_ERA should be ERA5 extracted and distributed to half-hourly without adjustment, yet it runs a median 3.9x WorldClim. Please check the chain from ERA5 hourly accumulations to the half-hourly product (units, accumulation period, splitting hours into half-hours), and whether ERA5 itself overestimates at these locations. Nine further sites with no usable tower precipitation are outside the 3x / one-third range, including CA-TP2 at exactly 0 mm; please check them the same way, and their BADM MAP.
  B. Check tower precipitation and PI-reported MAP (n sites). At these sites ERA5 matches the tower record, but both differ from WorldClim and the PI-reported MAP by more than 3x. Most are 9 to 50 mm per year (US-CF*, US-EK*, US-UT*). Please ask site teams to check the units, gauge and QC of the P record, and the BADM MAP.
  C. Check ERA5 meteorology in the product (4 sites). Physically implausible monthly values, 1991-2020: a small table with site, variable, months out of range, value range, and the plausible limit (US-Sne LW_IN_ERA, 356 of 360 months, -9,999 to 53,620 W m-2, limit 0 to 1,000; FR-LBr LW_IN_ERA, 360 of 360, 1,634 to 2,107 W m-2; CD-Ygb VPD_ERA, 360 of 360, 1,404 to 1,928 hPa, limit 0 to 100; DE-Zrk VPD_ERA, 261 of 360, 100 to 922 hPa). Read every number from the data.
  D. Two individual cases. US-HB4: tower precipitation (24,572 mm/yr, 5 years) and ERA5 (658,045 mm/yr) are both far above WorldClim (1,350 mm) and PI-reported MAP (1,429 mm), and ERA5 is about 27x the tower record, so it does not follow it. CN-GuT: the tower year (620 mm) agrees with WorldClim (568 mm), but ERA5 is 53 mm.
  Closing line: site-by-site details are in era5_precip_sites_to_check.csv (column action_group); columns are defined in columns.csv; how values were computed is in NOTES.pdf.

3. NOTES.md, rendered to NOTES.pdf (no more than two pages)
- How each value was computed, in plain language: ERA5 MAP from the product's monthly P_ERA (mean daily rate x days in month, averaged by calendar month over 1991-2020, summed); WorldClim BIO12 at the tower coordinate; PI-reported MAP from BADM variable MAP; tower-measured precipitation from annual P_F in years with P_F_QC > 0.5, noting these years are often few and outside 1991-2020; the plausibility limits used in group C.
- What the BIF metadata show for precipitation: ERA_SLOPE = 1 at 609 sites and -9999 at 172; no site has a fitted precipitation slope; all 172 -9999 sites lack tower precipitation. The Vuichard and Papale (2015) description of how precipitation was treated in FLUXNET2015 (ratio of totals, not regression), and that we found no documentation of the current ERA5 treatment.
- Full references only for sources actually cited: Hersbach et al. 2020 (ERA5); Fick and Hijmans 2017 (WorldClim 2); Vuichard and Papale 2015; Pastorello et al. 2020 (ONEFlux); the FLUXNET2015 documentation pages; AmeriFlux BADM page. Carry them over from v3 exactly, keeping any "[to verify]" marks.

4. columns.csv: one row per column of the site list: name, meaning, units, source.

5. Figure (optional, include only if it renders cleanly): copy v3's fig_ratio_distribution_linear.png as ratio_by_era_slope.png with a two-sentence caption in NOTES.

Checks (write checks.csv)
- 207 rows, no duplicate site_id, group counts as expected, every v3 site present.
- Every numeric value identical to v3.
- Every issue sentence's numbers match the row's own columns.
- No file contains (case-insensitive) "paper", "Köppen", "Koppen", "aridity", "evapotranspiration", "FAO", "representativeness", "tier", "figure 5", "exclu", or a script name.
- ACTIONS.pdf is one page (report if two); NOTES.pdf at most two pages. View both PDFs before committing.

Write SESSION_LOG entries at the start, if anything goes wrong, and at the end, committing and pushing each. Save this prompt as logs/prompts/2026-12-07_era5_sites_to_check_for_hubs.md. Log, commit and push per CLAUDE.md.
