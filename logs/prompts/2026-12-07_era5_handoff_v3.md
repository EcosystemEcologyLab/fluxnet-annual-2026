Task: reorganize the ERA5 precipitation hand-off package for the data hubs. Do not recompute any flags or values. Build it only from the committed v2 package.

Context
- Source: review/diagnostics/era5_share_for_coordination_v2/. Read its README.md, data_dictionary.txt and every .meta.json first.
- Output: a new folder, review/diagnostics/era5_share_for_coordination_v3/.
- Do not edit or delete v2. Add one line at the top of v2/README.md saying it is superseded by v3.
- Audience: a person who knows FLUXNET well (sites, hubs, ONEFlux, BADM, ERA5 meteorology in the products). They have never seen this repo or the annual paper, and they do not know how any value here was calculated. Every test must be explained in plain language. Every external dataset must be cited in full.
- Keep v2's wording rule: sites are "flagged", never "erroneous". A flag describes where a site's ratio falls; it does not say which value is wrong.
- All values come from the 20 September 2026 Shuttle snapshot. State that date prominently and say the values were not refreshed against later Shuttle pulls.

1. One combined site list: flagged_sites_all_hubs.csv
- Stack site_list_AmeriFlux.csv, site_list_ICOS.csv and site_list_TERN.csv, adding a data_hub column (AmeriFlux, ICOS, TERN) immediately after site_id.
- Check the result has 207 rows, 104 + 99 + 4 by hub, with no duplicate site_id.
- Add the four invalid-input sites' details from table_invalid_inputs.csv as columns: failing ERA5 variable, number of invalid months, months checked, and minimum and maximum offending value with units. Leave these blank for every other site.
- Rename every column so its meaning and units are clear without the dictionary. Examples: era5_mean_annual_precip_1991_2020_mm, worldclim_bio12_annual_precip_mm, pi_reported_mean_annual_precip_mm, ratio_era5_to_worldclim, ratio_era5_to_pi_reported, years_of_tower_measured_precip, mean_tower_measured_precip_mm, bif_era_slope_value, shared_era5_value_group.
- Spell out the flag codes, for example: "no fitted slope recorded (ERA_SLOPE = -9999)", "above 3x every reference", "below one third of every reference", "implausible ERA5 input (non-precipitation variable)". Keep the short code in its own column next to the spelled-out version.
- Sort by hub, then tier, then departure from parity as in v2.
- Write the matching .meta.json.

2. The Köppen-panel list: koppen_panel_dropped_sites.csv
- Copy the 31 rows of table_koppen_panel_dropped.csv under clear column names, with the dropping rule spelled out.
- Add a column saying whether each site also appears in flagged_sites_all_hubs.csv.

3. Column dictionary: column_dictionary.csv
- One row per column across both CSVs: column name, plain-language meaning, units, how it was derived, and source dataset (with the short citation used in the companion file).

4. Companion file: README.md, also rendered to PDF if pandoc or an equivalent is already installed (do not install new tools; if it isn't available, say so in the log)
Plain prose, minimal headings, no internal script names or figure numbers in the main text. Refer to "the network-representativeness analysis in the FLUXNET annual paper (in preparation)". It must cover:
  a. Why this matters: precipitation is used to place each site in aridity and climate classes when assessing how well the network samples global land.
  b. Where each value comes from: the ERA5 meteorology distributed in each site's FLUXNET product (monthly files), and how the 1991 to 2020 mean annual value was formed (confirm from the code; state it exactly). Also WorldClim BIO12 at the tower coordinate; the PI-reported mean annual precipitation in the site's BADM; and the tower's own measured precipitation.
  c. The downscaling metadata: what ERA_SLOPE in the BIF downscaling group (GRP_ERA_DOWN, ERA_VARIABLE = P) is meant to record, what the values 1 and -9999 mean, and the finding that no site has a fitted precipitation slope. Describe the ONEFlux ERA5 downscaling only as documented in the cited sources and the BIF metadata. Where the documentation does not say how precipitation is treated, say that it is unknown; do not infer it.
  d. Each test, in plain language with a worked example from the real data: no slope; above 3x every reference ("every reference available" logic, including when only one reference exists); below one third; and the physical-plausibility screen with its thresholds and the reason non-precipitation variables matter (they feed the FAO-56 potential evapotranspiration used in the aridity index).
  e. Tiers 1 to 5 and why tiers 3 to 5 exist.
  f. Shared-value groups, and why grid-cell sharing is one possible explanation (state ERA5's native grid resolution, with its citation), reported without asserting a cause.
  g. The tower-record pattern: at sites with measured precipitation, ERA5 tracks the tower record even where both disagree with the references (give NO-And, GL-ZaF and US-CF1 as examples from the data).
  h. The two extreme cases, US-HB4 and CN-GuT, and the resolved IT-MBo case.
  i. Counts by hub, by source network and by tier, as compact tables.
  j. The questions for the hubs: how ERA5 precipitation is produced where there is no measured precipitation, and whether about 4x the gridded climatology is expected; whether ERA5 precipitation is adjusted to the tower record despite no recorded slope; and what the invalid ERA5 values at the four sites come from.
  k. A glossary of every term and abbreviation used: ERA5, BIO12, BADM, BIF, GRP_ERA_DOWN, ERA_SLOPE, MAP, ratio, parity, tier, hub, source network codes (AMF, ICOS, EUF, JPF, CNF, KOF, FLX, SAEON, TERN), FAO-56, Köppen-Geiger.
  l. Full references, with authors, year, title, journal or publisher, volume, pages and DOI or URL, at minimum for: ERA5 (Hersbach et al. 2020); WorldClim 2 (Fick and Hijmans 2017); ERA downscaling for FLUXNET (Vuichard and Papale 2015); ONEFlux and FLUXNET2015 (Pastorello et al. 2020); FAO-56 (Allen et al. 1998); the Köppen-Geiger maps (Beck et al. 2023); the BADM/BIF documentation (AmeriFlux and ICOS pages); and Natural Earth for the map. Check each against the repo's existing references or the source itself. If you cannot confirm a field, mark it "[to verify]"; never fill it from memory.
  m. A short provenance appendix at the end: the source tables, scripts and commit hashes behind each file, for anyone who wants to reproduce it.

5. Figures
- Copy fig2 (map by tier) as is.
- Redraw fig1 (ratio distribution by slope group and hub) on a linear ratio axis, cut at a sensible value. Label the off-scale sites (count and site IDs) at the axis edge. No log scales.
- Write a plain-language caption for each figure in the companion file.

6. Checks before committing
- Row counts and hub totals match v2.
- Every column in both CSVs appears in column_dictionary.csv and nowhere else is undefined.
- No values differ from v2 apart from the renaming and the added columns (diff the numeric columns).
- Report any check that fails in the log rather than fixing data silently.

Write SESSION_LOG entries at the start, if anything goes wrong, and at the end, committing and pushing each. Save this prompt as logs/prompts/2026-12-07_era5_handoff_v3.md. Log, commit and push per CLAUDE.md.
