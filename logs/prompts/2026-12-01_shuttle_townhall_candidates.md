SHUTTLE_MONITOR: candidate figures for the AmeriFlux townhall, message "the FLUXNET Shuttle keeps getting new data". Dave will pick one or two, so make variants, each simple enough to read in a few seconds. Keep fig_shuttle_growth unchanged.

Rules as before: listings only, no downloads; read data/snapshots/, data/snapshots/check_only/ and SHUTTLE_MONITOR/listings/ only; do not touch .env, the snapshot settings or any paper script or output; confirm with git status that only SHUTTLE_MONITOR/ changed (plus SESSION_LOG and the saved prompt). Use the same listings as 02_growth.R (one per day, hub-missing listings omitted). Count AmeriFlux changes across the 12 April gap by comparing 2 April with 14 April directly.

Common style: each figure about 10 in wide by 5.6 in tall (fills a 16:9 slide), white background, axis text at least 18 pt, other text at least 16 pt, no title inside the image, hub colours as in fig_shuttle_growth, the paper's IGBP order and colours from CLAUDE.md where IGBP is shown. Write to figures/townhall_candidates/, each as pdf and png with a .legend.txt and .meta.json.

Variants:
A. Site-years over time, stacked by hub, steps and dots at each listing, with at most about six short labels saying what arrived at each step (for example "+N AmeriFlux sites", "N ICOS sites extended to 2025"; "extended" only where last_year increased). Totals at the first and latest listing.
B. As A, but sites instead of site-years.
C. Per hub, one small panel each (free y-axes), site-years over time as steps, with the same kind of labels.
D. Site-years by IGBP class as horizontal stacked bars with three segments: listed on 28 March, added by 28 April, added after 28 April. Use a neutral light, mid and dark colour sequence for the segments.
E. As D, by continent (Africa, Asia, Europe, North America, South America, Oceania; country from the site_id prefix).
F. World map of sites, coloured by when each site first appeared (28 March, by 28 April, after 28 April), with the after-April sites drawn on top.

Also write figures/townhall_candidates/contact_sheet.png: all six variants as labelled thumbnails (A to F) on one page.

Check programmatically that every label and segment matches the listings and that totals at the latest listing match tables/shuttle_growth.csv. Open each PNG at full size and check that nothing overlaps.

Report in SHUTTLE_MONITOR/docs/report_back_<date>.md: what each variant shows, the counts behind every label, any countries assigned by hand, any negative segments (for example removed sites), the checks, and anything unexpected. Do not interpret.

Write SESSION_LOG entries at the start, if anything goes wrong, and at the end, committing and pushing each. Save this prompt as logs/prompts/<date>_shuttle_townhall_candidates.md. Log, commit and push per CLAUDE.md.
