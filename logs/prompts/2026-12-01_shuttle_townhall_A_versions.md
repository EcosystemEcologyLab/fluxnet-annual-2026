SHUTTLE_MONITOR: versions of townhall candidate A coloured by vegetation class and by country. Builds on code/03_townhall_candidates.R and tables/townhall_step_components.csv; keep the existing candidate files unchanged. Same rules as before: listings only, no downloads; read data/snapshots/, data/snapshots/check_only/ and SHUTTLE_MONITOR/listings/ only; do not touch .env, the snapshot settings or any paper script or output; confirm with git status that only SHUTTLE_MONITOR/ changed (plus SESSION_LOG and the saved prompt). Same 12 listings, same site-year definition, same slide style (10 x 5.6 in, axis text at least 18 pt, other text at least 16 pt, no title inside the image).

Make three figures in figures/townhall_candidates/, each as pdf and png with a .legend.txt and .meta.json:

A2. Candidate A with two fixes: merge the labels for the 2 April and 14 April steps into one label giving the total sites added across both (for example "+N sites as AmeriFlux and TERN joined"), and set the y-axis upper limit just above the latest total so there is less empty space. Keep the other labels as in A.

A3. As A2, but the stacked areas are site-years by IGBP class instead of by hub, in the paper's IGBP order and colours (PAPER_IGBP_ORDER and PAPER_IGBP_COLOURS from R/plot_constants.R), with a compact IGBP legend at the side. Use each site's class in the latest listing it appears in. Keep the same step labels as A2.

A4. As A2, but the stacked areas are site-years by country: the 8 countries with the most site-years in the latest listing, each with its own colour-blind-safe colour, plus one grey band for all other countries combined. Country from the site_id prefix, with UK mapped to GB as before. Order the bands with the largest country at the bottom and "Other" at the top. Keep the same step labels as A2.

Check programmatically that the stacked totals in A3 and A4 equal those in A at every listing, and open each PNG at full size to check that nothing overlaps. Add A2, A3 and A4 to a new contact sheet, contact_sheet_A_versions.png.

Report in SHUTTLE_MONITOR/docs/report_back_<date>_A_versions.md: the merged label and its counts, the 8 countries and their site-years, the checks, and anything unexpected. Do not interpret.

Write SESSION_LOG entries at the start, if anything goes wrong, and at the end, committing and pushing each. Save this prompt as logs/prompts/<date>_shuttle_townhall_A_versions.md. Log, commit and push per CLAUDE.md.
