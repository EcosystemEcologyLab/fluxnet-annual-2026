SHUTTLE_MONITOR: sites and site-years on the FLUXNET Shuttle over time. Side project; follow the SHUTTLE_MONITOR README and the side-project conventions in CLAUDE.md. Listings only, no data downloads. Read data/snapshots/, data/snapshots/check_only/ and SHUTTLE_MONITOR/listings/ only; do not write to data/snapshots/, change .env or the snapshot settings, or touch any paper script or output. Confirm with git status at the end that only SHUTTLE_MONITOR/ changed.

1. Table: tables/shuttle_growth.csv, one row per listing and hub (AmeriFlux, ICOS, TERN), with the number of sites and site-years, where a site's site-years are last_year - first_year + 1. Use one listing per day (the last file that day). Leave out any listing in which a whole hub is missing (for example 12 April 2026) and list the omitted listings in the report.

2. Figure: figures/fig_shuttle_growth.{pdf,png}, 7 in wide by about 3 in tall, two panels side by side sharing the date axis: (a) sites listed, (b) site-years listed, each as areas stacked by hub with steps at the listing dates and a dot at each listing. Label the totals at the first and latest listing. Use one colour-blind-safe colour per hub, no title inside the image, and a .legend.txt and .meta.json listing every input file.

3. Check programmatically that the figure totals match the table, and open the PNG at full size to check that nothing overlaps.

Report in SHUTTLE_MONITOR/docs/report_back_<date>.md: the table, the listings used and omitted, the totals at the first and latest listing by hub, and anything unexpected. Do not interpret the results.

Write SESSION_LOG entries at the start, if anything goes wrong, and at the end, committing and pushing each. Save this prompt as logs/prompts/<date>_shuttle_growth.md. Log, commit and push per CLAUDE.md.
