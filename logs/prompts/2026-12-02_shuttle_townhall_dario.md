SHUTTLE_MONITOR: townhall figures revised after Dario's comments. Builds on code/04_townhall_A_versions.R; keep all existing candidate files unchanged. Same rules as before: listings only, no downloads; do not touch data/snapshots/, .env, the snapshot settings or any paper script or output; confirm with git status that only SHUTTLE_MONITOR/ changed (plus SESSION_LOG and the saved prompt). Same listings, site-year definition, hub colours, slide style (10 x 5.6 in, axis text at least 18 pt, other text at least 16 pt, no title inside the image) and label placement above the curve as in A2.

AU-GWW: it is absent from the 24 and 30 November listings because the Shuttle's TERN plugin skipped it (metadata validation error in BadmSiteGeneralInfo), not because TERN withdrew it. In these figures, carry AU-GWW forward from its last listing (20 September) as still present, and say so in each .legend.txt. Do not change shuttle_events.csv or the earlier tables; record the treatment in the report.

Figures in figures/townhall_candidates/, each as pdf and png with a .legend.txt and .meta.json:
G1. Sites added since 14 April 2026, cumulative, stacked by hub, starting at 0 on 14 April. Label every step where sites were added, including single sites, with the count and hub (for example "+2 ICOS sites"); merge labels only if they would otherwise overlap.
G2. As G1, for site-years added since 14 April (from new sites and from extended records), with A2's style of labels ("+N ICOS sites", "N ICOS sites extended to 2025").
G3. Candidate A2 (site-years, stacked by hub from 0) with the date axis starting on 14 April 2026 instead of 28 March, and the merged April label removed.
G4. As G3, for sites, labelling every addition step as in G1.

Check programmatically that the G1 and G2 totals at the latest listing equal the change in sites and site-years from 14 April (with AU-GWW carried forward), and that every label count matches the listings. Open each PNG at full size and check that nothing overlaps. Add G1 to G4 to contact_sheet_G.png.

Report in SHUTTLE_MONITOR/docs/report_back_<date>_dario.md: every label and its counts, the AU-GWW treatment and the Shuttle log line showing the skip, the checks, and anything unexpected. Do not interpret.

Write SESSION_LOG entries at the start, if anything goes wrong, and at the end, committing and pushing each. Save this prompt as logs/prompts/<date>_shuttle_townhall_dario.md. Log, commit and push per CLAUDE.md.
