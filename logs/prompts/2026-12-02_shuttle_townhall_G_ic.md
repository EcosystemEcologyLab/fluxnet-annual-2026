SHUTTLE_MONITOR: IGBP and country versions of townhall candidates G1 and G3. Builds on code/05_townhall_dario.R; keep all existing candidate files unchanged. Same rules, listings, AU-GWW carry-forward, slide style, label placement above the curve and labels as G1 and G3; confirm with git status that only SHUTTLE_MONITOR/ changed (plus SESSION_LOG and the saved prompt).

Figures in figures/townhall_candidates/, each as pdf and png with a .legend.txt and .meta.json:
G1i. As G1 (sites added since 14 April, cumulative), stacked by IGBP class in the paper's order and colours (PAPER_IGBP_ORDER and PAPER_IGBP_COLOURS from R/plot_constants.R). Each site's class is from the latest listing it appears in. Show only classes with at least one added site in the legend.
G1c. As G1, stacked by country, using the same 8 countries and colours as A4 plus "Other countries" (grey). Show only countries with at least one added site in the legend.
G3i. As G3 (site-years listed from 14 April, stacked from 0), stacked by IGBP class as in A3.
G3c. As G3, stacked by country as in A4.

Check programmatically that every stacked total equals G1 or G3 at every listing. Open each PNG at full size and check that nothing overlaps. Add the four to contact_sheet_G_ic.png. Report briefly in SHUTTLE_MONITOR/docs/report_back_<date>_G_ic.md: added sites by IGBP class and by country, the checks, and anything unexpected. Do not interpret.

Write SESSION_LOG entries at the start, if anything goes wrong, and at the end, committing and pushing each. Save this prompt as logs/prompts/<date>_shuttle_townhall_G_ic.md. Log, commit and push per CLAUDE.md.
