AGU26 poster figures, round 3: Fig. 2 layout and Fig. 7 number format. Builds on d887f73 (R/poster_format.R and the FLUXNET_POSTER_MODE blocks); all round-2 ground rules, type minimums and output formats still apply.

Ground rules
- Leave the paper alone: paper figures, the default outputs of their scripts and review/figures/draft_manuscript_v1/ stay unchanged; confirm with git status at the end.
- Write to review/figures/poster_agu26/ with an _r3 suffix. Keep the round-2 files and mark them superseded in the report.
- Same data, numbers and snapshot pins as round 2 (Fig. 2: 20 September; Fig. 7: 1 September). Do not change any pin and do not touch .env.

Fig. 2, poster version r3 (fig02_poster_cumulative_siteyears_igbp_r3), at about 16 in wide by 10 in tall
- Move the Marconi, La Thuile and FLUXNET2015 labels inside the main panel: right-aligned just left of the 2025 end of each line, sitting just above its own line, bold, in the line's colour, on a white box so they read over the stacked areas. They must not overlap each other, the inset, the axes or the panel edge. The Marconi line is close to zero: keep its label above the line and clear of the x-axis.
- Remove the empty margin those labels occupied, so the main panel widens.
- Move the IGBP legend into a more compact block: either two columns at the right or a 5 by 3 block under the x-axis, whichever gives the wider main panel at 16 by 10 in while meeting the type minimums. Keep the CLAUDE.md IGBP order and colours; say in the report which you chose.
- Set the y-axis upper limit to the smallest round break above the maximum cumulative value (expected 6,500), starting at 0.
- Keep the record-length inset at upper left with no overlap of the stacked areas or labels. FLUXNET2015, La Thuile and Marconi stay labelled as comparison data per Hard Rule 1 in the .legend.txt.

Fig. 7, poster version r3 (fig07_poster_network_completeness_r3)
- Identical to round 2 except that every Jaccard value (panel 1 point labels and the panel 2 to 4 headers) is printed to two decimals, rounded from the stored values, not from the three-decimal labels. Expected: aridity 0.67, biomass 0.64, ET 0.48, Köppen-Geiger 0.40, land cover 0.35 (mapped 0.50), NEE 0.16 (mapped 0.53). Check programmatically that the printed values match these and each other.

Before committing, open both PNGs at full size and check that nothing overlaps (labels, inset, legend, lines), and measure every text element against the minimums from the built plot. Say in the report what you checked.

Report in review/figures/poster_agu26/report_<date>.md: file paths and printed sizes, the legend layout chosen for Fig. 2 and the resulting main-panel width compared with round 2, the y-axis limit, the Fig. 7 value check, the pdffonts result, superseded files, and anything unexpected.

Write SESSION_LOG entries at the start, if anything goes wrong, and at the end, committing and pushing each. Save this prompt as logs/prompts/<date>_agu26_poster_figures_round3.md. Log, commit and push per CLAUDE.md.
