Fig. 6 ratio panel, round v5: Nature-quality single-panel figure (exploratory). Builds on scripts/candidate_fig06_v4.R, version A (fig06v4_A_all, mean NT/DT u* half-range denominator); leave v4, v3 and all paper figures unchanged. Write to review/figures/candidates/fig06_v5/: fig06v5_ratio.{pdf,png,legend.txt,meta.json} and report_<date>.md. Same data, snapshot, QC rule and ratio definitions as v4. No downloads.

Format (Nature specifications)
- Single column: 89 mm wide, height as needed (aim about 70 to 80 mm). Vector PDF with embedded Helvetica or Arial (check with pdffonts); PNG at 600 dpi for viewing.
- Text 7 pt for axis titles and labels, 6 pt minimum anywhere, no bold except the panel letter if one is added (none needed for a single panel). Lines 0.5 to 1 pt; axis lines 0.5 pt. White background, no gridlines, no box around the plot.
- Unicode minus; sentence-case labels.

Content
- One panel, five ECDF lines as in v4 A: NEE (VUT vs CUT), GPP VUT, GPP CUT, RECO VUT, RECO CUT (DT vs NT).
- Line styles: NEE in black, 1 pt, so it stands out; GPP one colour and RECO another (colour-blind safe, e.g. Okabe-Ito green and orange), VUT solid and CUT dashed, 0.75 pt.
- Linear x axis 0 to 20 (v4 cut). Remove all in-panel "> 20: n" labels; put the counts beyond the axis in the .legend.txt caption text instead.
- Vertical dotted line at r = 1, labelled once ("r = 1") at the top of the line, small.
- Replace the scattered share labels with one compact legend, top right or bottom right inside the panel where it overlaps no line: one row per line giving its name, n and share below 1, aligned in columns, for example "NEE, VUT vs CUT   n = 3,956   82%". A short column header over the shares: "below r = 1". Check programmatically that the legend box does not intersect any line.
- x-axis title, two lines: "Method difference relative to u* uncertainty" / "(abs(difference) / u* half-range)". y-axis title, two lines: "Share of site-years" / "(cumulative)". y ticks 0, 0.5, 1.

Caption text, written to .legend.txt (draft for Dave to edit):
"Cumulative distribution of the ratio r between the difference produced by a method choice and the u* threshold uncertainty, for annual site-years passing the quality threshold (annual NEE QC ≥ 0.5). For NEE, the difference is between the variable (VUT) and constant (CUT) u* threshold products; for GPP and RECO, between the daytime (DT) and nighttime (NT) partitioning methods, for the VUT (solid) and CUT (dashed) products. The u* uncertainty is half the range between the 16th and 84th percentiles of the 40-member u* ensemble (for GPP and RECO, the mean of the NT and DT values). Values left of r = 1 indicate that the u* percentiles span the method difference. The x axis is truncated at 20; [counts per line] site-years lie beyond it. Using the larger of the NT and DT half-ranges instead of the mean raises the share below 1 for GPP and RECO from [x–y]% to [x–y]%. A random draw from the u* distribution would give about 68% below 1."
Fill the bracketed values from the v4 line stats.

Checks: every number in the legend box and caption matches tables/fig06v4_line_stats.csv and fig06v4_axis_cuts.csv (recompute, do not copy); legend box clear of all lines; pdffonts shows embedded fonts; measure that all text is 6 to 7 pt at 89 mm width. Open the PNG at full size.

Report briefly in review/figures/candidates/fig06_v5/report_<date>.md: final size, fonts, the numbers used, the checks, anything unexpected.

When finished, if a session named "claude-ea" is reachable through your session tools, send it "Fig. 6 v5 done: <commit hash>".

Write SESSION_LOG entries at the start, if anything goes wrong, and at the end, committing and pushing each. Save this prompt as logs/prompts/<date>_fig06_v5_nature_ratio.md. Log, commit and push per CLAUDE.md.
