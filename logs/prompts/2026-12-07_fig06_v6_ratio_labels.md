Task: revise the Fig. 6 ratio panel from v5 to v6. Build a new script, scripts/candidate_fig06_v6.R, starting from scripts/candidate_fig06_v5.R, and write the outputs to review/figures/candidates/fig06_v6/. Do not modify v5, v4 or any paper figure. Data, snapshot, QC rule, ratio definitions (mean NT/DT denominator), size, fonts, line widths, colours and axis cut at 20 all stay as in v5.

Changes
1. Terminology: replace "half-range" everywhere (figure text, .legend.txt caption and technical notes, report, meta.json notes) with "u*-threshold uncertainty". Define it once in the caption: half the spread between the 16th and 84th percentiles of the u*-threshold ensemble; for GPP and RECO, the mean of the NT and DT values.
2. x-axis title: "Method difference relative to u*-threshold uncertainty". The technical form (absolute difference divided by the u*-threshold uncertainty) goes in the caption, not on the axis.
3. Two dots on the r = 1 line:
   - NEE: a filled black dot where the NEE curve crosses r = 1 (y = share of site-years with r ≤ 1, 82.25%), labelled "82%".
   - GPP and RECO: a single filled dark-grey dot at the median of the four GPP/RECO values at r = 1 (VUT and CUT for each; median of 20.59, 20.45, 21.19 and 22.14% = 20.89%), labelled "21%". Recompute these from the data; do not hard-code them.
   - Dot diameter about 1.5 mm; labels 6 pt, placed beside the dots so they overlap no line, no dot and the "r = 1" label.
4. Legend box: remove the n values and the "% below 1" values. Keep only the line key: NEE (VUT vs CUT), GPP VUT, GPP CUT, RECO VUT, RECO CUT, with their line styles and colours. Shrink the box to fit.
5. Caption (.legend.txt): say what the two dots mark, including that the 21% dot is the median of the four GPP and RECO lines and that the individual lines range from 20 to 22%. Keep the n values, the beyond-axis counts, the larger-of-two-denominator sentence and the 68% normal reference in the caption or the technical notes.

Checks (write fig06v6_checks.csv; all must pass or be reported in the log)
- All numbers match v5 and v4 tables exactly.
- The dot y values equal the recomputed ECDF values at r = 1 (NEE) and their stated median (GPP/RECO).
- Neither dot label, the legend box nor the "r = 1" label overlaps any line, dot or other label (0.5 mm margin, same method as v5).
- No figure text contains "half-range" or "n =".
- Fonts embedded, text 6 to 7 pt, no bold.

Write a short report_<date>.md listing the changes from v5 and the check results, and view the PNG at full size before committing.

Write SESSION_LOG entries at the start, if anything goes wrong, and at the end, committing and pushing each. Save this prompt as logs/prompts/2026-12-07_fig06_v6_ratio_labels.md. Log, commit and push per CLAUDE.md.
