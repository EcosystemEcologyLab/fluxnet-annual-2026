AGU26 poster figures, round 2 (standard tier): poster renders of paper Fig. 1a (map), Fig. 4a (NEP continuity) and Fig. 6b (annual NEE uncertainty), Fig. 2 rebuilt at its new size, and a new four-panel Fig. 7, for Dave's poster on 10 December 2026 (44 in wide by 42 in high). Builds on 77d537f (R/poster_format.R and the FLUXNET_POSTER_MODE blocks).

Ground rules
- Leave the paper alone. The paper figures, the default outputs of their scripts and review/figures/draft_manuscript_v1/ stay unchanged; confirm with git status at the end.
- Write to review/figures/poster_agu26/. Keep the 5 November files and mark them superseded in the report; do not overwrite them.
- Build through the existing FLUXNET_POSTER_MODE pattern and R/poster_format.R (extend it if needed). Do not change paper defaults or R/presentation_format.R. For Figs. 1, 4 and 6, first identify the script and options that produced the draft_manuscript_v1 versions (review/figures/FIGURE_INVENTORY.md and the run logs), and build from those.
- Same data and numbers as the paper figures; no refresh to a newer listing. Some paper figures are still pinned to the 1 September snapshot and others to 20 September: use whatever each paper figure uses, record the snapshot file in each .meta.json, and list figure by snapshot in the report. Do not change any pin.
- Every value shown must match the paper's outputs. Check this programmatically and report the result.
- Follow CLAUDE.md, including the IGBP palette and order, Hard Rule 1 labelling of historical datasets as comparison data, and a .legend.txt and .meta.json for each figure.

Size and typography, at print size
- Build each figure at its printed size so point sizes are true. Target sizes: Fig. 1a about 16 in wide by 8 in tall; Fig. 2 about 16 in by 12 in; Fig. 4a about 12 in by 10 in; Fig. 6b about 12 in by 8 in; Fig. 7 about 12.5 in wide, height as needed up to 20 in.
- Axis titles at least 32 pt, tick labels at least 26 pt, legend text at least 24 pt, nothing anywhere below 22 pt, including inset text, direct labels and point labels.
- Lines about three times their paper weight; points enlarged to stay visible at viewing distance.
- Arial or Helvetica (whichever is installed), white background, colour-blind safe colours where CLAUDE.md does not fix them.
- No figure titles or panel letters inside the images. No site or site-year counts printed inside any figure; numbers go in the poster text.
- Outputs per figure: vector PDF with embedded fonts (check with pdffonts) and a 300 dpi PNG.

Fig. 1a, poster version
- The global map only: every site at its registered coordinates, darker where points overlap, as in the paper panel. No regional insets, no region outlines, no legend counts.
- Projection and land styling as in the paper.

Fig. 2, poster version (rebuild)
- As the 5 November version (main panel, Marconi, La Thuile and FLUXNET2015 lines labelled directly at their right-hand ends, record-length inset, single-column IGBP legend at right), rebuilt at about 16 in by 12 in, not scaled down from 20 by 15, so all type minimums still hold.

Fig. 4a, poster version
- The paper's panel (a) only: per-IGBP-class median net ecosystem production, FLUXNET2015 against the snapshot, error bars of plus or minus one standard deviation, dashed 1:1 line, IGBP colours.
- Label each class directly next to its point, with leader lines where needed so no label overlaps a point, bar or another label. No colour legend.
- Axis titles say which dataset is on which axis; FLUXNET2015 is labelled as comparison data per Hard Rule 1.

Fig. 6b, poster version
- The paper's panel (b) only: random, u* threshold and joint uncertainty of annual NEE for the VUT and CUT products, as box plots in the paper's style.
- Spell out the term names on the axis (for example "Random", "u* threshold", "Joint"); show VUT and CUT with a small legend or direct labels, whichever is clearer at this size.

Fig. 7, poster version (four panels)
- Message: there are many ways to assess network completeness, and no single metric is enough. The layout should show this; add no text that states it, and no text that claims causes.
- Panel 1 (top, full width, short): weighted Jaccard overlap for all six paper axes (Köppen-Geiger, land cover, aridity, biomass, NEE, ET) as points on a 0 to 1 scale, one row per axis, sorted by value, with the value printed beside each point. For land cover and NEE, add a second, open marker for the value with each site assigned the mapped class at its coordinates (the Supplementary Fig. S7 analysis), and a short key for the two marker types. Take the values from the paper's outputs (fig_07_network_sampling.legend.txt, the S7 outputs, or supplementary_data_2_sampling_ratios.csv by comparison type); do not recompute from new inputs. They should match the paper text: land cover 0.35 site-reported against 0.50 mapped, NEE 0.17 against 0.53.
- Panels 2 to 4, stacked below: the paper's per-class sampling-ratio bars for aridity, Köppen-Geiger and NEE, in the paper's encoding (log2 ratio, reference line at 1, bars truncated at the paper's limit with the ratio annotated, empty bars marked "none" for classes with land but no sites). Each panel gets a short header with the axis name and its Jaccard value, for example "Aridity, J = 0.68".
- Short readable class names (reuse the 5 November Köppen-Geiger labels; give aridity and NEE bins equally plain labels with units for NEE).
- One colour for all bars; drop the accent colour used on 5 November. No in-bar numbers (no tower counts or land percentages).
- Use the same site-value comparison as the paper's main Fig. 7 for panels 2 to 4.

Before committing, open every PNG at full size and check: nothing overlaps (labels, inset, legend, markers), every text element meets the minimum sizes (measure from the built plot, not by eye), the Jaccard values in panel 1 and the panel headers agree with each other and with the paper, and Fig. 4a's direct labels each sit next to the right point. Say in the report what you checked.

Report in review/figures/poster_agu26/report_<date>.md: file paths and printed sizes; the script and option used for each figure; the snapshot used by each figure; the class labels used in Fig. 7; the matching check and its result, including the six Jaccard values and the two mapped-class values with their sources; the pdffonts result; which 5 November files are superseded; and anything unexpected.

Write SESSION_LOG entries at the start, if anything goes wrong, and at the end, committing and pushing each. Save this prompt as logs/prompts/<date>_agu26_poster_figures_round2.md. Log, commit and push per CLAUDE.md.
