SHUTTLE_MONITOR: move the step labels in townhall candidates A2, A3 and A4 above the curve. Edit code/04_townhall_A_versions.R and rebuild A2, A3, A4 and contact_sheet_A_versions.png in place (same file names); change nothing else in the figures, data or other candidate files. Same rules as before: listings only, no downloads; do not touch data/snapshots/, .env, the snapshot settings or any paper script or output; confirm with git status that only SHUTTLE_MONITOR/ changed (plus SESSION_LOG and the saved prompt).

- Place every step label above the stacked area, in the white space between the curve and the top of the plot, as in the original candidate A (cand_A_siteyears_by_hub). No label may overlap the coloured areas.
- Each label connects to its listing dot with a short vertical leader that starts at the dot and goes up; no leader may cross the coloured areas.
- Stagger label heights where needed so labels do not overlap each other, the dots or the latest total ("6,421"), and raise the y-axis upper limit only as far as needed to fit them.
- In the merged April label, write "2 to 14 April" instead of "2–14 April".
- In A4, relabel the "Other" band and its legend entry as "Other countries".
- Use the same label positions in A2, A3 and A4.

Check programmatically that no label box intersects the stacked areas, another label or the total, and open each PNG at full size to confirm. Report briefly in SHUTTLE_MONITOR/docs/report_back_<date>_A_labels.md: the new y-axis limit, the checks, and anything unexpected.

Write SESSION_LOG entries at the start, if anything goes wrong, and at the end, committing and pushing each. Save this prompt as logs/prompts/<date>_shuttle_townhall_A_labels.md. Log, commit and push per CLAUDE.md.
