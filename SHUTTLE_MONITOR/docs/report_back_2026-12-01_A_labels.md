# SHUTTLE_MONITOR — A2–A4 step labels above the curve, report back (2026-12-01)

Task: `logs/prompts/2026-12-01_shuttle_townhall_A_labels.md`. Edited
`code/04_townhall_A_versions.R` and rebuilt, in place:
`cand_A2_siteyears_by_hub`, `cand_A3_siteyears_by_igbp`, `cand_A4_siteyears_by_country` (all
formats) and `contact_sheet_A_versions.png`. Listings only; no downloads. The other 26 candidate
files are byte-identical to before (checksums compared).

## Changes

- **Label placement:** the step labels sit above the stacked area, as in candidate A. Each is
  joined to its listing dot by a vertical leader that starts at the dot and goes up. The positions
  are the same in A2, A3 and A4.
- **Merged label:** it now reads "+355 sites, **2 to 14 April**: / 288 AmeriFlux, 43 TERN,
  24 ICOS". This is two lines rather than the three used inside the area, because above the curve
  nothing needs to pass to its right.
- **A4:** the grey band and its legend entry are now "Other countries".
- **Unchanged:** the label texts, data, colours, sizes and legends.

## New y-axis limit: 11,600

It was 6,800, with the labels inside the area; candidate A used 12,500. The labels are stacked in
four rows above the curve, bottom to top:

| Row | Label(s) |
|---|---|
| 1 | 1 Sep, centred on its leader |
| 2 | 1 Jun |
| 3 | 28 Apr (right of its leader) and 24 Nov (left of its leader) |
| 4 | merged 2 to 14 April |

**How the layout is computed:**
- Each row sits 0.08 in above the curve under its boxes and above the row below.
- The label boxes and the panel size of each version are measured (Helvetica, plus a 6% width and
  4% height margin, plus geom_label's 3 pt padding).
- The layout uses the largest box size over the three versions, so one set of positions fits all
  three.
- The y limit is the lowest value, in steps of 100 from 6,800, at which the top row fits under it.
  The axis breaks stay at 0–6,000, as in A.

## Checks

55 programmatic checks, all TRUE; the script stops on any failure. They comprise the 27 earlier
checks, adjusted so that labels must now sit above their dots, plus 8 new geometry checks and
1 position check for each of A2, A3 and A4. The geometry checks use each version's own scale:
- **Label boxes:**
  - each box clears the stacked area (box bottom above the highest total under its span);
  - no box intersects another box;
  - no box intersects either total ("2,661" and "6,421") or any listing dot;
  - every box is inside the panel.
- **Leaders:**
  - every leader starts at its dot and goes up, without entering the coloured area;
  - no leader crosses another label box or either total.
- **Positions:** the labels in the built plots are at the computed positions.

The smallest clearance between a box and the area is 195 site-years in A2 and 228 in A3/A4, under
the 1 Sep label (about 0.08 in on the page).

**Visual:** each PNG was opened at full size (2000 × 1120 px), and the contact sheet at
2160 × 480 px. No label overlaps the coloured areas, another label, a dot, either total or the
legend, and no leader crosses an area or a box.

## Anything unexpected

- **1 Sep had to be centred.** In the narrowest panel (A4, with the country legend at the side),
  "+35 AmeriFlux sites" to the right of 1 June reaches past 1 September. "42 ICOS sites extended"
  to the left of 1 September would reach back past 1 June. With both boxes beside their leaders,
  whichever sat lower would be crossed by the other's leader, and the check stopped the first run.
  Centring the 1 Sep label over its leader, in the lowest row, resolves this. Its leader is the
  shortest; the 24 Nov and 14 Apr leaders are the longest (rows 3 and 4).
- **Panel measurement:** reading the panel size from grid's viewport list returned nothing on this
  setup. The panel size is computed from the plot's gtable instead: the figure size minus the
  fixed rows and columns.
