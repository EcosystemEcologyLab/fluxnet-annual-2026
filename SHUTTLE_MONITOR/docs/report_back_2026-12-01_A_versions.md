# SHUTTLE_MONITOR — townhall candidate A versions, report back (2026-12-01)

Task: `logs/prompts/2026-12-01_shuttle_townhall_A_versions.md`. Script:
`code/04_townhall_A_versions.R` (run from the repo root). Listings only; no downloads.

- **Inputs:**
  - the 12 listings named in `tables/shuttle_growth.csv` (read only);
  - `tables/townhall_step_components.csv`, for the step labels;
  - `R/plot_constants.R`, for `PAPER_IGBP_ORDER` and `PAPER_IGBP_COLOURS` only. Only those two
    assignments were parsed; nothing else in the file was run.
- **Existing candidate files (A–F and `contact_sheet.png`):** checksums were taken before the run
  and are identical after it.

## Outputs (`figures/townhall_candidates/`)

| File | Shows |
|---|---|
| `cand_A2_siteyears_by_hub` | Candidate A with the 2 and 14 April labels merged, and the y axis stopping at 6,800, just above the latest total of 6,421 |
| `cand_A3_siteyears_by_igbp` | As A2, stacked by IGBP class, with a one-column legend at the right |
| `cand_A4_siteyears_by_country` | As A2, stacked by country: 8 countries plus "Other", with the legend at the right |
| `contact_sheet_A_versions.png` | A2, A3 and A4 as labelled thumbnails |

**Format and style:**
- Each figure has `.pdf` (Quartz), `.png` (200 dpi, 2000 × 1120 px), `.legend.txt` and
  `.meta.json`. The figures are 10 × 5.6 in, with axis text at 18 pt and other text at 16 pt.
- A2–A4 share the same step labels, positions and leaders. The labels sit in opaque white boxes
  inside the stacked area, below their dots. That keeps them clear of the lower y limit.

## The merged label and its counts

Drawn at the 14 April dot (2 April vs 28 March, then 14 April vs 2 April), on three lines:
"**+355 sites, 2–14 April:** / 288 AmeriFlux, 43 TERN, / 24 ICOS".

| Step | Hub | Sites added | Site-years added |
|---|---|---|---|
| 2 Apr | AmeriFlux | 1 (US-ARc) | 2 |
| 2 Apr | ICOS | 16 | 151 |
| 14 Apr | AmeriFlux | 287 | 2,212 |
| 14 Apr | ICOS | 8 | 53 |
| 14 Apr | TERN | 43 | 350 |
| **Both** | | **355** (288 AmeriFlux, 43 TERN, 24 ICOS) | **2,768** |

- **Not in the label:** on 14 April, 7 TERN sites were also extended, adding 11 site-years. No
  sites were removed in either step.
- **Check:** 355 equals the change in sites listed from 28 March (317) to 14 April (672).
- **Wording.** The task's example, "+N sites as AmeriFlux and TERN joined", was not used. Both
  hubs are already in the 28 March listing, with 52 AmeriFlux and 9 TERN sites, so "joined" would
  not match the listings. The label states the count and the hubs instead. The wording is easy to
  change in the script (`merged_text`).
- **The other labels** are unchanged from A: "+44 ICOS sites" (28 Apr), "+35 AmeriFlux sites"
  (1 Jun), "42 ICOS sites extended to 2025" (1 Sep) and "56 ICOS sites extended to 2025 or 2026"
  (24 Nov). They are built from the step table with A's rule: a part with at least 10 sites is
  named.

## The 8 countries (A4) and their site-years

The country comes from the `site_id` prefix (ISO 3166-1 alpha-2), with `UK` read as GB as before.
Only GB needed assigning by hand.

| Band (bottom → top) | Code | Site-years, 30 Nov | Sites, 30 Nov | Site-years, 28 Mar | Colour |
|---|---|---|---|---|---|
| United States | US | 2,395 | 308 | 143 | `#257de0` |
| Canada | CA | 418 | 48 | 176 | `#f47230` |
| Australia | AU | 380 | 42 | 69 | `#00b894` |
| Germany | DE | 355 | 32 | 231 | `#f2a600` |
| Japan | JP | 354 | 34 | 338 | `#ee7fac` |
| China | CN | 301 | 37 | 103 | `#008a17` |
| Italy | IT | 270 | 26 | 157 | `#6a4ce2` |
| France | FR | 222 | 18 | 189 | `#ec4647` |
| Other (46 countries) | — | 1,726 | — | 1,255 | `#BDBDBD` |
| **Total** | | **6,421** | | **2,661** | |

- **The cut:** the next countries are Switzerland (179), Spain (171), Finland (110) and Russia
  (109). There is no tie at 8th place.
- **Colours:** the dataviz skill's validated 8-slot palette, in slot order from the bottom band up.
  - Neighbouring bands pass the validator: worst colour-vision-deficiency (CVD) ΔE 11.8, worst
    normal-vision ΔE 20.5.
  - Four colours are below 3:1 contrast against white, so the legend names every band.
  - Paul Tol's "muted" scheme was tried first. It failed the validator: CVD ΔE 5.2 between
    neighbouring bands, and colours outside the lightness and chroma limits.

## A3 (IGBP)

- **Classes:** all 15, stacked in paper order from the bottom (ENF lowest, SNO on top), in the
  paper colours. The legend lists them top to bottom in the same order as the bands.
- **Class assignment:** each site is counted at every date in its IGBP class in the latest listing
  in which it appears.
  - Seven sites change class between listings (listed in the previous report).
  - So at some dates the A3 class bands differ from each listing's own class totals: 6 classes at
    28 Mar and 2 Apr; then CSH and ENF (±10 site-years) from 14 Apr to 20 Sep; CRO and GRA (±1) on
    14 Apr.
  - The stacked total is the same at every date.

## Checks

**Programmatic: 28 checks, all TRUE.** The script stops on any failure.

- **Inputs:**
  - Per-listing, per-hub site-years from the listings equal `tables/shuttle_growth.csv`.
  - The step table agrees with the listings: per step and hub, its parts sum to the change in
    site-years and sites.
- **Labels:**
  - 2 and 14 April are among A's six labelled steps.
  - The merged steps contain no removals.
  - The merged count (355) equals the change in sites from 28 March to 14 April.
  - The four kept labels are exactly A's texts.
- **Each of A2, A3 and A4 (7 checks):**
  - **The stacked top equals A's total at every one of the 12 listings**, using the step points
    actually drawn.
  - The group sums equal A's totals at every listing.
  - The dot heights equal A's totals.
  - The drawn labels equal the label texts.
  - The end totals drawn are 2,661 and 6,421.
  - The latest total is below the y limit.
  - Every label sits below its dot.
- **Extra checks:**
  - A2: each hub band equals `shuttle_growth.csv` at every listing.
  - A4: the top 8 plus "Other" sum to the latest total.

**Visual:** each PNG was opened at full size (2000 × 1120 px), and the contact sheet at
2160 × 480 px. Problems found and fixed:
- **Leader through a box (A3, A4):** the side legend narrows the panel, so the 1 September leader
  passed through the merged label's box. The merged label was put on three lines, and the early
  labels were respaced.
- **See-through boxes:** at 92% opacity, the coloured bands showed through the label boxes. They
  are now opaque white.
- **Contact sheet:** the thumbnails were cropped at the sides. They are now sized to the cell
  width.

**Final renders:**
- No label overlaps another label, a dot, an axis or the legend, and no leader crosses a box.
- The thinnest A3 bands (SNO, BSV, CVM) are slivers at the top of the stack.
- The dots for 19 and 20 May overlap, and those for 24 and 30 November nearly touch. Both come
  from the listing dates.

## Anything unexpected

- **"Joined" wording:** see above. Both AmeriFlux and TERN are in the first (28 March) listing.
- **"Other" in A4:** it is the largest band at the latest listing (1,726 site-years), larger than
  every country except the US.
- **First listing in A4:** at 28 March, Japan (338 site-years) is larger than the US (143).
- **AU-GWW:** its removal on 24 November (−13 site-years) is inside the Australia band in A4 and
  the EBF band in A3. It is not labelled, as in A.

## Confirmation

`git status` after the run: only `SHUTTLE_MONITOR/` changed, plus `SESSION_LOG.md` and the saved
prompt. Nothing in `data/snapshots/`, `.env`, `R/` or `scripts/` was modified.
