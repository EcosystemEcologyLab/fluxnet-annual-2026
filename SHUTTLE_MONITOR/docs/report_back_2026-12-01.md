# SHUTTLE_MONITOR — sites and site-years over time, report back (2026-12-01)

Task: `logs/prompts/2026-12-01_shuttle_growth.md`. Script: `code/02_growth.R` (run from the repo
root). Listings only; no data were downloaded. The listings were only read. Nothing was written to
`data/snapshots/`, and `.env`, the snapshot settings and the paper's scripts and outputs are
unchanged (see "Confirmation" at the end).

Outputs:
- `tables/shuttle_growth.csv` (+ `.meta.json`)
- `figures/fig_shuttle_growth.pdf`, `figures/fig_shuttle_growth.png` (7 × 3 in, PNG at 300 dpi),
  `figures/fig_shuttle_growth.legend.txt`, `figures/fig_shuttle_growth.meta.json` (one companion
  for both formats, which share a base name; it lists every input file).

## Method

- **Files read:** every `fluxnet_shuttle_snapshot_*.csv` in `data/snapshots/` (28),
  `data/snapshots/check_only/` (1) and `SHUTTLE_MONITOR/listings/` (1), 30 files in total.
  `data/snapshots/archive_20260507/` was not read, since the task named only those folders.
- **One listing per day:** the last file of each calendar day (local time in the file name) was
  kept, leaving 13 listings. Of these, 1 was omitted (below) and **12 were used**.
- **Site-years:** `last_year - first_year + 1` per site, summed by `data_hub`. In every listing,
  `first_year` and `last_year` are present and integer for all rows, and no site has
  `last_year < first_year`. No `data_hub` value other than AmeriFlux, ICOS and TERN occurs.

## Listings used (12)

| Date | File kept (last that day) | Other files that day (not used) |
|---|---|---|
| 28 Mar 2026 | `data/snapshots/…_20260328T191413.csv` | `…T153608` |
| 2 Apr 2026 | `data/snapshots/…_20260402T231017.csv` | `…T230904` |
| 14 Apr 2026 | `data/snapshots/…_20260414T154430.csv` | 15 earlier files, `…T143139` to `…T153648` |
| 28 Apr 2026 | `data/snapshots/…_20260428T231049.csv` | — |
| 19 May 2026 | `data/snapshots/…_20260519T235757.csv` | — |
| 20 May 2026 | `data/snapshots/…_20260520T000609.csv` | — |
| 1 Jun 2026 | `data/snapshots/…_20260601T224043.csv` | — |
| 24 Jun 2026 | `data/snapshots/…_20260624T095651.csv` | — |
| 1 Sep 2026 | `data/snapshots/…_20260901T094522.csv` | — |
| 20 Sep 2026 | `data/snapshots/…_20260920T102211.csv` | — |
| 24 Nov 2026 | `data/snapshots/check_only/…_20261124T125845.csv` | — |
| 30 Nov 2026 | `SHUTTLE_MONITOR/listings/…_20261130T111830.csv` | — |

## Listings omitted (1)

| Date | File | Reason |
|---|---|---|
| 12 Apr 2026 | `data/snapshots/fluxnet_shuttle_snapshot_20260412T024606.csv` | No AmeriFlux rows (ICOS 280, TERN 51 present) |

## Table: `tables/shuttle_growth.csv`

Columns: `listing_date`, `listing_time`, `listing_file`, `data_hub`, `n_sites`, `n_site_years`
(time and file are omitted below).

| Date | AmeriFlux sites | ICOS sites | TERN sites | Total sites | AmeriFlux site-years | ICOS site-years | TERN site-years | Total site-years |
|---|---|---|---|---|---|---|---|---|
| 28 Mar | 52 | 256 | 9 | 317 | 368 | 2,217 | 76 | 2,661 |
| 2 Apr | 53 | 272 | 9 | 334 | 370 | 2,368 | 76 | 2,814 |
| 14 Apr | 340 | 280 | 52 | 672 | 2,582 | 2,421 | 437 | 5,440 |
| 28 Apr | 340 | 324 | 52 | 716 | 2,582 | 2,721 | 437 | 5,740 |
| 19 May | 340 | 326 | 52 | 718 | 2,582 | 2,733 | 437 | 5,752 |
| 20 May | 340 | 326 | 52 | 718 | 2,582 | 2,733 | 437 | 5,752 |
| 1 Jun | 375 | 332 | 52 | 759 | 2,925 | 2,771 | 437 | 6,133 |
| 24 Jun | 375 | 340 | 52 | 767 | 2,925 | 2,802 | 437 | 6,164 |
| 1 Sep | 381 | 348 | 52 | 781 | 2,958 | 2,909 | 437 | 6,304 |
| 20 Sep | 381 | 348 | 52 | 781 | 2,958 | 2,938 | 437 | 6,333 |
| 24 Nov | 381 | 352 | 51 | 784 | 2,958 | 3,039 | 424 | 6,421 |
| 30 Nov | 381 | 352 | 51 | 784 | 2,958 | 3,039 | 424 | 6,421 |

## Totals at the first and latest listing, by hub

| Hub | Sites, 28 Mar | Sites, 30 Nov | Site-years, 28 Mar | Site-years, 30 Nov |
|---|---|---|---|---|
| AmeriFlux | 52 | 381 | 368 | 2,958 |
| ICOS | 256 | 352 | 2,217 | 3,039 |
| TERN | 9 | 51 | 76 | 424 |
| **Total** | **317** | **784** | **2,661** | **6,421** |

## Figure

![fig_shuttle_growth](../figures/fig_shuttle_growth.png)

Two panels side by side with the same date axis: (a) sites and (b) site-years, as areas stacked by
hub (AmeriFlux at the bottom, then ICOS, then TERN), drawn as steps that hold each listing's value
until the next listing. A dot marks the total at each listing, and the totals at the first and
latest listing are printed beside their dots. There is no title inside the image, and the hub
legend is below the panels.

- **Colours:** Okabe–Ito blue `#0072B2` (AmeriFlux), orange `#E69F00` (ICOS) and green `#009E73`
  (TERN). They pass the colour-vision-deficiency (CVD) and normal-vision separation checks of the
  palette validator (worst adjacent pair ΔE 11.4 protan). Orange is below 3:1 contrast against
  white, so hub identity is also carried by the legend and the table.
- **PDF:** written with Quartz, since `cairo_pdf` is unavailable on this machine.

### Checks

- **Programmatic, in `code/02_growth.R`; the script stops on any mismatch.** All six checks pass.
  From the built plot, compared with the table:
  - The dot dates in both panels equal the 12 listing dates.
  - Dot heights equal the table's per-listing totals of sites and site-years.
  - The four printed labels are 317, 784, 2,661 and 6,421, the table's totals at the first and
    latest listing.
  - At each listing date, the top of the stacked area equals the table total.
- **Visual:** the PNG was opened at full size (2100 × 900 px).
  - In the first render, the first-listing labels "317" and "2,661" overlapped the 2 April dot. The
    end labels were moved beside their dots (first to the left, latest to the right), and the date
    axis was widened to fit them.
  - In the final render, no label overlaps a dot, an area, an axis or another label. The legend and
    the axis labels are clear.
  - The dots for 19 and 20 May, one day apart, overlap each other. The dots for 24 and 30 November
    nearly touch. This follows from the listing dates.

## Anything unexpected

- **14 April:** all 16 files that day are byte-identical (as found in the 30 November report), so
  taking the last rather than the first makes no difference. The same holds for 28 March and
  2 April.
- **24 and 30 November:** the two listings are not byte-identical, but their counts are equal. All
  784 `site_id` values, `first_year`, `last_year`, `fluxnet_product_name` and `product_id` are
  identical between them. The differences are only in `team_member_name` and `team_member_role`
  (2 sites each), `team_member_email` (3 sites) and `product_citation` (1 site).
- **19 and 20 May:** the listings are byte-identical, 8 minutes apart across midnight. As separate
  calendar days, both are kept.
- **TERN:** TERN has 9 sites on 28 March and 2 April, and 52 from 14 April (51 on 12 April, which
  is omitted). It falls to 51 sites on 24 November (AU-GWW removed, as recorded in the 30 November
  history). The hub is present in every listing, so no listing is omitted for this.
- **AmeriFlux:** AmeriFlux has 52–53 sites on 28 March and 2 April, and 340 from 14 April. It is
  present in both early listings, so they are kept.

## Confirmation

`git status` after the run: only paths under `SHUTTLE_MONITOR/` changed, besides `SESSION_LOG.md`
and the saved prompt `logs/prompts/2026-12-01_shuttle_growth.md`, which the task asked for. Nothing
under `data/snapshots/`, `.env`, `R/` or `scripts/` was modified.
