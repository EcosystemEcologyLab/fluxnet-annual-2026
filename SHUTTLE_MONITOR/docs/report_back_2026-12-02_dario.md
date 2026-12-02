# Report back: townhall figures G1 to G4, after Dario's comments (2026-12-02)

Prompt: `logs/prompts/2026-12-02_shuttle_townhall_dario.md`.
Script: `SHUTTLE_MONITOR/code/05_townhall_dario.R`. Run from the repo root:
`Rscript SHUTTLE_MONITOR/code/05_townhall_dario.R`.

Listings only, no downloads. The script reads the 12 listings named in `tables/shuttle_growth.csv` and
`tables/townhall_step_components.csv`, and writes only to `SHUTTLE_MONITOR/figures/townhall_candidates/`.
All existing candidate files, `shuttle_events.csv` and the other tables are unchanged.

## Outputs

All in `SHUTTLE_MONITOR/figures/townhall_candidates/`, each as `.png` (10 × 5.6 in, 200 dpi), `.pdf`
(Quartz), `.legend.txt` and `.meta.json`:

| | File | y axis | y-axis limit |
|---|---|---|---|
| G1 | `cand_G1_sites_added_by_hub` | Sites added since 14 April | 150 |
| G2 | `cand_G2_siteyears_added_by_hub` | Site-years added since 14 April | 1,740 |
| G3 | `cand_G3_siteyears_by_hub_from_14apr` | Site-years listed | 8,700 |
| G4 | `cand_G4_sites_by_hub_from_14apr` | Sites listed | 1,360 |

There is also `contact_sheet_G.png` (+ `.meta.json`), with G1 to G4 in a 2 × 2 grid.

All four figures use the same style:
- The x axis runs from 14 April to 31 December 2026, with ticks on the first of each month from May to December.
- There are 10 listing dots, from 14 April to 30 November.
- The hub colours are A2's.
- Axis text is 18 pt and all other text is 16 pt. There is no title inside the image.
- The legend lists AmeriFlux, ICOS and TERN in all four figures. G1 and G2 have no TERN band, because TERN's
  value is 0 at every listing.
- Bold totals:
  - G1 and G2 show only the latest total (113 and 994).
  - G3 and G4 show the latest total (6,434 and 785) and the 14 April total (5,440 and 672).
  - The axis starts on the 14 April dot, so there is no room to the left of that dot. The 14 April total is
    therefore drawn as a bold label, joined to its dot by a leader.

## AU-GWW treatment

- **Listings.** AU-GWW (TERN) is last listed on 20 September 2026, with first_year 2013, last_year 2025 and
  13 site-years. It is absent from the 24 November (`data/snapshots/check_only/…20261124T125845.csv`) and
  30 November listings. The script checks all of this.
- **Carry-forward.** In G1 to G4 only, the script adds AU-GWW's 20 September record to the 24 and 30
  November listings, as still present. A check confirms that this changes only TERN at those two dates, by
  +1 site and +13 site-years.
- **Effect on TERN.** With AU-GWW carried forward, TERN has 52 sites and 437 site-years at every listing from
  14 April onwards. The step table shows one AU-GWW row, a 24 November removal (−1 site, −13 site-years).
  This is the only row the carry-forward removes, and the script checks that.
- **Legends.** Every `.legend.txt` says that AU-GWW is carried forward and why. Every `.meta.json` notes field
  records it too.
- **Files not changed.** `shuttle_events.csv`, `shuttle_growth.csv`, `townhall_step_components.csv` and the
  other tables are unchanged.

The Shuttle log line showing the skip is in `SHUTTLE_MONITOR/logs/shuttle_listall_20261130T111830.log`, lines 14–17:

```
2026-11-30 11:18:54,099 - fluxnet_shuttle.plugins.tern - WARNING - Error processing site AU-GWW: 1 validation error for BadmSiteGeneralInfo
site_name
  String should have at least 1 character [type=string_too_short, input_value='', input_type=str]
    For further information visit https://errors.pydantic.dev/2.13/v/string_too_short. Skipping this site.
```

The lines just before it in the same log read:
- "Successfully parsed BIF metadata for 54 sites"
- "Successfully parsed product metadata for 52 sites"
- "Processing 52 sites with complete metadata"

After it, the log reports `'TERN': 51`.

No Shuttle log for the 24 November listing was found in the repository; `grep` over `logs/`,
`SHUTTLE_MONITOR/` and `data/snapshots/` finds the skip line only in the 30 November log. Treating the
24 November absence the same way rests on the prompt, not on a log line.

## Totals

All values below are with AU-GWW carried forward.

| Listing | G1 sites added | G2 site-years added | G3 site-years | G4 sites |
|---|---|---|---|---|
| 14 Apr | 0 | 0 | 5,440 | 672 |
| 28 Apr | 44 | 300 | 5,740 | 716 |
| 19 May | 46 | 312 | 5,752 | 718 |
| 20 May | 46 | 312 | 5,752 | 718 |
| 1 Jun | 87 | 693 | 6,133 | 759 |
| 24 Jun | 95 | 724 | 6,164 | 767 |
| 1 Sep | 109 | 864 | 6,304 | 781 |
| 20 Sep | 109 | 893 | 6,333 | 781 |
| 24 Nov | 113 | 994 | 6,434 | 785 |
| 30 Nov | 113 | 994 | 6,434 | 785 |

By hub, from 14 April to 30 November:
- AmeriFlux: +41 sites, +376 site-years.
- ICOS: +72 sites, +618 site-years.
- TERN: +0 sites, +0 site-years.

The change in sites listed from 14 April is 785 − 672 = 113. The change in site-years is 6,434 − 5,440 = 994.

## Every label and its counts

Site-years per part come from the step components. Every count is checked against the listings, as described
under "Checks" below.

### G1 and G4 (identical step labels)

| Step | Label | Parts (sites, site-years) |
|---|---|---|
| 28 Apr | +44 ICOS sites | ICOS added 44 (300) |
| 19 May | +2 ICOS sites | ICOS added 2 (12) |
| 1 Jun | +35 AmeriFlux sites / +6 ICOS sites | AmeriFlux added 35 (343); ICOS added 6 (38) |
| 24 Jun | +8 ICOS sites | ICOS added 8 (31) |
| 1 Sep | +8 ICOS sites / +6 AmeriFlux sites | ICOS added 8 (46); AmeriFlux added 6 (33) |
| 24 Nov | +4 ICOS sites | ICOS added 4 (22) |

- **Sum.** The label counts sum to 113 (44 + 2 + 41 + 8 + 14 + 4), which equals the G1 total.
- **Merges.** No G1 or G4 labels were merged.
- **Order within a label.** Lines are ordered by number of sites, largest first. At 1 September that puts
  "+8 ICOS sites" above "+6 AmeriFlux sites".
- **G4 only.** G4 also has the bold label "672", for the 14 April total.

### G2

| Step(s) | Label | Parts (sites, site-years) |
|---|---|---|
| 28 Apr | +44 ICOS sites | ICOS added 44 (300) |
| 19 May + 1 Jun, drawn at 1 Jun | 19 May to 1 June: / +35 AmeriFlux sites / +8 ICOS sites | AmeriFlux added 35 (343); ICOS added 2 + 6 = 8 (12 + 38) |
| 24 Jun | +8 ICOS sites | ICOS added 8 (31) |
| 1 Sep + 20 Sep, drawn at 20 Sep | 1 to 20 September: / 58 ICOS sites extended to 2025 / +8 ICOS sites / +6 AmeriFlux sites | ICOS extended 42 + 16 = 58 distinct sites, all to 2025 (43 + 16 site-years); ICOS added 8 (46); AmeriFlux added 6 (33) |
| 24 Nov | 56 ICOS sites extended to 2025 or 2026 / +4 ICOS sites | ICOS extended 56 (68); ICOS added 4 (22) |

- **Line order.** Lines within a label are ordered by |change in site-years|, largest first.
- **Unnamed first_year changes.** The labels do not name changes in first_year. These are included in the G2
  totals and listed in the G2 legend, a net +42 site-years:

  | Step | Change | Sites | Site-years |
  |---|---|---|---|
  | 1 Sep | earlier first_year | DE-Hzd, DE-RuW | +19 |
  | 1 Sep | later first_year | FI-Let | −1 |
  | 20 Sep | earlier first_year | GF-Guy | +13 |
  | 24 Nov | earlier first_year | DE-Kli, SE-Deg | +19 |
  | 24 Nov | later first_year | DE-RuW | −8 |

- **Check.** The parts sum to 994: 300 + 12 + 381 + 31 + (46 + 33 + 43 + 19 − 1) + (16 + 13) + (22 + 68 + 19 − 8).

### G3 (A2's labels after 14 April; the merged April label is removed)

| Step | Label | Parts named (sites, site-years) |
|---|---|---|
| 14 Apr | **5,440** (bold total) | — |
| 28 Apr | +44 ICOS sites | ICOS added 44 (300) |
| 1 Jun | +35 AmeriFlux sites | AmeriFlux added 35 (343) |
| 1 Sep | 42 ICOS sites extended to 2025 | ICOS extended 42 (43) |
| 24 Nov | 56 ICOS sites extended to 2025 or 2026 | ICOS extended 56 (68) |

The labelled steps and the label texts use A2's rule:
- Steps: the six largest steps by |change in site-years| over all 12 listings. Of these, the steps after
  14 April are 28 Apr, 1 Jun, 1 Sep and 24 Nov.
- Parts: a part is named if it involves at least 10 sites.

The texts are identical to A2's four kept labels.

## Merging (G2)

- **Rule.** The script tries the lowest y-axis limit, up to 2 × the latest total, at which every label fits.
  If none fits, it merges the two adjacent labels whose steps are closest in time and tries again. A merged
  label is drawn at the later step, starts with its date range, and counts each site once.
- **Where it applied.** In G2 the seven separate labels did not fit. Two merges were made:
  - 19 May + 1 June (13 days apart).
  - 1 + 20 September (19 days apart).
- **The separate labels did not fit at any limit tried.** In a diagnostic run, the seven separate labels also
  failed at limits of 3,000, 4,000, 6,000 and 9,000. At those limits every combination of sides either put a
  box over another label's leader or ran out of height.
- **G1, G3 and G4.** These fit without merging.

## Checks

All 79 programmatic checks pass (the script stops on any failure).

**Listings and AU-GWW**
- AU-GWW is last listed on 20 September and is absent on 24 and 30 November. The record carried forward is
  TERN's.
- No site changes hub.
- Without the carry-forward, the hub totals equal `shuttle_growth.csv`. The carry-forward adds exactly 1 TERN
  site and 13 site-years on 24 and 30 November, and nothing else.

**Step components**
- The step components recomputed from the listings after 14 April equal `townhall_step_components.csv` once
  its single AU-GWW row is dropped. That row is the 24 November removal.
- There are no removals or shortenings after 14 April.

**Totals (requested)**
- G1's latest total equals the change in sites from 14 April: 113.
- G2's latest total equals the change in site-years from 14 April: 994.
- At every listing and hub, G1's count of new sites equals the change in sites.
- G1 and G2 start at 0 on 14 April and never decrease.
- G2's cumulative value equals the running sum of the step parts.

**Label counts (requested)**
- For every label, each line's site count, hub, component and new last_year(s) are parsed back from the drawn
  text.
- They are compared with a direct comparison of two listings: the listing before the label's first step and
  the listing at its last step. The comparison counts sites added per hub, and sites in both listings whose
  last_year rose, with their new years. For G1, G2 and G4, every hub part must be named.
- The G1 and G4 label counts sum to 113.
- Every labelled step is covered exactly once.
- The G3 labels equal A2's four kept labels.

**Drawn figures (each of G1 to G4)**
- The top of the stack equals the total at every listing.
- Each band equals its hub's value.
- The dots equal the totals.
- The labels and the latest total are drawn.
- The first listing is 14 April.

**Geometry (each of G1 to G4, in that figure's own scale)**
- Label boxes clear the stacked area, each other, the dots and the latest total, and lie inside the panel.
- Leaders start at their dot, go up clear of the area, and clear the other boxes and the latest total.

**Viewed at full size**
- Each PNG was opened at full size, along with the contact sheet. No overlaps were seen.
- The G2 PDF was also rendered to PNG and viewed; it matches the PNG.

**Scope**
- `git status`: the only new or changed files are `SHUTTLE_MONITOR/code/05_townhall_dario.R`, the G1–G4 and
  contact-sheet files, and this report, plus `SESSION_LOG.md` and the saved prompt.
- No tracked file outside these was modified.

## Anything unexpected

- **G2 needed merges.** The prompt allows merging only where labels would otherwise overlap. G2's seven
  separate labels did not fit at any y-axis limit tried, up to 9,000 (9 × the latest total). The 2 × cap used
  here is this script's choice, not part of the prompt.
- **Long leader to "5,440" in G3.** Its box, at the left edge, spans the 28 April leader, so the box must sit
  above the 28 April label. Its leader runs from 5,440 up to about 7,800.
- **Same pattern for "672" in G4.** Its box also sits at the top-left, above the 28 April label.
- **G1/G2 versus a simple first-to-last difference.** G1 and G2 count changes from the 14 April listing.
  Because no site was removed after 14 April (with AU-GWW carried forward), G1 equals the plain difference in
  sites listed.
- **first_year changes.** About 42 of G2's 994 site-years (net) come from first_year changes, not from new
  sites or later last_years. These are listed above and in the G2 legend.
- **Commit grouping.** The session-start commit (`9ce2819`) staged the saved prompt together with
  `SESSION_LOG.md`, instead of committing the prompt separately as in earlier sessions.
