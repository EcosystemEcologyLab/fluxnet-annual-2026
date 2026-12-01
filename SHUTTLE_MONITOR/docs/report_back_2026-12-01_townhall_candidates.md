# SHUTTLE_MONITOR — townhall candidate figures, report back (2026-12-01)

Task: `logs/prompts/2026-12-01_shuttle_townhall_candidates.md`. Script:
`code/03_townhall_candidates.R` (run from the repo root). Listings only; no downloads.
`report_back_2026-12-01.md` already held this morning's growth report, so this report has a
suffixed name. `fig_shuttle_growth.*` and `tables/shuttle_growth.csv` are unchanged.

## Outputs (`figures/townhall_candidates/`)

- Each variant has `.pdf` (Quartz), `.png` (200 dpi), `.legend.txt` and `.meta.json`. Every
  figure is 10 × 5.6 in on a white background, with no title inside the image.
- `contact_sheet.png` (+ `.meta.json`) shows all six as labelled thumbnails A–F.
- New table: `tables/townhall_step_components.csv` (+ `.meta.json`) holds the counts behind every
  label. It has one row per step, hub and component (sites added, removed, extended, first year
  changed), with the site IDs.

**Text and colours:**
- Axis text is 18 pt; all other text is 16 pt, or 18 pt for C's panel titles.
- Hub colours are the same as in `fig_shuttle_growth`: AmeriFlux `#0072B2`, ICOS `#E69F00`, TERN
  `#009E73`.
- The IGBP order and colours are `PAPER_IGBP_ORDER` and `PAPER_IGBP_COLOURS`. `CLAUDE.md` itself
  has no IGBP palette, so they were read from `R/plot_constants.R`. Only those two assignments
  were parsed; nothing else in the file was run, and nothing in `R/` changed.

**Listings:**
- The 12 used by `02_growth.R`, taken from `tables/shuttle_growth.csv`: 28 Mar, 2 Apr, 14 Apr,
  28 Apr, 19 May, 20 May, 1 Jun, 24 Jun, 1 Sep, 20 Sep, 24 Nov and 30 Nov 2026.
- 12 April (no AmeriFlux rows) is omitted, so 2 April is compared directly with 14 April. On that
  step, AmeriFlux has 287 sites added, none removed and none extended.

**Definitions:**
- A site's site-years are `last_year - first_year + 1`.
- "Extended" means `last_year` increased, and nothing else.
- A **label rule** applies to A, B and C: a part of a step is named if it involves at least 10
  sites. If no part reaches 10, the step's largest part, or two, is named. Parts not named are
  listed below.

## What each variant shows

| | Variant | Shows |
|---|---|---|
| A | `cand_A_siteyears_by_hub` | Site-years over time, stacked by hub as steps with a dot at each listing. The 6 largest steps in site-years are labelled. Totals at the first and latest listing: **2,661** and **6,421**. |
| B | `cand_B_sites_by_hub` | As A, for sites. The 6 largest steps in sites are labelled, naming added and removed sites only, since only those change the count. Totals **317** and **784**. |
| C | `cand_C_siteyears_per_hub` | One panel per hub with its own y axis: site-years as steps. Each hub's 3 largest steps are labelled, without the hub name. The panel titles give the first → latest totals. |
| D | `cand_D_siteyears_by_igbp` | Site-years by IGBP class, as horizontal bars in the paper's IGBP order with each class's paper colour as a square. Three grey segments: listed 28 Mar (light), added by 28 Apr (mid) and added after 28 Apr (dark). The number gives the total at the latest listing. |
| E | `cand_E_siteyears_by_continent` | As D, by continent, ordered by total. |
| F | `cand_F_map_first_listed` | The 784 sites in the latest listing on an Equal Earth map, coloured by first listing: 28 March, by 28 April, or after 28 April. The after-April sites are drawn on top. |

The segments in D and E count each site in **one** group throughout. For D, that is its IGBP
class in the latest listing it appears in. Each segment is that group's change in site-years
between 28 Mar, 28 Apr and the latest listing. So the dark segment also includes years gained by
sites already listed, through `last_year` extensions and earlier first years. F uses one hue
(purple, light → dark), so the points stand out from the grey land; D and E use greys as the task
asked.

## Counts behind every label

Each step lists all of its parts; **bold** marks the parts that are named in a label.

| Step (vs previous listing) | Δ site-years | Δ sites | Parts: hub, change, sites (site-years) |
|---|---|---|---|
| 2 Apr (vs 28 Mar) | +153 | +17 | **ICOS added 16 (+151)**; AmeriFlux added 1, US-ARc (+2) |
| 14 Apr (vs 2 Apr) | +2,626 | +338 | **AmeriFlux added 287 (+2,212)**; **TERN added 43 (+350)**; ICOS added 8 (+53); TERN extended 7 (+11; to 2020, 2022, 2025) |
| 28 Apr | +300 | +44 | **ICOS added 44 (+300)** |
| 19 May | +12 | +2 | ICOS added 2: SE-St1, DE-Hdn (+12) — not labelled |
| 20 May | 0 | 0 | — |
| 1 Jun | +381 | +41 | **AmeriFlux added 35 (+343)**; ICOS added 6 (+38) |
| 24 Jun | +31 | +8 | ICOS added 8 (+31), labelled in B only ("+8 ICOS sites") |
| 1 Sep | +140 | +14 | **ICOS extended 42 to 2025 (+43)** (A, C); ICOS added 8 (+46); AmeriFlux added 6 (+33); ICOS earlier first year 2, DE-RuW and DE-Hzd (+19); ICOS later first year 1, FI-Let (−1). **B** names "+8 ICOS sites / +6 AmeriFlux sites" (no added part reaches 10). **C (AmeriFlux)** names "+6 sites". |
| 20 Sep | +29 | 0 | ICOS extended 16 to 2025 (+16); ICOS earlier first year 1, GF-Guy (+13) — not labelled (7th largest step) |
| 24 Nov | +88 | +3 | **ICOS extended 56 to 2025 (26) or 2026 (30) (+68)** (A); ICOS added 4 (+22); ICOS earlier first year 2, SE-Deg and DE-Kli (+19); ICOS later first year 1, DE-RuW (−8); TERN removed 1, AU-GWW (−13). **C (TERN)** names "−1 site removed". |
| 30 Nov | 0 | 0 | — |

**Labels in each variant:**
- **A (6 largest steps by site-years):** 14 Apr, 1 Jun, 28 Apr, 2 Apr, 1 Sep, 24 Nov.
- **B (6 largest by sites):** 14 Apr, 28 Apr, 1 Jun, 2 Apr, 1 Sep, 24 Jun.
- **C (each hub's 3 largest by site-years):**
  - AmeriFlux: 14 Apr (+287), 1 Jun (+35), 1 Sep (+6).
  - ICOS: 2 Apr (+16), 28 Apr (+44), 1 Sep (42 extended to 2025).
  - TERN: 14 Apr (+43), 24 Nov (−1 removed). TERN has only these two steps.

**Totals:**
- A: 2,661 → 6,421 site-years. B: 317 → 784 sites.
- C, site-years by hub: AmeriFlux 368 → 2,958; ICOS 2,217 → 3,039; TERN 76 → 424.

## D and E segment values (site-years)

| IGBP | 28 Mar | by 28 Apr | after 28 Apr | Total (30 Nov) |
|---|---|---|---|---|
| ENF | 625 | 490 | 123 | 1,238 |
| EBF | 226 | 171 | +33 gained, −13 removed (net +20) | 417 |
| DNF | 98 | 5 | 1 | 104 |
| DBF | 320 | 364 | 102 | 786 |
| MF | 165 | 39 | 30 | 234 |
| CSH | 16 | 50 | 3 | 69 |
| OSH | 119 | 217 | 19 | 355 |
| WSA | 32 | 164 | 0 | 196 |
| SAV | 61 | 53 | 8 | 122 |
| GRA | 460 | 452 | 169 | 1,081 |
| WET | 252 | 476 | 99 | 827 |
| CRO | 268 | 511 | 83 | 862 |
| CVM | 10 | 43 | 0 | 53 |
| BSV | 1 | 32 | 24 | 57 |
| SNO | 8 | 12 | 0 | 20 |
| **Sum** | **2,661** | **3,079** | **681** | **6,421** |

| Continent | 28 Mar | by 28 Apr | after 28 Apr | Total |
|---|---|---|---|---|
| North America | 360 | 2,142 | 375 | 2,877 |
| Europe | 1,423 | 285 | 277 | 1,985 |
| Asia | 667 | 196 | 21 | 884 |
| Oceania | 80 | 361 | −13 (0 gained, −13 removed) | 428 |
| South America | 42 | 79 | 20 | 141 |
| Africa | 89 | 16 | 1 | 106 |
| **Sum** | **2,661** | **3,079** | **681** | **6,421** |

## Negative segments

- **AU-GWW** (TERN, EBF, Oceania) was listed from 14 April (13 site-years) and is absent from the
  24 and 30 November listings. Its −13 falls in the after-April period.
  - **E, Oceania:** the after-April segment nets **−13**, since there are no Oceania gains after
    April.
  - **D, EBF:** the segment nets +20 (+33 gained, −13 removed).
  - **How it is drawn:** in both bars, the dark segment shows only the gains. The removed 13
    site-years are a dashed white box at the bar's end, so the bar minus the box equals the
    latest total. The number reads "(1 site removed, −13)". At this scale, the box is about 0.03 in
    wide.
- **Per-site first-year shifts (A–C components):** FI-Let (−1, 1 Sep) and DE-RuW (−8, 24 Nov) have
  later first years. Both are small and not labelled. DE-RuW also had an earlier first year on
  1 Sep.
- **No other negative contributions.** The script stops if any per-site contribution before
  28 April is negative, or if a negative after-April contribution has any cause other than
  removal.

## Countries and continents (E)

- **Method:** continent from the `site_id` country prefix, via `countrycode` UN regions. In the
  Americas, the UN "South America" group goes to South America and the rest (Northern America,
  Central America, Caribbean) to North America.
- **By hand:** `UK` → GB (United Kingdom, Europe). "UK" is not an ISO 3166-1 alpha-2 code. No other
  prefix was assigned by hand.
- **Outcomes worth checking**, from the UN regions, not by hand:
  - RU (Russia) → Europe; SJ (Svalbard & Jan Mayen) → Europe.
  - GL (Greenland), PR (Puerto Rico), CR, PA and MX → North America.
  - GF (French Guiana) → South America; HK → Asia; VU (Vanuatu) → Oceania.
- **All 54 prefixes:**

| Continent | Prefixes |
|---|---|
| Africa | BJ, BW, CD, CG, GH, KE, ML, SD, SN, ZA, ZM |
| Asia | CN, HK, ID, IL, JP, KH, KR, MN, MY, TH |
| Europe | AT, BE, CH, CZ, DE, DK, EE, ES, FI, FR, IE, IT, NL, NO, RU, SE, SJ, UK |
| North America | CA, CR, GL, MX, PA, PR, US |
| Oceania | AU, NZ, VU |
| South America | AR, BR, CL, GF, PE |

## Checks

**Programmatic: 32 checks, all TRUE.** The script stops on any failure.

- **Inputs:**
  - Per-listing, per-hub totals recomputed from the listings equal `tables/shuttle_growth.csv`.
  - The step parts add up exactly to each hub's change in sites and site-years.
  - Added, removed and extended counts equal an independent count from `compare_listings()`
    (`00_config.R`, the history rules).
- **A and B:**
  - Dot heights and dates equal the per-listing totals in `shuttle_growth.csv`.
  - The latest total (6,421; 784) equals `shuttle_growth.csv`.
  - The texts drawn in the plot equal the label texts built from the parts.
  - The labelled steps are the 6 largest.
- **C:**
  - Each hub's labelled steps are its 3 largest.
  - The drawn labels equal the built labels.
  - The titles' first → latest values equal the table, and the latest values equal
    `shuttle_growth.csv`.
- **D and E:**
  - The light segments sum to the 28 Mar total (2,661), light + mid to the 28 Apr total (5,740),
    and all segments to the latest total (6,421).
  - Each bar's total equals its segments.
  - The drawn rectangle widths, minus any removed box, equal each group's total.
  - The drawn numbers equal the totals, and their anchors sit inside the axis.
  - D: class totals equal the latest listing's own IGBP totals.
- **F:**
  - There are 784 points, equal to the latest listing.
  - The categories are 317 + 398 + 69 = 784. 69 is the sum of after-April additions:
    2 + 35 + 6 + 8 + 6 + 8 + 4.
  - After-April points are drawn last.

**Visual:** each PNG was opened at full size (2000 × 1120 px) and the contact sheet at
2160 × 912 px. Problems found and fixed:
- **A and B:** step labels overlapped ("+35 AmeriFlux sites" with "42 ICOS sites extended"; in B,
  the 24 Jun and 1 Sep labels with "+35"), and A's "2,661" was clipped at the left. The labels were
  restacked into a staircase, B's 1 Sep label was moved to the right, and the date axis now
  starts on 20 Feb.
- **C:**
  - The end totals were clipped by the narrow panels, so they moved into the panel titles.
  - TERN's "−1 site removed" crossed the 14 April leader and sat on the dots, so it was split
    onto two lines and raised.
  - AmeriFlux's "+6 sites" was raised off its dot.
- **D:**
  - The ENF number was dropped: its anchor fell just outside the x axis, which R reported as a
    "removed row" warning. The axis was widened, and a check was added that every anchor sits
    inside it.
  - The 1,500 tick label was clipped, so tick labels now stop at 85% of the axis.

**Final renders:** no label overlaps another label, a dot, an area, an axis or a panel edge.

**Overlaps that come from the data:**
- The dots for 19 and 20 May overlap.
- The 24 and 30 November dots nearly touch.
- In F, points overlap in dense regions (central Europe, the eastern US, eastern Australia).
- In D and E, the smallest segments are slivers: DNF after April = 1, Africa after April = 1,
  BSV on 28 Mar = 1.

## Anything unexpected

- **IGBP changes between listings, 7 sites.** D uses each site's class in the latest listing it
  appears in:
  - AU-Boy WSA → EBF, AU-Cpr SAV → WSA, AU-Cum CVM → EBF, NZ-ADd CRO → GRA and NZ-ADw CRO → GRA,
    all from 14 Apr;
  - FI-Ant CRO → GRA, from 28 Apr;
  - US-Ced CSH → ENF, from 24 Nov.

  As a result, D's "28 Mar" segment differs from the 28 March listing's own class totals for six
  classes:

  | Class | D's 28 Mar segment | 28 Mar listing's own class |
  |---|---|---|
  | EBF | 226 | 207 |
  | WSA | 32 | 25 |
  | SAV | 61 | 76 |
  | CVM | 10 | 21 |
  | CRO | 268 | 276 |
  | GRA | 460 | 452 |

  The 28 March sum is the same (2,661) either way.
- **Coordinates:** 24 sites have more than one coordinate pair (latitude or longitude) across the 12 listings used. F uses the latest
  listing's coordinates.
- **DE-RuW:** its first year changed twice, earlier on 1 Sep and later on 24 Nov.
- **ICOS hub additions outside Europe:** the ICOS (`data_hub`) additions include sites in China,
  Russia, Japan, Hong Kong and French Guiana, such as CN-SnB, RU-Fy3, JP-Tgf, HK-MPM and GF-Guy.
  Hub and continent are separate fields here, as `CLAUDE.md` requires.
- **Natural Earth polygons:** taken from the installed `rnaturalearth`/`rnaturalearthdata`
  packages, so nothing was downloaded. No new package dependency was added; `countrycode`,
  `rnaturalearth`, `sf` and `png` were already installed.

## Confirmation

`git status` after the run: only `SHUTTLE_MONITOR/` changed, plus `SESSION_LOG.md` and the saved
prompt. Nothing in `data/snapshots/`, `.env`, `R/` or `scripts/` was modified. The two untracked
`renv/profiles/*/renv/` folders date from May 2026 and predate this session.
