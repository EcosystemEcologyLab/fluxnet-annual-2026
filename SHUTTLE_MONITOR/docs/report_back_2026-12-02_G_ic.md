# Report back: G1 and G3 by IGBP class and by country (2026-12-02)

Prompt: `logs/prompts/2026-12-02_shuttle_townhall_G_ic.md`.
Script: `SHUTTLE_MONITOR/code/06_townhall_G_ic.R`. Run from the repo root:
`Rscript SHUTTLE_MONITOR/code/06_townhall_G_ic.R`.

**What the script reuses from 05.** It evaluates the following sections of `code/05_townhall_dario.R`:
- the listings and the AU-GWW carry-forward;
- the step components and the G1/G3 labels;
- the plot geometry, the layout search and the checks.

It does not run 05's save, contact-sheet or report sections, so 05's outputs are not rewritten.

Listings only, no downloads.

## Outputs

All in `figures/townhall_candidates/`, each as `.png`, `.pdf`, `.legend.txt` and `.meta.json`:

| | File | Bands | y-axis limit |
|---|---|---|---|
| G1i | `cand_G1i_sites_added_by_igbp` | 13 IGBP classes with added sites | 160 |
| G1c | `cand_G1c_sites_added_by_country` | 7 countries + Other countries | 160 |
| G3i | `cand_G3i_siteyears_by_igbp_from_14apr` | 15 IGBP classes, as A3 | 9,100 |
| G3c | `cand_G3c_siteyears_by_country_from_14apr` | A4's 8 countries + Other countries | 9,100 |

There is also `contact_sheet_G_ic.png` (+ `.meta.json`).

**Legends.** All four legends are on the right in one column, as in A3 and A4, and list the bands top to bottom.

**Labels.** The labels are the same text as G1 (six labels) and G3 (four labels plus the bold 5,440). No labels
were merged.

**IGBP classes.**
- Each site's class is its igbp in the latest of the 12 listings that includes it.
- For AU-GWW that is 20 September.

**Countries.** The countries and colours are A4's: United States, Canada, Australia, Germany, Japan, China, Italy,
France and Other countries. Australia has no added sites, so it is not in G1c.

## Added sites (new since 14 April, at 30 November; total 113)

By IGBP class (paper order):

| Class | AmeriFlux | ICOS | Total |
|---|---|---|---|
| ENF | 9 | 7 | 16 |
| EBF | 1 | 3 | 4 |
| DNF | 0 | 1 | 1 |
| DBF | 3 | 6 | 9 |
| MF | 1 | 1 | 2 |
| CSH | 0 | 1 | 1 |
| OSH | 2 | 5 | 7 |
| WSA | 0 | 1 | 1 |
| SAV | 1 | 2 | 3 |
| GRA | 12 | 14 | 26 |
| WET | 6 | 18 | 24 |
| CRO | 5 | 10 | 15 |
| BSV | 1 | 3 | 4 |

No sites were added in CVM or SNO, so G1i does not show those classes.

By country group (G1c): Other countries 40, United States 31, China 15, Italy 9, Canada 8, Germany 7, Japan 2,
France 1, Australia 0.

Other countries by country:

| Country | Sites added | Hub |
|---|---|---|
| ES | 8 | ICOS |
| SE | 7 | ICOS |
| FI | 3 | ICOS |
| IE | 3 | ICOS |
| CH | 2 | ICOS |
| DK | 2 | ICOS |
| PA | 2 | ICOS |
| SJ | 2 | ICOS |
| AT | 1 | ICOS |
| BR | 1 | AmeriFlux |
| CG | 1 | ICOS |
| CZ | 1 | ICOS |
| HK | 1 | ICOS |
| KE | 1 | ICOS |
| NO | 1 | ICOS |
| PR | 1 | AmeriFlux |
| RU | 1 | ICOS |
| SD | 1 | ICOS |
| ZM | 1 | ICOS |

## Checks

All 90 programmatic checks pass. That count includes the 05 checks that run in the reused sections.

New checks in this script:
- Every site has exactly one class from the paper's IGBP list. AU-GWW's class comes from its 20 September listing.
- The 8 countries and their site-year counts match the text of A4's legend.
- **Totals (requested).** At every listing, the stacked totals of G1i and G1c equal G1, and those of G3i and G3c
  equal G3.
- Every group shown in the G1i and G1c legends has at least one added site.
- The label texts are identical to G1's and G3's.
- The label counts match a direct comparison of the listings, and the G1i and G1c label counts sum to 113.
- Every labelled step is covered exactly once, and no labels were merged.

Checks reused from 05, for each figure:
- The top of the stack equals the total at every listing, and each band equals its group's value.
- The dots, labels and latest total are drawn.
- Label boxes clear the stacked area, each other, the dots and the latest total, and lie inside the panel.
- Leaders go up from their dots, clear of the area, the other boxes and the latest total.

Each PNG and the contact sheet were opened at full size. No overlaps were seen.

`git status`: the only new files are the script, the 4 × 4 figure files, the contact sheet with its
`.meta.json`, and this report, plus `SESSION_LOG.md` and the saved prompt. No tracked file changed.

## Anything unexpected

- **Australia in G3c.** Australia's band in G3c is 393 site-years at every listing from 14 April. That
  includes AU-GWW's 13 carried-forward site-years. A4 lists Australia at 380 at the latest listing because
  it has no carry-forward. A4's country selection, made without the carry-forward, is reused unchanged.
- **Narrower panels and higher y-axis limits.**
  - The right-hand legends make the panels narrower than in G1 and G3. G1c and G3c are narrowest
    (6.8–7.0 in), because of the long "Other countries" legend entry.
  - The y-axis limits are higher than in G1 and G3: 160 against 150, and 9,100 against 8,700.
  - In G3i and G3c, the "56 ICOS sites extended to 2025 or 2026" label sits at the top of the panel.
- **Untracked `renv` folders.** `git status` also shows untracked `renv/profiles/*/renv/` directories. They are
  dated 24 May 2026 and are not from this run.
