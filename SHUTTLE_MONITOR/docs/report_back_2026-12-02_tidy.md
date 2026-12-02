# Report back: SHUTTLE_MONITOR figure tidy (2026-12-02)

Prompt: `logs/prompts/2026-12-02_shuttle_monitor_tidy.md`.

This was a tidy of files only:
- No analysis was rerun, and no existing figure file was changed or deleted.
- Every move was made with `git mv`, and file names are unchanged.

## What changed

- **Kept.** The eight AGU townhall figures, each with its 4 companions (32 files), moved from
  `figures/townhall_candidates/` to `figures/agu26_townhall/`.
- **New contact sheet.** `figures/agu26_townhall/contact_sheet_agu26_townhall.png` (+ `.meta.json`) is
  made by a new script, `code/07_agu26_contact_sheet.R`. It tiles the eight existing PNGs, read as
  images; nothing is re-rendered.
- **Archived.** All 48 other figure files moved to `figures/archive/2026-12-02/`:
  - `fig_shuttle_growth` (4 files);
  - candidates A–F and A2–A4 (40 files);
  - the 4 older contact sheets (8 files).
- **Removed folder.** The empty `figures/townhall_candidates/` folder was removed.
- **`code/05_townhall_dario.R`.** `OUT` is now `figures/agu26_townhall`, and the header comment is updated.
- **`code/06_townhall_G_ic.R`.**
  - It takes `OUT` from 05, so it now writes to `figures/agu26_townhall/`.
  - Its check against A4's legend now reads `figures/archive/2026-12-02/cand_A4_siteyears_by_country.legend.txt`.
    That file moved, so without this change a rerun would stop.
  - The header comment is updated.
- **`code/02_growth.R`, `03_townhall_candidates.R`, `04_townhall_A_versions.R`.**
  - Each has a note at the top saying its figures are archived in `figures/archive/2026-12-02/`.
  - Their output paths are unchanged, so a rerun writes new copies to `figures/` (02) or
    `figures/townhall_candidates/` (03, 04).
- **`README.md`.**
  - There is a new "Figures" section: one line per kept figure, which script makes it, and the archive.
  - In the Files table, the two figure rows are updated, and there are rows for 05, 06, 07 and
    `figures/agu26_townhall/`.
- **Unchanged.** The tables and the earlier `report_back` files are unchanged.
- **Scripts run.** Only the new contact-sheet script was run; 05 and 06 were not. All five edited
  scripts still parse.

## Checks

- **Byte-identical moves.** A SHA-256 of every file under `figures/` was taken before the moves and again
  after. All 80 files are byte-identical, including the eight kept PNGs:

  | PNG | Result |
  |---|---|
  | `cand_G1_sites_added_by_hub` | identical |
  | `cand_G2_siteyears_added_by_hub` | identical |
  | `cand_G3_siteyears_by_hub_from_14apr` | identical |
  | `cand_G4_sites_by_hub_from_14apr` | identical |
  | `cand_G1i_sites_added_by_igbp` | identical |
  | `cand_G1c_sites_added_by_country` | identical |
  | `cand_G3i_siteyears_by_igbp_from_14apr` | identical |
  | `cand_G3c_siteyears_by_country_from_14apr` | identical |

- **Nothing left behind.** No file remains directly in `figures/`, and `figures/townhall_candidates/` no
  longer exists.
- **File counts.** `agu26_townhall/` has 34 files: 32 moved plus the new contact sheet and its meta.
  `archive/2026-12-02/` has 48.
- **Contact sheet.** It was opened at full size and shows all eight figures.
- **`git status`.** Only `SHUTTLE_MONITOR/` changed, plus `SESSION_LOG.md` and the saved prompt:
  - 80 renames;
  - 6 modified files (5 scripts and the README);
  - 3 new files (07, the contact sheet and its meta) plus this report.

## Anything unexpected

- **First move attempt.** It used a zsh loop over a space-separated list, and zsh did not split the list.
  The loop failed before any file moved, and `git status` confirmed nothing had changed. It was rerun
  under bash.
- **Old paths inside moved metadata.** The moved `.meta.json` files, and the older contact-sheet metas
  (which list their input PNGs), still give the paths the files had when they were made. They were left
  unchanged, so the moves stay byte-identical. The README notes this.
- **What reruns of 05 and 06 would add.** A rerun of 05 would also write `contact_sheet_G.png`, and a rerun
  of 06 `contact_sheet_G_ic.png`, into `figures/agu26_townhall/`. The archived copies of those two sheets
  are in `figures/archive/2026-12-02/`.

## Every file moved (from → to)

| From | To |
|---|---|
| `SHUTTLE_MONITOR/figures/townhall_candidates/cand_G1_sites_added_by_hub.legend.txt` | `SHUTTLE_MONITOR/figures/agu26_townhall/cand_G1_sites_added_by_hub.legend.txt` |
| `SHUTTLE_MONITOR/figures/townhall_candidates/cand_G1_sites_added_by_hub.meta.json` | `SHUTTLE_MONITOR/figures/agu26_townhall/cand_G1_sites_added_by_hub.meta.json` |
| `SHUTTLE_MONITOR/figures/townhall_candidates/cand_G1_sites_added_by_hub.pdf` | `SHUTTLE_MONITOR/figures/agu26_townhall/cand_G1_sites_added_by_hub.pdf` |
| `SHUTTLE_MONITOR/figures/townhall_candidates/cand_G1_sites_added_by_hub.png` | `SHUTTLE_MONITOR/figures/agu26_townhall/cand_G1_sites_added_by_hub.png` |
| `SHUTTLE_MONITOR/figures/townhall_candidates/cand_G2_siteyears_added_by_hub.legend.txt` | `SHUTTLE_MONITOR/figures/agu26_townhall/cand_G2_siteyears_added_by_hub.legend.txt` |
| `SHUTTLE_MONITOR/figures/townhall_candidates/cand_G2_siteyears_added_by_hub.meta.json` | `SHUTTLE_MONITOR/figures/agu26_townhall/cand_G2_siteyears_added_by_hub.meta.json` |
| `SHUTTLE_MONITOR/figures/townhall_candidates/cand_G2_siteyears_added_by_hub.pdf` | `SHUTTLE_MONITOR/figures/agu26_townhall/cand_G2_siteyears_added_by_hub.pdf` |
| `SHUTTLE_MONITOR/figures/townhall_candidates/cand_G2_siteyears_added_by_hub.png` | `SHUTTLE_MONITOR/figures/agu26_townhall/cand_G2_siteyears_added_by_hub.png` |
| `SHUTTLE_MONITOR/figures/townhall_candidates/cand_G3_siteyears_by_hub_from_14apr.legend.txt` | `SHUTTLE_MONITOR/figures/agu26_townhall/cand_G3_siteyears_by_hub_from_14apr.legend.txt` |
| `SHUTTLE_MONITOR/figures/townhall_candidates/cand_G3_siteyears_by_hub_from_14apr.meta.json` | `SHUTTLE_MONITOR/figures/agu26_townhall/cand_G3_siteyears_by_hub_from_14apr.meta.json` |
| `SHUTTLE_MONITOR/figures/townhall_candidates/cand_G3_siteyears_by_hub_from_14apr.pdf` | `SHUTTLE_MONITOR/figures/agu26_townhall/cand_G3_siteyears_by_hub_from_14apr.pdf` |
| `SHUTTLE_MONITOR/figures/townhall_candidates/cand_G3_siteyears_by_hub_from_14apr.png` | `SHUTTLE_MONITOR/figures/agu26_townhall/cand_G3_siteyears_by_hub_from_14apr.png` |
| `SHUTTLE_MONITOR/figures/townhall_candidates/cand_G4_sites_by_hub_from_14apr.legend.txt` | `SHUTTLE_MONITOR/figures/agu26_townhall/cand_G4_sites_by_hub_from_14apr.legend.txt` |
| `SHUTTLE_MONITOR/figures/townhall_candidates/cand_G4_sites_by_hub_from_14apr.meta.json` | `SHUTTLE_MONITOR/figures/agu26_townhall/cand_G4_sites_by_hub_from_14apr.meta.json` |
| `SHUTTLE_MONITOR/figures/townhall_candidates/cand_G4_sites_by_hub_from_14apr.pdf` | `SHUTTLE_MONITOR/figures/agu26_townhall/cand_G4_sites_by_hub_from_14apr.pdf` |
| `SHUTTLE_MONITOR/figures/townhall_candidates/cand_G4_sites_by_hub_from_14apr.png` | `SHUTTLE_MONITOR/figures/agu26_townhall/cand_G4_sites_by_hub_from_14apr.png` |
| `SHUTTLE_MONITOR/figures/townhall_candidates/cand_G1i_sites_added_by_igbp.legend.txt` | `SHUTTLE_MONITOR/figures/agu26_townhall/cand_G1i_sites_added_by_igbp.legend.txt` |
| `SHUTTLE_MONITOR/figures/townhall_candidates/cand_G1i_sites_added_by_igbp.meta.json` | `SHUTTLE_MONITOR/figures/agu26_townhall/cand_G1i_sites_added_by_igbp.meta.json` |
| `SHUTTLE_MONITOR/figures/townhall_candidates/cand_G1i_sites_added_by_igbp.pdf` | `SHUTTLE_MONITOR/figures/agu26_townhall/cand_G1i_sites_added_by_igbp.pdf` |
| `SHUTTLE_MONITOR/figures/townhall_candidates/cand_G1i_sites_added_by_igbp.png` | `SHUTTLE_MONITOR/figures/agu26_townhall/cand_G1i_sites_added_by_igbp.png` |
| `SHUTTLE_MONITOR/figures/townhall_candidates/cand_G1c_sites_added_by_country.legend.txt` | `SHUTTLE_MONITOR/figures/agu26_townhall/cand_G1c_sites_added_by_country.legend.txt` |
| `SHUTTLE_MONITOR/figures/townhall_candidates/cand_G1c_sites_added_by_country.meta.json` | `SHUTTLE_MONITOR/figures/agu26_townhall/cand_G1c_sites_added_by_country.meta.json` |
| `SHUTTLE_MONITOR/figures/townhall_candidates/cand_G1c_sites_added_by_country.pdf` | `SHUTTLE_MONITOR/figures/agu26_townhall/cand_G1c_sites_added_by_country.pdf` |
| `SHUTTLE_MONITOR/figures/townhall_candidates/cand_G1c_sites_added_by_country.png` | `SHUTTLE_MONITOR/figures/agu26_townhall/cand_G1c_sites_added_by_country.png` |
| `SHUTTLE_MONITOR/figures/townhall_candidates/cand_G3i_siteyears_by_igbp_from_14apr.legend.txt` | `SHUTTLE_MONITOR/figures/agu26_townhall/cand_G3i_siteyears_by_igbp_from_14apr.legend.txt` |
| `SHUTTLE_MONITOR/figures/townhall_candidates/cand_G3i_siteyears_by_igbp_from_14apr.meta.json` | `SHUTTLE_MONITOR/figures/agu26_townhall/cand_G3i_siteyears_by_igbp_from_14apr.meta.json` |
| `SHUTTLE_MONITOR/figures/townhall_candidates/cand_G3i_siteyears_by_igbp_from_14apr.pdf` | `SHUTTLE_MONITOR/figures/agu26_townhall/cand_G3i_siteyears_by_igbp_from_14apr.pdf` |
| `SHUTTLE_MONITOR/figures/townhall_candidates/cand_G3i_siteyears_by_igbp_from_14apr.png` | `SHUTTLE_MONITOR/figures/agu26_townhall/cand_G3i_siteyears_by_igbp_from_14apr.png` |
| `SHUTTLE_MONITOR/figures/townhall_candidates/cand_G3c_siteyears_by_country_from_14apr.legend.txt` | `SHUTTLE_MONITOR/figures/agu26_townhall/cand_G3c_siteyears_by_country_from_14apr.legend.txt` |
| `SHUTTLE_MONITOR/figures/townhall_candidates/cand_G3c_siteyears_by_country_from_14apr.meta.json` | `SHUTTLE_MONITOR/figures/agu26_townhall/cand_G3c_siteyears_by_country_from_14apr.meta.json` |
| `SHUTTLE_MONITOR/figures/townhall_candidates/cand_G3c_siteyears_by_country_from_14apr.pdf` | `SHUTTLE_MONITOR/figures/agu26_townhall/cand_G3c_siteyears_by_country_from_14apr.pdf` |
| `SHUTTLE_MONITOR/figures/townhall_candidates/cand_G3c_siteyears_by_country_from_14apr.png` | `SHUTTLE_MONITOR/figures/agu26_townhall/cand_G3c_siteyears_by_country_from_14apr.png` |
| `SHUTTLE_MONITOR/figures/fig_shuttle_growth.legend.txt` | `SHUTTLE_MONITOR/figures/archive/2026-12-02/fig_shuttle_growth.legend.txt` |
| `SHUTTLE_MONITOR/figures/fig_shuttle_growth.meta.json` | `SHUTTLE_MONITOR/figures/archive/2026-12-02/fig_shuttle_growth.meta.json` |
| `SHUTTLE_MONITOR/figures/fig_shuttle_growth.pdf` | `SHUTTLE_MONITOR/figures/archive/2026-12-02/fig_shuttle_growth.pdf` |
| `SHUTTLE_MONITOR/figures/fig_shuttle_growth.png` | `SHUTTLE_MONITOR/figures/archive/2026-12-02/fig_shuttle_growth.png` |
| `SHUTTLE_MONITOR/figures/townhall_candidates/cand_A2_siteyears_by_hub.legend.txt` | `SHUTTLE_MONITOR/figures/archive/2026-12-02/cand_A2_siteyears_by_hub.legend.txt` |
| `SHUTTLE_MONITOR/figures/townhall_candidates/cand_A2_siteyears_by_hub.meta.json` | `SHUTTLE_MONITOR/figures/archive/2026-12-02/cand_A2_siteyears_by_hub.meta.json` |
| `SHUTTLE_MONITOR/figures/townhall_candidates/cand_A2_siteyears_by_hub.pdf` | `SHUTTLE_MONITOR/figures/archive/2026-12-02/cand_A2_siteyears_by_hub.pdf` |
| `SHUTTLE_MONITOR/figures/townhall_candidates/cand_A2_siteyears_by_hub.png` | `SHUTTLE_MONITOR/figures/archive/2026-12-02/cand_A2_siteyears_by_hub.png` |
| `SHUTTLE_MONITOR/figures/townhall_candidates/cand_A3_siteyears_by_igbp.legend.txt` | `SHUTTLE_MONITOR/figures/archive/2026-12-02/cand_A3_siteyears_by_igbp.legend.txt` |
| `SHUTTLE_MONITOR/figures/townhall_candidates/cand_A3_siteyears_by_igbp.meta.json` | `SHUTTLE_MONITOR/figures/archive/2026-12-02/cand_A3_siteyears_by_igbp.meta.json` |
| `SHUTTLE_MONITOR/figures/townhall_candidates/cand_A3_siteyears_by_igbp.pdf` | `SHUTTLE_MONITOR/figures/archive/2026-12-02/cand_A3_siteyears_by_igbp.pdf` |
| `SHUTTLE_MONITOR/figures/townhall_candidates/cand_A3_siteyears_by_igbp.png` | `SHUTTLE_MONITOR/figures/archive/2026-12-02/cand_A3_siteyears_by_igbp.png` |
| `SHUTTLE_MONITOR/figures/townhall_candidates/cand_A4_siteyears_by_country.legend.txt` | `SHUTTLE_MONITOR/figures/archive/2026-12-02/cand_A4_siteyears_by_country.legend.txt` |
| `SHUTTLE_MONITOR/figures/townhall_candidates/cand_A4_siteyears_by_country.meta.json` | `SHUTTLE_MONITOR/figures/archive/2026-12-02/cand_A4_siteyears_by_country.meta.json` |
| `SHUTTLE_MONITOR/figures/townhall_candidates/cand_A4_siteyears_by_country.pdf` | `SHUTTLE_MONITOR/figures/archive/2026-12-02/cand_A4_siteyears_by_country.pdf` |
| `SHUTTLE_MONITOR/figures/townhall_candidates/cand_A4_siteyears_by_country.png` | `SHUTTLE_MONITOR/figures/archive/2026-12-02/cand_A4_siteyears_by_country.png` |
| `SHUTTLE_MONITOR/figures/townhall_candidates/cand_A_siteyears_by_hub.legend.txt` | `SHUTTLE_MONITOR/figures/archive/2026-12-02/cand_A_siteyears_by_hub.legend.txt` |
| `SHUTTLE_MONITOR/figures/townhall_candidates/cand_A_siteyears_by_hub.meta.json` | `SHUTTLE_MONITOR/figures/archive/2026-12-02/cand_A_siteyears_by_hub.meta.json` |
| `SHUTTLE_MONITOR/figures/townhall_candidates/cand_A_siteyears_by_hub.pdf` | `SHUTTLE_MONITOR/figures/archive/2026-12-02/cand_A_siteyears_by_hub.pdf` |
| `SHUTTLE_MONITOR/figures/townhall_candidates/cand_A_siteyears_by_hub.png` | `SHUTTLE_MONITOR/figures/archive/2026-12-02/cand_A_siteyears_by_hub.png` |
| `SHUTTLE_MONITOR/figures/townhall_candidates/cand_B_sites_by_hub.legend.txt` | `SHUTTLE_MONITOR/figures/archive/2026-12-02/cand_B_sites_by_hub.legend.txt` |
| `SHUTTLE_MONITOR/figures/townhall_candidates/cand_B_sites_by_hub.meta.json` | `SHUTTLE_MONITOR/figures/archive/2026-12-02/cand_B_sites_by_hub.meta.json` |
| `SHUTTLE_MONITOR/figures/townhall_candidates/cand_B_sites_by_hub.pdf` | `SHUTTLE_MONITOR/figures/archive/2026-12-02/cand_B_sites_by_hub.pdf` |
| `SHUTTLE_MONITOR/figures/townhall_candidates/cand_B_sites_by_hub.png` | `SHUTTLE_MONITOR/figures/archive/2026-12-02/cand_B_sites_by_hub.png` |
| `SHUTTLE_MONITOR/figures/townhall_candidates/cand_C_siteyears_per_hub.legend.txt` | `SHUTTLE_MONITOR/figures/archive/2026-12-02/cand_C_siteyears_per_hub.legend.txt` |
| `SHUTTLE_MONITOR/figures/townhall_candidates/cand_C_siteyears_per_hub.meta.json` | `SHUTTLE_MONITOR/figures/archive/2026-12-02/cand_C_siteyears_per_hub.meta.json` |
| `SHUTTLE_MONITOR/figures/townhall_candidates/cand_C_siteyears_per_hub.pdf` | `SHUTTLE_MONITOR/figures/archive/2026-12-02/cand_C_siteyears_per_hub.pdf` |
| `SHUTTLE_MONITOR/figures/townhall_candidates/cand_C_siteyears_per_hub.png` | `SHUTTLE_MONITOR/figures/archive/2026-12-02/cand_C_siteyears_per_hub.png` |
| `SHUTTLE_MONITOR/figures/townhall_candidates/cand_D_siteyears_by_igbp.legend.txt` | `SHUTTLE_MONITOR/figures/archive/2026-12-02/cand_D_siteyears_by_igbp.legend.txt` |
| `SHUTTLE_MONITOR/figures/townhall_candidates/cand_D_siteyears_by_igbp.meta.json` | `SHUTTLE_MONITOR/figures/archive/2026-12-02/cand_D_siteyears_by_igbp.meta.json` |
| `SHUTTLE_MONITOR/figures/townhall_candidates/cand_D_siteyears_by_igbp.pdf` | `SHUTTLE_MONITOR/figures/archive/2026-12-02/cand_D_siteyears_by_igbp.pdf` |
| `SHUTTLE_MONITOR/figures/townhall_candidates/cand_D_siteyears_by_igbp.png` | `SHUTTLE_MONITOR/figures/archive/2026-12-02/cand_D_siteyears_by_igbp.png` |
| `SHUTTLE_MONITOR/figures/townhall_candidates/cand_E_siteyears_by_continent.legend.txt` | `SHUTTLE_MONITOR/figures/archive/2026-12-02/cand_E_siteyears_by_continent.legend.txt` |
| `SHUTTLE_MONITOR/figures/townhall_candidates/cand_E_siteyears_by_continent.meta.json` | `SHUTTLE_MONITOR/figures/archive/2026-12-02/cand_E_siteyears_by_continent.meta.json` |
| `SHUTTLE_MONITOR/figures/townhall_candidates/cand_E_siteyears_by_continent.pdf` | `SHUTTLE_MONITOR/figures/archive/2026-12-02/cand_E_siteyears_by_continent.pdf` |
| `SHUTTLE_MONITOR/figures/townhall_candidates/cand_E_siteyears_by_continent.png` | `SHUTTLE_MONITOR/figures/archive/2026-12-02/cand_E_siteyears_by_continent.png` |
| `SHUTTLE_MONITOR/figures/townhall_candidates/cand_F_map_first_listed.legend.txt` | `SHUTTLE_MONITOR/figures/archive/2026-12-02/cand_F_map_first_listed.legend.txt` |
| `SHUTTLE_MONITOR/figures/townhall_candidates/cand_F_map_first_listed.meta.json` | `SHUTTLE_MONITOR/figures/archive/2026-12-02/cand_F_map_first_listed.meta.json` |
| `SHUTTLE_MONITOR/figures/townhall_candidates/cand_F_map_first_listed.pdf` | `SHUTTLE_MONITOR/figures/archive/2026-12-02/cand_F_map_first_listed.pdf` |
| `SHUTTLE_MONITOR/figures/townhall_candidates/cand_F_map_first_listed.png` | `SHUTTLE_MONITOR/figures/archive/2026-12-02/cand_F_map_first_listed.png` |
| `SHUTTLE_MONITOR/figures/townhall_candidates/contact_sheet.meta.json` | `SHUTTLE_MONITOR/figures/archive/2026-12-02/contact_sheet.meta.json` |
| `SHUTTLE_MONITOR/figures/townhall_candidates/contact_sheet.png` | `SHUTTLE_MONITOR/figures/archive/2026-12-02/contact_sheet.png` |
| `SHUTTLE_MONITOR/figures/townhall_candidates/contact_sheet_A_versions.meta.json` | `SHUTTLE_MONITOR/figures/archive/2026-12-02/contact_sheet_A_versions.meta.json` |
| `SHUTTLE_MONITOR/figures/townhall_candidates/contact_sheet_A_versions.png` | `SHUTTLE_MONITOR/figures/archive/2026-12-02/contact_sheet_A_versions.png` |
| `SHUTTLE_MONITOR/figures/townhall_candidates/contact_sheet_G.meta.json` | `SHUTTLE_MONITOR/figures/archive/2026-12-02/contact_sheet_G.meta.json` |
| `SHUTTLE_MONITOR/figures/townhall_candidates/contact_sheet_G.png` | `SHUTTLE_MONITOR/figures/archive/2026-12-02/contact_sheet_G.png` |
| `SHUTTLE_MONITOR/figures/townhall_candidates/contact_sheet_G_ic.meta.json` | `SHUTTLE_MONITOR/figures/archive/2026-12-02/contact_sheet_G_ic.meta.json` |
| `SHUTTLE_MONITOR/figures/townhall_candidates/contact_sheet_G_ic.png` | `SHUTTLE_MONITOR/figures/archive/2026-12-02/contact_sheet_G_ic.png` |
