SHUTTLE_MONITOR: tidy the figures. Keep the AGU townhall set together and archive everything else. File moves and path updates only: no new analysis, no figure changes, no deletions. Do not touch data/snapshots/, .env, the snapshot settings or any paper script or output; confirm with git status that only SHUTTLE_MONITOR/ changed (plus SESSION_LOG and the saved prompt).

1. Keep: move these figures, each with all its companions (.png, .pdf, .legend.txt, .meta.json), from figures/townhall_candidates/ into a new folder figures/agu26_townhall/ with git mv:
   cand_G1_sites_added_by_hub, cand_G2_siteyears_added_by_hub, cand_G3_siteyears_by_hub_from_14apr, cand_G4_sites_by_hub_from_14apr, cand_G1i_sites_added_by_igbp, cand_G1c_sites_added_by_country, cand_G3i_siteyears_by_igbp_from_14apr, cand_G3c_siteyears_by_country_from_14apr.
   Also make a new contact sheet of these eight, figures/agu26_townhall/contact_sheet_agu26_townhall.png (+ .meta.json), built from the existing PNGs without re-rendering them.

2. Archive: move every other figure file under SHUTTLE_MONITOR/figures/ (including fig_shuttle_growth, candidates A to F, A2 to A4, and all older contact sheets) into figures/archive/2026-12-02/ with git mv, keeping each figure's companions together and keeping file names unchanged.

3. Code: update the output paths in code/05_townhall_dario.R and code/06_townhall_G_ic.R so that a rerun writes to figures/agu26_townhall/. Leave the other scripts as they are, but add a comment at the top of each saying its figures are archived in figures/archive/2026-12-02/. Do not rerun anything. Leave the tables and earlier report_back files unchanged.

4. README: add a short "Figures" section: figures/agu26_townhall/ holds the eight AGU townhall figures (one line on each), figures/archive/2026-12-02/ holds earlier versions, and which script makes which kept figure.

Check: list every file moved (from and to), confirm that no figure file is left directly in figures/ or figures/townhall_candidates/ (remove the empty townhall_candidates/ folder), and confirm the eight kept PNGs are byte-identical to before the move. Report briefly in SHUTTLE_MONITOR/docs/report_back_<date>_tidy.md.

Write SESSION_LOG entries at the start, if anything goes wrong, and at the end, committing and pushing each. Save this prompt as logs/prompts/<date>_shuttle_monitor_tidy.md. Log, commit and push per CLAUDE.md.
