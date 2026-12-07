Fig. 6 ratio panel, round v4 (exploratory). Builds on scripts/candidate_fig06_v3.R and review/figures/candidates/fig06_v3/fig06v3_ratio; leave v3 and all paper figures unchanged. Write to review/figures/candidates/fig06_v4/, each figure as .png, .pdf, .legend.txt, .meta.json, plus contact_sheet_fig06_v4.png. Same data, snapshot, QC rule (NEE_VUT_REF_QC or NEE_CUT_REF_QC >= 0.5 for the product in question), paper style, two-line axis labels (plain line, then technical line), Unicode minus. No downloads.

Changes from v3 for every version:
- Remove the grey half-normal reference curve (state "a random draw would give about 68% below 1" in the .legend.txt only).
- Linear x axis only, never log. Cut the axis at the smallest round value (e.g. 4, 5, 6, 8, 10) that leaves at most 2% of site-years beyond it on every line drawn; show the site-years beyond the cut as a count per line at the right edge (for example "> 6: 31"), and report the cut and counts.
- Keep the labelled vertical line at r = 1, and print the share of site-years below 1 for each line next to it.

First check and report: whether GPP_NT_CUT_REF, GPP_DT_CUT_REF, RECO_NT_CUT_REF, RECO_DT_CUT_REF and their _16/_84 exist in the annual FLUXMET table, with coverage. If the CUT versions are missing, make the VUT lines only and say so.

Ratios (per site-year):
- NEE: abs(NEE_VUT_REF - NEE_CUT_REF) / ((NEE_VUT_84 - NEE_VUT_16)/2), as in v3.
- GPP, VUT: abs(GPP_DT_VUT_REF - GPP_NT_VUT_REF) / u*-half-range, where the u* half-range is the mean of (GPP_NT_VUT_84 - GPP_NT_VUT_16)/2 and (GPP_DT_VUT_84 - GPP_DT_VUT_16)/2. Same for GPP CUT, RECO VUT and RECO CUT with their own variables.
- Variant denominator (version E only): the larger of the NT and DT half-ranges instead of the mean.

Versions:
A. One panel: NEE, GPP VUT, GPP CUT, RECO VUT, RECO CUT as ECDF lines; one colour per flux (NEE, GPP, RECO), VUT solid, CUT dashed.
B. Two panels side by side: left NEE alone (the VUT/CUT question); right GPP and RECO, VUT solid and CUT dashed (the partitioning question). Same x axis cut in both.
C. GPP only: GPP VUT and GPP CUT, with NEE as a thin reference line.
D. RECO only: RECO VUT and RECO CUT, with NEE as a thin reference line.
E. As A, but with the larger-of-two denominator for GPP and RECO.

Report in review/figures/candidates/fig06_v4/report_<date>.md: CUT availability; n per line; share below 1 and median ratio per line, for both denominators; the axis cut and counts beyond it per version; checks that every printed number matches its source; anything unexpected. Do not interpret beyond the numbers.

When finished, if a session named "claude-ea" is reachable through your session tools, send it "Fig. 6 v4 done: <commit hash>".

Write SESSION_LOG entries at the start, if anything goes wrong, and at the end, committing and pushing each. Save this prompt as logs/prompts/<date>_fig06_v4_ratio_versions.md. Log, commit and push per CLAUDE.md.
