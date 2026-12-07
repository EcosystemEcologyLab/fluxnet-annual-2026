---
title: "ERA5 precipitation in FLUXNET products: sites to check"
---

**Values come from the FLUXNET Shuttle snapshot of 20 September 2026 (781 sites) and were not refreshed against later pulls.**

For each site, the 1991-2020 mean annual precipitation (MAP) from the P_ERA variable in its FLUXNET product was compared with WorldClim 2.1 (BIO12) at the tower and with the PI-reported MAP in BADM. Sites are listed where ERA5 MAP is more than 3x or less than one third of every available reference, or where the precipitation ERA_SLOPE in the BIF downscaling metadata is -9999. Four sites with implausible ERA5 meteorology are also listed: 207 sites in all, all flagged to check.

**A. Check the ERA5 precipitation processing (180 sites).** At the 171 sites with no tower precipitation (precipitation ERA_SLOPE = -9999), P_ERA should be ERA5 extracted and distributed to half-hourly without adjustment, yet it runs a median 3.9x WorldClim. Please check the chain from ERA5 hourly accumulations to the half-hourly product (units, accumulation period, splitting hours into half-hours), and whether ERA5 itself overestimates at these locations. Nine further sites with no usable tower precipitation are outside the 3x / one-third range (CA-TP2, US-Hn3, CA-CF2, CA-CF1, US-Sag, CA-HPC, US-BRG, US-Me1, IT-Niv), including CA-TP2 at exactly 0 mm; please check them the same way, and their BADM MAP.

**B. Check tower precipitation and PI-reported MAP (21 sites).** At these sites ERA5 matches the tower record (ERA5 is 0.63 to 1.32 times the tower mean), but ERA5 is more than 3x or less than one third of every available reference, and the tower record departs from the references by a similar factor. 12 of the 21 are between 9 and 50 mm per year (US-CF1, US-EKP, US-CF2, US-A39, US-CF3, US-EKH, US-EKN, US-A37, US-Akn, US-CF4, US-UTB, US-Hn2). Please ask site teams to check the units, gauge and QC of the P record, and the BADM MAP.

**C. Check ERA5 meteorology in the product (4 sites).** Physically implausible monthly values, 1991-2020:

| Site | Variable | Months out of range | Values | Plausible range |
|:---|:---|---:|:---|:---|
| FR-LBr | LW_IN_ERA | 360 of 360 | 1,634 to 2,107 W m-2 | 0 to 1,000 W m-2 |
| US-Sne | LW_IN_ERA | 356 of 360 | -9,999 to 53,620 W m-2 | 0 to 1,000 W m-2 |
| CD-Ygb | VPD_ERA | 360 of 360 | 1,404 to 1,928 hPa | 0 to 100 hPa |
| DE-Zrk | VPD_ERA | 261 of 360 | 100 to 922 hPa | 0 to 100 hPa |

**D. Two individual cases.** US-HB4: tower precipitation (24,572 mm/yr, 5 years) and ERA5 (658,045 mm/yr) are both far above WorldClim (1,350 mm) and PI-reported MAP (1,429 mm), and ERA5 is about 27x the tower record, so it does not follow it. CN-GuT: the tower year (620 mm) agrees with WorldClim (568 mm), but ERA5 is 53 mm.

Site-by-site details are in `era5_precip_sites_to_check.csv` (column `action_group`); columns are defined in `columns.csv`; how values were computed is in `NOTES.pdf`.
