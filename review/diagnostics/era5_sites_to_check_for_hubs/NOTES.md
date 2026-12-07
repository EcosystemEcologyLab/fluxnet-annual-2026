---
title: "ERA5 precipitation in FLUXNET products: notes on the values"
---

Values come from the FLUXNET Shuttle snapshot of 20 September 2026 (781 sites) and were not refreshed against later pulls. FLUXNET products are processed with ONEFlux (Pastorello et al. 2020).

## How each value was computed

- **ERA5 MAP** (`era5_mean_annual_precip_1991_2020_mm`): from the product's monthly ERA5 file. Monthly P_ERA is a mean daily rate in mm per day (FLUXNET 2015b), so each month's value is multiplied by the days in that month; the monthly totals are averaged by calendar month over all available years 1991-2020, and the twelve means are summed. ERA5 is described by Hersbach et al. (2020).
- **WorldClim BIO12**: annual precipitation from WorldClim 2.1, a 1970-2000 climatology at 2.5 arc-minutes (Fick and Hijmans 2017), read from the grid cell containing the tower coordinate in the Shuttle manifest.
- **PI-reported MAP**: the BADM variable MAP as distributed with the product (BADM and its BIF file format: AmeriFlux 2026). A reported 0 is not used as a reference.
- **Tower-measured precipitation**: the mean of annual P_F in the product's annual FLUXMET file over years with P_F_QC > 0.5. These years are often few and often fall outside 1991-2020, so they are not a like-for-like comparison with ERA5 MAP.
- **Ratios**: ERA5 MAP divided by each reference. A site is listed under the ratio criterion only if ERA5 MAP is more than 3x, or less than one third, of every reference it has; with one reference, that one decides.
- **Plausibility limits (group C)**: monthly values 1991-2020 outside LW_IN and SW_IN 0 to 1,000 W m-2, VPD 0 to 100 hPa, PA 50 to 110 kPa, WS above 0 and up to 50 m s-1, or TA -90 to 60 degC. Each group C site fails for one variable.

## What the BIF metadata show for precipitation

Each site's BIF file has a downscaling group, GRP_ERA_DOWN, with ERA_SLOPE, ERA_INTERCEPT, ERA_RMSE and ERA_CORRELATION per ERA_VARIABLE. FLUXNET2015 documentation defines ERA_SLOPE as the "slope of linear regression" (FLUXNET 2015b) and -9999 as the general missing-value code (FLUXNET 2015c). For precipitation (ERA_VARIABLE = P), ERA_SLOPE is 1 at 609 sites (intercept, RMSE and correlation all -9999) and -9999 at 172 (all four -9999). No site has a fitted precipitation slope. All 172 sites with -9999 lack tower precipitation.

For FLUXNET2015, the ERA-Interim downscaling (FLUXNET 2015a) followed Vuichard and Papale (2015): other variables were corrected by a linear regression against tower measurements, but precipitation was not regressed; it was scaled by the ratio of total tower precipitation to total reanalysis precipitation over their common period. We found no documentation of how ERA5 precipitation is treated in the current products, or of what ERA_SLOPE = 1 or -9999 means for precipitation.

![](ratio_by_era_slope.png){width=72%}

*Ratio of ERA5 MAP to WorldClim BIO12 at every site with a ratio (777 of 781), by the precipitation ERA_SLOPE in the BIF, with hubs in colour; linear axis cut at 10, with the two sites beyond it named in the panel. Sites with ERA_SLOPE = 1 cluster just below 1, while sites with ERA_SLOPE = -9999 cluster near 4.*

## References

AmeriFlux (2026). BADM Data Product. AmeriFlux Management Project, Lawrence Berkeley National
Laboratory. https://ameriflux.lbl.gov/data/aboutdata/badm-data-product/ (accessed 7 December 2026).

Fick, S.E. and Hijmans, R.J. (2017). WorldClim 2: new 1-km spatial resolution climate surfaces for
global land areas. *International Journal of Climatology* 37(12), 4302–4315.
https://doi.org/10.1002/joc.5086

FLUXNET (2015a). FLUXNET2015 Dataset: Data Processing.
https://fluxnet.org/data/fluxnet2015-dataset/data-processing/ (accessed 7 December 2026).

FLUXNET (2015b). FLUXNET2015 Dataset: FULLSET Data Product (including the AUXMETEO variables and
units by resolution). https://fluxnet.org/data/fluxnet2015-dataset/fullset-data-product/
(accessed 7 December 2026).

FLUXNET (2015c). FLUXNET2015 Dataset. https://fluxnet.org/data/fluxnet2015-dataset/ (accessed
7 December 2026).

Hersbach, H., Bell, B., Berrisford, P., Hirahara, S., Horányi, A., Muñoz-Sabater, J., Nicolas, J.,
Peubey, C., Radu, R., Schepers, D., Simmons, A., Soci, C., Abdalla, S., Abellan, X., Balsamo, G.,
Bechtold, P., Biavati, G., Bidlot, J., Bonavita, M., De Chiara, G., Dahlgren, P., Dee, D.,
Diamantakis, M., Dragani, R., Flemming, J., Forbes, R., Fuentes, M., Geer, A., Haimberger, L.,
Healy, S., Hogan, R.J., Hólm, E., Janisková, M., Keeley, S., Laloyaux, P., Lopez, P., Lupu, C.,
Radnoti, G., de Rosnay, P., Rozum, I., Vamborg, F., Villaume, S. and Thépaut, J.-N. (2020). The
ERA5 global reanalysis. *Quarterly Journal of the Royal Meteorological Society* 146(730),
1999–2049. https://doi.org/10.1002/qj.3803

Pastorello, G., Trotta, C., Canfora, E., Chu, H., Christianson, D., Cheah, Y.-W., Poindexter, C.,
Chen, J., Elbashandy, A., Humphrey, M., Isaac, P., Polidori, D., Reichstein, M., Ribeca, A., van
Ingen, C., Vuichard, N., Zhang, L., Amiro, B., Ammann, C., … Papale, D. (2020). The FLUXNET2015
dataset and the ONEFlux processing pipeline for eddy covariance data. *Scientific Data* 7, 225.
https://doi.org/10.1038/s41597-020-0534-3 (289 authors; list abbreviated.)

Vuichard, N. and Papale, D. (2015). Filling the gaps in meteorological continuous data measured
at FLUXNET sites with ERA-Interim reanalysis. *Earth System Science Data* 7(2), 157–171.
https://doi.org/10.5194/essd-7-157-2015

