---
title: "ERA5 precipitation in FLUXNET products: flagged sites, for the data hubs (v3)"
date: "7 December 2026"
---

**All values in this package come from the FLUXNET Shuttle snapshot of 20 September 2026**
(manifest `fluxnet_shuttle_snapshot_20260920T102211.csv`, 781 sites). They have not been refreshed
against any later Shuttle pull, so a site's product may have changed since.

This package replaces version 2 of the same material. The flags, values and site lists are
unchanged. They are reorganised into one site list with self-explanatory column names, and every
test is explained here in plain language.

Throughout, sites are described as **flagged**, never as erroneous. A flag records where a
site's ERA5-derived precipitation falls relative to independent references. It does not say which
value is wrong, or why.

Files in this folder:

| File | Contents |
|:---|:---|
| `flagged_sites_all_hubs.csv` | The 207 flagged sites (AmeriFlux 104, ICOS 99, TERN 4), one row each |
| `koppen_panel_dropped_sites.csv` | The 31 sites dropped from the Köppen-Geiger comparison (see below) |
| `column_dictionary.csv` | Meaning, units, derivation and source of every column in the two lists |
| `fig_ratio_distribution_linear.png` | Distribution of the ERA5-to-WorldClim ratio, all sites |
| `fig_map_flagged_sites_by_tier.png` | Map of the 207 flagged sites |
| `checks.csv` | Checks run when the package was built |
| `README.md`, `README.pdf` | This document |

Every file has a companion `.meta.json` recording when and from what it was made (one, `README.meta.json`, covers both README files).

## Why this matters

The network-representativeness analysis in the FLUXNET annual paper (in preparation) asks how well
the sites in the network sample the climates and ecosystems of global land. It places each site in
a climate class and an aridity class, and compares the network's distribution across classes with
the distribution of land area.

For the "data" side of that comparison, each site's class is computed from the meteorology
distributed with its own FLUXNET product. Precipitation enters both classifications:
- the Köppen-Geiger climate class depends on monthly precipitation;
- the aridity index is annual precipitation divided by potential evapotranspiration.

A site whose ERA5 precipitation is several times too high or too low relative to independent
references would be placed in the wrong class. The analysis therefore screens every site's ERA5
precipitation before using it. The 207 sites listed here are the ones the screen set aside.

## Where each value comes from

**ERA5 mean annual precipitation, 1991–2020** (`era5_mean_annual_precip_1991_2020_mm`).
- **Source.** Each site's FLUXNET product includes ERA5 meteorology for the site: the ERA5 global
  reanalysis (Hersbach et al. 2020), downscaled to the site. The value here comes from the
  product's monthly ERA5 file, variable `P_ERA`.
- **Units.** At monthly resolution, FLUXNET precipitation is a mean daily rate in mm per day
  (FLUXNET 2015b).
- **Method, as implemented in the analysis code:**
  1. Each month's `P_ERA` is multiplied by the number of days in that month, giving a monthly
     total.
  2. For each calendar month (January to December), those totals are averaged over every year
     from 1991 to 2020 present in the file.
  3. The twelve monthly means are summed to give mean annual precipitation in mm per year.

**WorldClim BIO12** (`worldclim_bio12_annual_precip_mm`).
- **Source.** Annual precipitation from the WorldClim 2.1 climatology, variable BIO12: a gridded
  1970–2000 climatology at 2.5 arc-minutes (Fick and Hijmans 2017).
- **Method.** Read from the grid cell containing the tower coordinate given in the Shuttle
  manifest, with no buffer.

**PI-reported mean annual precipitation** (`pi_reported_mean_annual_precip_mm`).
- **Source.** The value of the BADM variable `MAP` that the site team reported, as distributed with
  the product.
- **Coverage.** Blank where the site has not reported one. One site, KE-Kpt, reports 0. That value
  is shown but not used as a reference, because a ratio to zero is undefined.
- **TERN.** None of TERN's 52 sites reports a value in this snapshot, so TERN sites are judged
  against WorldClim alone.

**Tower-measured precipitation** (`years_of_tower_measured_precip`, `mean_tower_measured_precip_mm`).
- **Source.** The annual FLUXMET file of the site's product.
- **Which years count.** Years whose annual precipitation quality flag `P_F_QC` exceeds 0.5. At
  annual resolution this flag is the fraction of the underlying records that are measured or
  good-quality gap-filled.
- **Value.** The mean of annual `P_F` over those years.
- **Caveat.** These are the tower's own record years. They often fall partly or wholly outside
  1991–2020, and are often few. For example, GL-ZaF's product covers 2023–2024. Tower values are
  therefore not a like-for-like comparison with the 1991–2020 ERA5 mean, and are not used by any
  test. They are given because they are informative.

**The ratios** (`ratio_era5_to_worldclim`, `ratio_era5_to_pi_reported`) are the ERA5 value divided
by each reference. A ratio of 1 is **parity**.

## What the downscaling metadata records

**What is documented.** The FLUXNET2015 documentation describes the ERA variables in FLUXNET
products as "downscaled at site level from ERA-interim reanalysis data following the method
described by Vuichard and Papale 2015" (FLUXNET 2015a). In that method (Vuichard and Papale 2015):
- **Variables other than precipitation.** The reanalysis value is corrected with a linear
  regression of the tower's measured data against the reanalysis. The correction is
  slope × reanalysis + intercept.
- **Precipitation.** It is not regressed. The paper states that the timing of reanalysis
  precipitation is not accurate enough for a regression. Instead, reanalysis precipitation is
  multiplied by the ratio of the total measured tower precipitation to the total reanalysis
  precipitation over the period they share.

The FLUXNET2015 products report the regression statistics in an auxiliary file. There, `ERA_SLOPE`
is defined as the "slope of linear regression", alongside `ERA_INTERCEPT`, `ERA_RMSE` and
`ERA_CORRELATION`, for the variables TA, PA, VPD, WS, P, SW_IN, LW_IN and LW_IN_JSB (FLUXNET 2015b).

**What the current products contain.** The current Shuttle products carry the same four statistics
in each site's BIF metadata, in the variable group `GRP_ERA_DOWN`, one row per `ERA_VARIABLE`.

**What is not documented.** We found no public documentation of:
- the `GRP_ERA_DOWN` group itself;
- the downscaling as applied to ERA5 (as opposed to ERA-Interim) in the current products.

How ERA5 precipitation is produced in the current products is therefore **unknown** to us. This
includes whether the ratio-of-totals correction is still applied, and where any such factor would
be recorded. The documentation we found defines no meaning for an `ERA_SLOPE` of exactly 1. Its
only statement about −9999 is the general one: −9999 marks a missing value in FLUXNET files,
whatever the cause (FLUXNET 2015c).

**What the metadata show for precipitation** (`ERA_VARIABLE = P`), across all 781 sites:
- **609 sites:** `ERA_SLOPE` = 1, with intercept, RMSE and correlation all −9999.
- **172 sites:** all four statistics are −9999.
- **No site** has a fitted precipitation slope, or any non-missing intercept, RMSE or correlation
  for precipitation.
- **For comparison, air temperature (`TA`):** every site has a non-missing RMSE.

**How the two groups relate to tower records** (an observed association, not a documented
mechanism):
- All 172 sites in the −9999 group have no year of tower-measured precipitation.
- 22 of the 609 sites with a slope of 1 also have none.

## The four tests

Every site is checked in the order below. Each flagged site carries exactly one flag.

**1. Implausible ERA5 input** (`invalid_input`, 4 sites).
- **What it checks.** The aridity index needs potential evapotranspiration. The analysis computes
  this from the ERA5 meteorology with the FAO-56 Penman–Monteith reference-evapotranspiration
  equation (Allen et al. 1998), which uses air temperature, incoming shortwave and longwave
  radiation, vapour-pressure deficit, air pressure and wind speed.
- **The screen.** Before computing it, each of those variables is checked against generous
  physical ranges:

  | Variable | Plausible range |
  |:---|:---|
  | TA | −90 to 60 °C |
  | SW_IN and LW_IN | 0 to 1000 W m⁻² |
  | VPD | 0 to 100 hPa |
  | PA | 50 to 110 kPa |
  | WS | above 0 and up to 50 m s⁻¹ |

  The check is applied to the twelve 1991–2020 calendar-month means of each variable. A site fails
  if any month is out of range.
- **Why it matters.** One impossible input value makes the evapotranspiration estimate, and hence
  the aridity index, meaningless. Such a site therefore has no usable ERA5 annual precipitation or
  ratios in this package.
- **The month counts.** The `invalid_input_*` columns come from re-checking every individual month
  from 1991 to 2020 (up to 360 per site), which is why the counts exceed 12. Exactly one variable
  fails at each of the four sites.
- **Worked example.** At US-Sne the ERA5 incoming longwave radiation (`LW_IN_ERA`) is outside 0 to
  1000 W m⁻² in 356 of 360 months. The offending values run from −9999 (the missing-value code
  appearing as a value) to 53,620 W m⁻².
- **The four sites:**

  | Site | Hub | Variable | Months out of range | Offending values |
  |:---|:---|:---|---:|:---|
  | US-Sne | AmeriFlux | LW_IN_ERA | 356 of 360 | −9,999 to 53,620 W m⁻² |
  | CD-Ygb | ICOS | VPD_ERA | 360 of 360 | 1,403.6 to 1,928.1 hPa |
  | DE-Zrk | ICOS | VPD_ERA | 261 of 360 | 100.2 to 921.7 hPa |
  | FR-LBr | ICOS | LW_IN_ERA | 360 of 360 | 1,633.6 to 2,106.6 W m⁻² |

**2. No fitted slope recorded** (`no_slope`, 171 sites).
- **The rule.** The site belongs to the group whose precipitation `ERA_SLOPE` is −9999. This group
  has 172 sites. The 172nd, DE-Zrk, was already flagged by test 1.
- **What it does and does not imply.** The test sets these sites aside because their precipitation
  metadata differ from the rest of the network. It makes no judgement on their ratios: the ratio
  tests below are not applied to them.
- **What the group looks like.** Their ratios to WorldClim are nevertheless high, with a median of
  3.92 against 0.93 for the 606 sites with a slope of 1 (see the first figure).
- **Worked example.** US-A10's ERA5 mean annual precipitation is 915 mm. That is 8.55 times
  WorldClim (107 mm) and 7.95 times its PI-reported value (115 mm). It is flagged because its slope
  is −9999, not because of those ratios.

**3. Above 3x every reference** (`above_3x_every_reference`, 10 sites).
- **The rule.** The site is flagged if its ERA5 mean annual precipitation is more than three times
  **every** reference available for it.
- **"Every reference available".** A site with both a PI-reported value and a WorldClim value is
  flagged only if ERA5 exceeds 3x both. If ERA5 is more than 3x one reference but within 3x of the
  other, the site is not flagged. When only one reference exists (no PI-reported value, or a value
  of 0), that one decides alone. This keeps a single doubtful reference from setting a site aside.
- **Worked example.** IT-Niv's ERA5 value is 5,982 mm. That is 4.07 times WorldClim (1,469 mm) and
  5.25 times its PI-reported value (1,139 mm). Both ratios exceed 3, so it is flagged.

**4. Below one third of every reference** (`below_one_third`, 22 sites).
- **The rule.** The mirror of test 3: ERA5 is less than one third of every available reference,
  with the same "every reference available" logic.
- **Worked example with one reference.** US-A37's ERA5 value is 28.2 mm. It reports no PI value,
  so WorldClim (822 mm) decides alone. The ratio is 0.034, below one third, so it is flagged.
- **Worked example with two references.** US-CF1 is at 0.015 of WorldClim and 0.016 of its PI
  value, below one third of both.

## Tiers

Each flagged site also has a tier from 1 to 5. The tiers order the flagged sites; they do not
change which sites are flagged or why. Within a hub, the site list is sorted by tier and then by
departure from parity, largest first (the absolute value of the base-10 logarithm of the ratio to
WorldClim, so that 10x and 0.1x count as equal departures).

| Tier | Meaning | Sites | Example |
|:---|:---|---:|:---|
| 1 | Implausible ERA5 input | 4 | US-Sne |
| 2 | Above 3x every reference, or below one third of every reference | 32 | IT-Niv, US-A37 |
| 3 | No fitted slope; ERA5 above 3x both references | 134 | US-A10 (8.55x and 7.95x) |
| 4 | No fitted slope; ERA5 above 3x the only reference, or above 3x one of two | 31 | AU-Fog (3.99x WorldClim, no PI value); US-Rms (3.31x WorldClim, 1.86x PI value) |
| 5 | No fitted slope; ERA5 not above 3x any available reference | 6 | ML-Kem (2.84x and 2.88x) |

Tiers 3 to 5 exist because the no-slope flag carries no information about size. Those sites skip
the ratio tests, yet their ratios to WorldClim range from 2.20 to 8.55. Tiers 3 to 5 sort them
by how far ERA5 sits from their references, using the same 3x line as test 3.

## Shared values

- **What was found.** 69 flagged sites share their ERA5 mean annual precipitation exactly with at
  least one other flagged site in the same hub. They form 23 groups (`shared_era5_value_group`):
  - AmeriFlux: 38 sites in 9 groups;
  - ICOS: 31 sites in 14 groups;
  - TERN: none.
- **All in one flag.** Every site in a shared group carries the no-slope flag.
- **Largest example.** The largest group, AMF-G03, is 16 sites named US-PF\*. All have an ERA5
  value of 3,162.74 mm, while their WorldClim values range from 817 to 834 mm. Similarly, the four
  US-Ui\* sites (AMF-G01) share 3,837.72 mm, and four Spanish sites (ICOS-G11: ES-MtB, ES-Dnn,
  ES-MtN, ES-FtD) share 1,910.70 mm.
- **One possible explanation.** ERA5's native horizontal resolution is about 31 km (0.28125°); the
  Copernicus Climate Data Store distributes it regridded to 0.25° (ECMWF 2026; Copernicus Climate
  Change Service 2018). Towers closer together than that may lie in the same reanalysis grid cell.
  They would then receive identical values unless the downscaling distinguishes them.
- **What is unknown.** We do not know which grid the FLUXNET products' ERA5 values are taken from,
  and we do not assert that this is the cause.

## The tower record

At the flagged sites that have tower-measured precipitation, ERA5 is generally close to the
tower's own record. This holds even where both depart widely from the references.

Of the 23 flagged sites that have both an ERA5 value and a tower value, 21 have an ERA5 value
between 0.63 and 1.32 times the tower mean. For example:

| Site | ERA5 (mm) | Tower (mm) | Tower years | WorldClim (mm) | PI-reported (mm) |
|:---|---:|---:|---:|---:|---:|
| NO-And | 9,318 | 8,964 | 2 | 1,202 | 1,060 |
| GL-ZaF | 781 | 743 | 2 | 248 | 253 |
| US-CF1 | 9.0 | 14.2 | 5 | 611 | 550 |

The two exceptions are the extreme cases below. The comparison is subject to the caveat above:
tower years are few and mostly outside 1991–2020. One more example: at US-TLR, ERA5 gives 1.0 mm
per year and the tower's single measured year gives 0.85 mm.

## Extreme cases, and one resolved case

**US-HB4** (AmeriFlux): the largest departure in the network.
- **ERA5.** 658,045 mm per year: 487 times WorldClim (1,350 mm) and 460 times the PI-reported value
  (1,429 mm).
- **Tower record.** Also far above the references, at 24,572 mm per year over 5 years.
- **ERA5 against the tower.** ERA5 is about 27 times the tower record, so here ERA5 does not track
  the tower.
- **Not a stale-file effect.** The value is unchanged from the version of this package circulated
  on 18 September 2026.

**CN-GuT** (ICOS, ChinaFLUX source network): the lowest ratio among sites with a non-zero value.
- **ERA5.** 52.5 mm per year, 0.092 times WorldClim (568 mm). No PI value is reported.
- **Tower record.** One measured year, 620 mm, close to WorldClim.
- **ERA5 against the tower.** About 0.085 times the tower value, so here too ERA5 does not track
  the tower.

**CA-TP2** (AmeriFlux) has an ERA5 value of exactly 0 against WorldClim 970 mm and a PI-reported
1,036 mm. It is flagged below one third.

**IT-MBo** (ICOS) is resolved and is not flagged.
- **What was reported before.** The 18 September 2026 version of this material showed an ERA5
  value of about 24,150 mm per year for IT-MBo.
- **The cause.** That number came from an out-of-date local copy of the site's file, not from the
  distributed product. It was withdrawn.
- **Current values.** From the current product, IT-MBo's ERA5 value is 1,136.86 mm per year:
  2.79 times WorldClim (407 mm) and 0.83 times the PI-reported value (1,365 mm). It is within 3x
  of both references.

## Counts

By hub and flag:

| Hub | No slope | Above 3x | Below one third | Implausible input | Total flagged |
|:---|---:|---:|---:|---:|---:|
| AmeriFlux | 75 | 7 | 21 | 1 | 104 |
| ICOS | 92 | 3 | 1 | 3 | 99 |
| TERN | 4 | 0 | 0 | 0 | 4 |
| All | 171 | 10 | 22 | 4 | 207 |

By hub and tier:

| Hub | Tier 1 | Tier 2 | Tier 3 | Tier 4 | Tier 5 | Total |
|:---|---:|---:|---:|---:|---:|---:|
| AmeriFlux | 1 | 28 | 64 | 11 | 0 | 104 |
| ICOS | 3 | 4 | 70 | 19 | 3 | 99 |
| TERN | 0 | 0 | 0 | 1 | 3 | 4 |

By source network (all sites in the snapshot, and how many are flagged):

| Hub | Source network | Flagged | Sites |
|:---|:---|---:|---:|
| AmeriFlux | AMF | 104 | 381 |
| ICOS | CNF | 13 | 32 |
| ICOS | EUF | 31 | 138 |
| ICOS | FLX | 8 | 18 |
| ICOS | ICOS | 6 | 80 |
| ICOS | JPF | 36 | 54 |
| ICOS | KOF | 5 | 21 |
| ICOS | SAEON | 0 | 5 |
| TERN | TERN | 4 | 52 |

No-slope sites, ratio of ERA5 to WorldClim: median 3.83 at AmeriFlux (75 sites), 4.17 at ICOS (92)
and 2.59 at TERN (4). Between 3x and 6x: 90.7% of AmeriFlux, 89.1% of ICOS and 25.0% of TERN
no-slope sites.

## The Köppen-panel list

`koppen_panel_dropped_sites.csv` lists the 31 sites dropped from the Köppen-Geiger comparison.

**How the Köppen-Geiger panel differs.** It uses a site's own PI-reported Köppen-Geiger class (BADM
variable `CLIMATE_KOEPPEN`) wherever one exists. It computes a class from ERA5 only for sites
without one. The same precipitation tests apply only to those ERA5-classified sites. A site with a
PI-reported class is never dropped, whatever its ERA5 precipitation.

**Which sites are dropped.**

| Hub | No fitted slope | Below one third | Total |
|:---|---:|---:|---:|
| AmeriFlux | 4 | 2 | 6 |
| ICOS | 20 | 1 | 21 |
| TERN | 4 | 0 | 4 |

No site is dropped by the "above 3x" test, because every site that test would catch has a
PI-reported class.

**Overlap with the flagged list.** All 31 also appear in `flagged_sites_all_hubs.csv`, recorded in
the column `also_in_flagged_sites_all_hubs`. The version 2 description of these lists said they
were "not a subset or superset" of each other in any simple way. That was incorrect: the 31 are a
subset of the 207.

**The ratios.** The ratios in this list use the Köppen panel's own ERA5 climatology. It uses the
same monthly-total averaging but only complete calendar years. For all 31 sites the ratios equal
those in the flagged list.

## One explanation tested and not supported

A natural explanation for ERA5 values about 4x too high is that the monthly `P_ERA` is a running
total within the year, rather than a monthly value. If it were, December would be far larger than
January. An earlier test, re-run against the same store as version 2, found no such pattern:
- **Sites around 4x and 8x:** median December-to-January ratio 1.13;
- **Rest of the network:** median 1.10.

## Questions for the hubs

1. **Sites without tower precipitation.** Where a site has no measured precipitation (all 172
   sites whose precipitation `ERA_SLOPE` is −9999), how is the ERA5 precipitation in its FLUXNET
   product produced? Is a value of about 4x the gridded climatology expected for these sites (median
   3.92x WorldClim)?
2. **Sites with tower precipitation.** At sites with measured precipitation, ERA5 precipitation
   tracks the tower record closely, but the metadata record no fitted slope. Is ERA5 precipitation
   adjusted to the tower record, for example by the ratio-of-totals correction described by
   Vuichard and Papale (2015)? If so, where is the adjustment factor recorded? What do `ERA_SLOPE`
   values of 1 and −9999 for precipitation mean?
3. **The four implausible inputs.** What produces the implausible ERA5 values at US-Sne (incoming
   longwave), CD-Ygb (vapour-pressure deficit), DE-Zrk (vapour-pressure deficit) and FR-LBr
   (incoming longwave)?
4. **US-HB4 and CN-GuT.** What explains these two extreme cases, where ERA5 departs from both the
   references and the tower record?

## Figures

![](fig_ratio_distribution_linear.png)

**Ratio of ERA5 to WorldClim mean annual precipitation at every site, by precipitation `ERA_SLOPE`
value.**
- **What is drawn.** Each bar counts sites whose ERA5 1991–2020 mean annual precipitation, divided
  by WorldClim BIO12 at the tower, falls in a bin 0.25 wide. Colours show the hub. The axis is
  linear, from 0 to 10.
- **Reference lines.** The dashed line marks parity (ratio 1); the dotted lines mark 1/3 and 3, the
  limits used by the ratio tests.
- **Top panel: 606 sites with `ERA_SLOPE` = 1.** They cluster just below parity (median 0.93). Two
  sites lie beyond the axis and are listed in the panel: US-HB4 (ratio 487.4) and CA-CF2 (11.9).
- **Bottom panel: 171 sites with `ERA_SLOPE` = −9999 (the no-slope sites).** They cluster near 4
  (median 3.92).
- **Not shown.** The four implausible-input sites have no ratio. DE-Zrk, the 172nd −9999 site, is
  one of them.

![](fig_map_flagged_sites_by_tier.png)

**Where the 207 flagged sites are.**
- **Encoding.** Colour shows the tier (1, implausible input, to 5); symbol shows the hub.
- **Background.** Coastlines and country outlines are from Natural Earth (1:50 million scale).
- **Projection.** Plotted on plain latitude and longitude.

## Glossary

- **ERA5**: the global atmospheric reanalysis produced by ECMWF (Hersbach et al. 2020). In FLUXNET
  products, the `*_ERA` variables (for example `P_ERA`, `TA_ERA`) are ERA5 values downscaled to
  the site.
- **WorldClim / BIO12**: WorldClim 2.1 is a gridded climatology of global land for 1970–2000 (Fick
  and Hijmans 2017). BIO12 is its annual precipitation variable.
- **BADM**: Biological, Ancillary, Disturbance and Metadata, the site metadata reported by site
  teams.
- **BIF**: BADM Interchange Format, the file in which BADM is distributed with a product. Each row
  is a site, group, variable group, variable and value (AmeriFlux 2026).
- **GRP_ERA_DOWN**: the BIF variable group holding the reanalysis downscaling statistics, one row
  per `ERA_VARIABLE`.
- **ERA_SLOPE**: in that group, the "slope of linear regression" between site and reanalysis data
  (FLUXNET 2015b). For precipitation it is 1 or −9999 at every site in this snapshot.
- **ERA_VARIABLE**: the meteorological variable a `GRP_ERA_DOWN` row refers to; `P` is
  precipitation.
- **MAP**: mean annual precipitation. Also the name of the BADM variable holding the PI-reported
  value.
- **PI**: principal investigator, standing here for the site team.
- **P_F, P_F_QC**: precipitation in the FLUXMET file, and its quality flag.
- **Ratio**: the ERA5 value divided by a reference value.
- **Parity**: a ratio of 1.
- **Flag**: the one test a site fails (no slope, above 3x, below one third, or implausible input).
  A flag describes where a site's values fall. It is not a judgement of which value is wrong.
- **Tier**: an ordering of flagged sites from 1 to 5, explained above.
- **Hub**: the organisation that distributes a site's FLUXNET product, from the manifest's
  `data_hub` field: AmeriFlux, ICOS or TERN. A hub is not inferred from the site ID.
- **Source network**: the network that produced the site's product, from the manifest's
  `product_source_network` field. The code expansions below are inferred from the snapshot's own
  `network` field, which lists each site's network affiliations. Expansions not confirmed by
  documentation are marked.
  - **AMF**: AmeriFlux. All 381 AMF sites list AmeriFlux.
  - **ICOS**: Integrated Carbon Observation System. All 80 ICOS-coded sites list ICOS.
  - **EUF**: all 138 EUF sites list the European Fluxes Database [expansion to verify].
  - **JPF**: 52 of 54 JPF sites list JapanFlux [expansion to verify].
  - **CNF**: 30 of 32 CNF sites list ChinaFLUX [expansion to verify].
  - **KOF**: 14 of 21 KOF sites list KoFlux [expansion to verify].
  - **FLX**: 14 of 18 FLX sites are listed as "Unaffiliated" [meaning to verify].
  - **SAEON**: all 5 SAEON sites list "EFTEON SAEON" [expansion to verify].
  - **TERN**: 46 of 52 TERN sites list OzFlux and 6 list TERN [expansion to verify].
- **ONEFlux**: the processing pipeline that produces FLUXNET products (Pastorello et al. 2020).
- **FLUXNET Shuttle**: the service from which the current FLUXNET products and their manifest were
  obtained.
- **FAO-56**: the FAO Penman–Monteith method for reference evapotranspiration (Allen et al. 1998).
  It is used here as the potential evapotranspiration in the aridity index.
- **Aridity index**: annual precipitation divided by annual potential evapotranspiration.
- **Köppen-Geiger**: a climate classification based on monthly temperature and precipitation. The
  global maps used for comparison are those of Beck et al. (2023).
- **TA, SW_IN, LW_IN, VPD, PA, WS**:
  - TA: air temperature;
  - SW_IN: incoming shortwave radiation;
  - LW_IN: incoming longwave radiation;
  - VPD: vapour-pressure deficit;
  - PA: air pressure;
  - WS: wind speed.
- **−9999**: the FLUXNET missing-value code (FLUXNET 2015c).

## References

Allen, R.G., Pereira, L.S., Raes, D. and Smith, M. (1998). *Crop evapotranspiration — Guidelines
for computing crop water requirements*. FAO Irrigation and drainage paper 56. Food and Agriculture
Organization of the United Nations, Rome. ISBN 92-5-104219-5.
https://www.fao.org/4/x0490e/x0490e00.htm

AmeriFlux (2026). BADM Data Product. AmeriFlux Management Project, Lawrence Berkeley National
Laboratory. https://ameriflux.lbl.gov/data/aboutdata/badm-data-product/ (accessed 7 December 2026).

Beck, H.E., McVicar, T.R., Vergopolan, N., Berg, A., Lutsko, N.J., Dufour, A., Zeng, Z., Jiang,
X., van Dijk, A.I.J.M. and Miralles, D.G. (2023). High-resolution (1 km) Köppen-Geiger maps for
1901–2099 based on constrained CMIP6 projections. *Scientific Data* 10, 724.
https://doi.org/10.1038/s41597-023-02549-6

Copernicus Climate Change Service (2018). ERA5 hourly data on single levels from 1940 to present.
Copernicus Climate Data Store. https://doi.org/10.24381/cds.adbb2d47 (dataset page:
https://cds.climate.copernicus.eu/datasets/reanalysis-era5-single-levels, accessed 7 December
2026).

ECMWF (2026). ERA5: data documentation. Copernicus Knowledge Base.
https://confluence.ecmwf.int/display/CKB/ERA5%3A+data+documentation (accessed 7 December 2026).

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

ICOS: no ICOS page documenting the BIF group `GRP_ERA_DOWN` was found. The ICOS fork of ONEFlux is
at https://github.com/icos-etc/ONEFlux [ICOS BADM/BIF documentation page to verify].

Natural Earth. Free vector and raster map data @ naturalearthdata.com. Accessed through the R
package rnaturalearthdata 1.0.0 (South, A., Michael, S. and Massicotte, P., 2024),
https://doi.org/10.32614/CRAN.package.rnaturalearthdata

Pastorello, G., Trotta, C., Canfora, E., Chu, H., Christianson, D., Cheah, Y.-W., Poindexter, C.,
Chen, J., Elbashandy, A., Humphrey, M., Isaac, P., Polidori, D., Reichstein, M., Ribeca, A., van
Ingen, C., Vuichard, N., Zhang, L., Amiro, B., Ammann, C., … Papale, D. (2020). The FLUXNET2015
dataset and the ONEFlux processing pipeline for eddy covariance data. *Scientific Data* 7, 225.
https://doi.org/10.1038/s41597-020-0534-3 (289 authors; list abbreviated.)

Vuichard, N. and Papale, D. (2015). Filling the gaps in meteorological continuous data measured
at FLUXNET sites with ERA-Interim reanalysis. *Earth System Science Data* 7(2), 157–171.
https://doi.org/10.5194/essd-7-157-2015

## Appendix: provenance

**Source of this package.** It is built by `scripts/diagnostics/era5_share_v3.R` (repository
EcosystemEcologyLab/fluxnet-annual-2026) from the committed version 2 package
`review/diagnostics/era5_share_for_coordination_v2/`. Version 2 was built by
`scripts/diagnostics/era5_share_v2.R` in commits `119ad37` and `6e942e2`. No value is recomputed.

- `flagged_sites_all_hubs.csv`: stacked from v2's `site_list_AmeriFlux.csv`, `site_list_ICOS.csv`
  and `site_list_TERN.csv`, plus v2's `table_invalid_inputs.csv`. Upstream tables, with the commit
  that last changed each:
  - `data/snapshots/site_aridity_era5_fig4.csv` (`6e11d07`, written by
    `scripts/figure4_representativeness.R`);
  - `review/diagnostics/precip_site_filter/table_1_site_level_precip_estimates.csv` (`92f9290`,
    `scripts/diagnostics/precip_site_filter.R`);
  - `review/diagnostics/precip_downscaling_provenance/table_2_site_groups.csv` (`848a8dc`,
    `scripts/diagnostics/precip_downscaling_provenance.R`);
  - `data/snapshots/fluxnet_shuttle_snapshot_20260920T102211.csv` (`2fe5fec`);
  - the four invalid-input sites' monthly ERA5 files, read by v2.
- `koppen_panel_dropped_sites.csv`: from v2's `table_koppen_panel_dropped.csv`. Upstream:
  `data/snapshots/site_koppen_era5_fig4.csv` (`6e11d07`) and the snapshot manifest.
- `column_dictionary.csv`: written by the v3 script.
- `fig_ratio_distribution_linear.png`: redrawn by the v3 script from
  `site_aridity_era5_fig4.csv`, `table_2_site_groups.csv` and the snapshot manifest.
  - These are the same inputs as v2's figure, unchanged since v2 (checked with git).
  - The ratios and slopes it shares with the site list are checked identical.
- `fig_map_flagged_sites_by_tier.png`: a byte-identical copy of v2's
  `fig2_map_flagged_sites_by_tier.png`.

The ERA5 mean annual precipitation, the flags and the plausibility screen are computed in
`scripts/figure4_representativeness.R`. The thresholds `P_ERA_MAX_RATIO = 3`,
`P_ERA_MIN_RATIO = 1/3` and the window `KG_ERA5_PERIOD = 1991–2020` are set in
`R/pipeline_config.R`.

The commit that adds this folder is recorded in the repository's `SESSION_LOG.md` entry for
7 December 2026. Version 2's `era5_cumulative_test_rerun/` subfolder, which holds the test
described under "One explanation tested and not supported", is not copied here; it remains in
version 2.
