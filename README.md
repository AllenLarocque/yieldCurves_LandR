# yieldCurves_LandR

Yield curves for the ws3 harvest planner built on LandR growth. The module turns the growth tables of
[Biomass_yieldTables](https://github.com/PredictiveEcology/Biomass_yieldTables) (Biomass_core grown
from bare ground, one table per ecoregion and species set) into volume curves with
[biomassVolumeConversion](https://github.com/AllenLarocque/biomassVolumeConversion), and publishes
them as `yieldCurves` in the shared schema of `integrationSchemas` (the same slot as
`yieldCurves_FEMIC`).

This version (0.1.0) makes the curves from bare ground: `landrMixFromBareGround`, and with
`regenCurves = "landrMixHeadstart"` the head-start tables as well. `landrFromCohorts` is not built
yet; init stops if it is asked for.

## Curves

One curve per table, ages 0 to the table's last age.

* **curveID**: `<lead>|<set>|<ecoregion>`, e.g. `Pinu_con|Pice_gla+Pinu_con+Popu_tre|3_210`. The set
  is the table's species, sorted, joined by `+`; a head-start curve's set ends in `.hs`. The lead is
  the species with most biomass at the table's peak total biomass (ties alphabetical). The ecoregion
  is the `ecoregionGroup` of the pixels the table starts (`yieldTablesId`, pixels whose pixel group
  has cohorts); init stops naming a table with pixels in two ecoregions or in none, and an ecoregion
  or species containing white space, `?`, `|` (or `+` in a species).
* **biomass**: Mg/ha of the whole stand (`yieldTables` g/m2 / 100). **volume**: m3/ha from
  biomassVolumeConversion's `merchVolume()`; `native = "biomass"`, `conversion` is the method's
  label, `utilisation` is `CanFI/<jurisdiction>`, `volumeBasis = "unknown"`, `source` is
  `yieldCurves_LandR <version>`. The extra column `lowConfidence` is kept.

## Parameters

| Parameter | Default | Meaning |
|---|---|---|
| `existingCurves` | `"landrMixFromBareGround"` | curves for existing stands: `landrMixFromBareGround`, or `landrFromCohorts` (not built yet) |
| `regenCurves` | `NA` | curves for regenerating stands: `NA`, `landrMixFromBareGround`, `landrMixHeadstart` |
| `volumeRule` | `"leadFixed"` | `leadFixed`: the stand's total biomass is converted with the keys of one leading species per curve (today's behaviour); `leadEachAge`: with the species leading at each age; `perSpecies`: each species converted with its own keys, volumes summed (for comparison) |
| `volumeConversion` | `"boudewynSplit"` | a biomassVolumeConversion method with direction `toVolume` |
| `boudewynJurisdiction` | `"BC"` | Boudewyn `juris_id` for the species keys |
| `boudewynEcozone` | `NA` | Boudewyn ecozone; `NA` uses each species' default from the lookup |
| `minMerchAge` | `15L` | age below which volume is 0 |
| `biomassCoreModule` | `NA` | not used yet (curves from cohorts): the run's pinned Biomass_core as `SpaDES.project::getModule()` takes it, fetched into this module's folder under `submodules/` |
| `horizon` | `NA` | not used yet (curves from cohorts): years grown; `NA` is `ws3Horizon` x `ws3PeriodLength` of `.globals` |
| `saveInterval` | `NA` | not used yet (curves from cohorts): years between kept states (the horizon is always kept); `NA` is `ws3PeriodLength` |

Supported `(existingCurves, regenCurves)` pairs: `(landrMixFromBareGround, NA)` and
`(landrMixFromBareGround, landrMixHeadstart)`. Any other pair stops at init, naming it.

## Inputs

| Object | Class | Use |
|---|---|---|
| `yieldTablesCumulative` | data.table | `yieldTableIndex`, `speciesCode`, `age`, `biomass` (g/m2) |
| `yieldTablesCumulativeHeadstart` | data.table | optional; needed for `regenCurves = "landrMixHeadstart"`; same `yieldTableIndex` values as the plain tables (init stops on a head-start table with no plain one) |
| `yieldTablesId` | data.table | `pixelIndex`, `yieldTableIndex` |
| `cohortData`, `pixelGroupMap` | data.table, SpatRaster | the cohorts at the start; give each table its ecoregion |
| `volumeTables` | list | optional; the conversion tables (`biomassVolumeConversion::merchVolumeTables()`); when `NULL` they are fetched with `prepInputs()` into `inputPath(sim)` |

## Outputs

| Object | Class | Use |
|---|---|---|
| `yieldCurves` | data.table | `integrationSchemas::yieldCurvesColumns()` plus `lowConfidence` |
| `standClassifier` | function | `standClassifier(standInventory, cohortData, pixelGroupMap)` for standInventory_LandR: fills `stratum` and `curveID` (the same value, `<lead>\|<set>\|<ecoregion>`) from each pixel's species set (every species with a cohort in its pixel group, B = 0 included, as Biomass_yieldTables builds its tables; the lead is the species with most B, ties alphabetical) and ecoregion; NA where `leadingSpecies` or `age` is NA. It reads the cohorts and pixel groups it is given, so renumbered pixel groups and succession are followed. It assigns plain curve IDs only, never head-start (`.hs`) ones. A set with no table gets an ID that is not among the curves, which the fallbacks resolve. Stops, naming the count and pixel indices, on a pixel with a leading species and an age whose pixel group is 0 or has no cohort (an upstream contract violation), and at construction on two plain curves with the same ecoregion and species set. |
| `curveFallbacks` | function | `function(curveID, available)` for `integrationSchemas::resolveCurves(fallbacks = )`: the plain curves of the same ecoregion, by descending species-set overlap (no shared species scores 0, last) (intersection over union; ties: same leading species, larger starting area, then ID; reason `species set`), then the same set in other ecoregions (reason `ecoregion`). Never a head-start curve; none for a head-start ID. |

## Init checks

Init checks, before any table is fetched, that every species of the tables has Boudewyn keys, and
stops naming those that have none.

## Growing pixel groups from their cohorts

`growFromCohorts(objects, cohortData, pixelGroupMap, horizon, saveInterval, modulePath)` runs
Biomass_core (the copy in `modulePath`) as a sub-simulation from the given cohorts as they are, with
`seedingAlgorithm = "noSeeding"`, `vegLeadingProportion = 0`, `calcSummaryBGM = NULL`, no plots, no
cache and no parallel threads, and returns `data.table(pixelGroup, t, speciesCode, B)`: the biomass
(g/m2) of each species in each pixel group at `t` = 0, `saveInterval`, ..., `horizon` years from the
start (`t = 0` is the input; a species whose cohorts have died has `B = 0`). `objects` are the run's
objects that Biomass_core expects. Optional: `startTime` (the sub-simulation's start, for
`speciesEcoregion` traits that change over time; young cohorts follow the sub-simulation's own
succession clock) and `params`: the run's Biomass_core parameters that affect growth
(`successionTimestep`, `sppEquivCol`, `growthAndMortalityDrivers`, ...), which the caller should pass;
`params` may not set the fixed settings above, `growthInitialTime` / `.plotInitialTime` (both
fixed to `startTime`) or `.saveInitialTime` / `.saveInterval` (it stops, naming them). It leaves `.Random.seed`, the options it sets, terra's temporary folder and the run's
objects as they were (also on error), turns `spades.useRequire` off for the call, and writes only under
`outputDir`, a temporary folder it deletes (terra's temporary rasters included). Nothing calls it yet.

## Tests

`tests/testthat` runs offline: reproducible's shared folder and URLs are blocked
(`helper-isolation.R`) and the conversion tables are small copies of NFI Appendix 2 rows. The tests of
`growFromCohorts()` need Biomass_yieldTables' small simulation and a folder holding Biomass_core;
they skip unless `YCL_SMALLSIM` (the path of Biomass_yieldTables'
`tests/testthat/testdata/smallSimOut.rds`) and `YCL_BIOMASS_CORE` (the folder containing
`Biomass_core/`) are set.
