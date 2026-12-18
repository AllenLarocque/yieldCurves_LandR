# yieldCurves_LandR

Yield curves for the ws3 harvest planner built on LandR growth. The module turns the growth tables of
[Biomass_yieldTables](https://github.com/PredictiveEcology/Biomass_yieldTables) (Biomass_core grown
from bare ground, one table per ecoregion and species set) into volume curves with
[biomassVolumeConversion](https://github.com/AllenLarocque/biomassVolumeConversion), and publishes
them as `yieldCurves` in the shared schema of `integrationSchemas` (the same slot as
`yieldCurves_FEMIC`).

It makes the curves from bare ground (`landrMixFromBareGround`, and with
`regenCurves = "landrMixHeadstart"` the head-start tables as well) and, since 0.2.0, from the
cohorts (`existingCurves = "landrFromCohorts"`): at each ws3 plan every pixel group is grown on from
its cohorts and the grown curves are grouped into `nCurveGroups` curves, or one per stratum when there are more strata (see
[Curves from cohorts](#curves-from-cohorts)).

## Curves

From bare ground: one curve per table, ages 0 to the table's last age.

* **curveID**: `<lead>|<set>|<ecoregion>`, e.g. `Pinu_con|Pice_gla+Pinu_con+Popu_tre|3_210`. The set
  is the table's species, sorted, joined by `+`; a head-start curve's set ends in `.hs`. The lead is
  the species with most biomass at the table's peak total biomass (ties alphabetical); a head-start
  curve carries its plain twin's lead (same table), so the two IDs differ only by `.hs`. The ecoregion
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
| `existingCurves` | `"landrMixFromBareGround"` | curves for existing stands: `landrMixFromBareGround`, or `landrFromCohorts` (curves from cohorts, remade at each plan) |
| `regenCurves` | `NA` | curves for regenerating stands: `NA`, `landrMixFromBareGround`, `landrMixHeadstart` |
| `volumeRule` | `"leadFixed"` | `leadFixed`: the stand's total biomass is converted with the keys of one leading species per curve (today's behaviour); `leadEachAge`: with the species leading at each age; `perSpecies`: each species converted with its own keys, volumes summed (for comparison) |
| `volumeConversion` | `"boudewynSplit"` | a biomassVolumeConversion method with direction `toVolume` |
| `boudewynJurisdiction` | `"BC"` | Boudewyn `juris_id` for the species keys |
| `boudewynEcozone` | `NA` | Boudewyn ecozone; `NA` uses each species' default from the lookup |
| `minMerchAge` | `15L` | age below which volume is 0 |
| `biomassCoreModule` | `NA` | curves from cohorts: the run's pinned Biomass_core as `SpaDES.project::getModule()` takes it (e.g. `"PredictiveEcology/Biomass_core@<commit>"`). Used only when no folder of the module path holds `Biomass_core/` (a run with Biomass_core in its module path uses that copy); it is then fetched at init into this module's folder under `submodules/`. With neither, init stops |
| `horizon` | `NA` | curves from cohorts: years grown at each plan; `NA` is `ws3Horizon` x `ws3PeriodLength` |
| `saveInterval` | `NA` | curves from cohorts: years between kept states, the points of the curves (the horizon is always kept); `NA` is `ws3PeriodLength` |
| `nCurveGroups` | `1000L` | curves from cohorts: the target number of curves the grown pixel groups are grouped into; raised to the number of strata (ecoregion x leading species x age class) at an event that has more, with a warning (the ws3 model holds these plus the regenerated-stand curves) |
| `ageClassWidth` | `10L` | curves from cohorts: years per age class of the strata |
| `ws3PeriodLength` | `10L` | curves from cohorts: years between plans, so between `fromCohorts` events; set it as biomass_ws3Harvest's (harvestIntegration passes it in `.globals`) |
| `ws3Horizon` | `10L` | curves from cohorts: ws3's horizon in periods, as biomass_ws3Harvest's; with `ws3PeriodLength`, the default `horizon` |

Supported `(existingCurves, regenCurves)` pairs: `(landrMixFromBareGround, NA)`,
`(landrMixFromBareGround, landrMixHeadstart)`, `(landrFromCohorts, landrMixFromBareGround)` and
`(landrFromCohorts, landrMixHeadstart)`. Any other pair stops at init, naming it; `landrFromCohorts`
needs regenerated-stand curves, since a from-cohorts curve starts at its stands' current age.

## Inputs

| Object | Class | Use |
|---|---|---|
| `yieldTablesCumulative` | data.table | `yieldTableIndex`, `speciesCode`, `age`, `biomass` (g/m2) |
| `yieldTablesCumulativeHeadstart` | data.table | optional; needed for `regenCurves = "landrMixHeadstart"`; same `yieldTableIndex` values as the plain tables (init stops on a head-start table with no plain one) |
| `yieldTablesId` | data.table | `pixelIndex`, `yieldTableIndex` |
| `cohortData`, `pixelGroupMap` | data.table, SpatRaster | the cohorts at the start; give each table its ecoregion. With `landrFromCohorts`, read again at every `fromCohorts` event |
| Biomass_core's other inputs | | with `landrFromCohorts`: `species`, `speciesEcoregion`, `ecoregionMap`, ... as the run holds them (every object Biomass_core expects that is in the simList), handed to the sub-simulation |
| `volumeTables` | list | optional; the conversion tables (`biomassVolumeConversion::merchVolumeTables()`); when `NULL` they are fetched with `prepInputs()` into `inputPath(sim)` |

## Outputs

| Object | Class | Use |
|---|---|---|
| `yieldCurves` | data.table | `integrationSchemas::yieldCurvesColumns()` plus `lowConfidence`. With `landrFromCohorts`, re-published at every `fromCohorts` event: the from-cohorts curves and all the bare-ground (and head-start) curves |
| `standClassifier` | function | `standClassifier(standInventory, cohortData, pixelGroupMap)` for standInventory_LandR: fills `stratum` and `curveID` (the same value, `<lead>\|<set>\|<ecoregion>`) from each pixel's species set (every species with a cohort in its pixel group, B = 0 included, as Biomass_yieldTables builds its tables; the lead is the species with most B, ties alphabetical) and ecoregion; NA where `leadingSpecies` or `age` is NA. It reads the cohorts and pixel groups it is given, so renumbered pixel groups and succession are followed. It assigns plain curve IDs only, never head-start (`.hs`) ones. A set with no table gets an ID that is not among the curves, which the fallbacks resolve. Stops, naming the count and pixel indices, on a pixel with a leading species and an age whose pixel group is 0 or has no cohort (an upstream contract violation), and at construction on two plain curves with the same ecoregion and species set. |
| `curveFallbacks` | function | `function(curveID, available)` for `integrationSchemas::resolveCurves(fallbacks = )`: the plain curves of the same ecoregion, by descending species-set overlap (no shared species scores 0, last) (intersection over union; ties: same leading species, larger starting area, then ID; reason `species set`), then the same set in other ecoregions (reason `ecoregion`). Never a head-start curve; none for a head-start ID. With `landrFromCohorts`, only bare-ground curves are offered, and a from-cohorts ID has none. |
| `regenCurveMap` | data.table | `landrFromCohorts`, or `landrMixHeadstart` with `landrMixFromBareGround` (since 0.2.2): `curveID`, `regenCurveID`, one row per from-cohorts curve (per plain bare-ground curve with head-start), for biomass_ws3Harvest (clear-cut stands of `curveID` regenerate on `regenCurveID`); see below |

## Init checks

Init checks, before any table is fetched, that every species of the tables (and, with
`landrFromCohorts`, of `cohortData` and of the `species` table when the run has one, so a species
that establishes later is covered) has Boudewyn keys, and stops naming those that have none.

With `landrFromCohorts`, init also stops, naming the parameters:

* when `ageClassWidth` is not a multiple of `ws3PeriodLength` (curves are anchored at ws3's age
  classes, below);
* when biomass_ws3Harvest is in the simulation and its `ws3PeriodLength` differs from this module's
  (the events must fall on its plans);
* when `ws3PeriodLength` is not a multiple of Biomass_core's `successionTimestep` (the run's, when
  Biomass_core is in the simulation, else the default of the copy the events run). Each plan's growth
  must start on the run's succession step (see `runStart` below), so without this check the run
  would stop at its second plan;
* when standInventory_LandR and biomass_ws3Harvest are both in the simulation and the order
  `fromCohorts` (priority 1) < `inventoryPriority` < `planPriority` does not hold. Each plan must
  read an inventory classified after this year's event; at equal priorities (both modules' default
  is 2) the plan, scheduled a period ahead, can run before that year's build and read last plan's
  curve IDs, which are no longer in `yieldCurves`. Set biomass_ws3Harvest's `planPriority` above
  `inventoryPriority`, e.g. `planPriority = 2.25` as harvestIntegration does.

## Curves from cohorts

With `existingCurves = "landrFromCohorts"`, init makes the bare-ground (and head-start) curves as
above and schedules the event `fromCohorts` at the start and every `ws3PeriodLength` years, at
priority 1: before standInventory_LandR's build (`inventoryPriority`) and biomass_ws3Harvest's
`ws3Plan` (`planPriority`, which must be above `inventoryPriority`; see Init checks). The event:

1. grows every pixel group on from its cohorts for `horizon` years (`growFromCohorts()`, below) in the
   run's Biomass_core, from `time(sim)`, with the run's Biomass_core parameters (`params(sim)$Biomass_core`
   without the settings `growFromCohorts()` fixes, among them `growthInitialTime` and
   `.plotInitialTime`, which it sets to `time(sim)`), and on the run's succession clock
   (`runStart = start(sim)`: the run's age reclassification in the plan year is made in the
   sub-simulation too, so young cohorts grow exactly as in the run; plan years must fall on the
   run's succession steps, i.e. `ws3PeriodLength` a multiple of `successionTimestep`);
2. puts each pixel group with pixels in a stratum: ecoregion x leading species (most B) x age class
   (its B-weighted mean age, `ageClassWidth` years per class);
3. allots `nCurveGroups` groups to the strata in proportion to their pixels (largest remainder, at
   least one each). `nCurveGroups` is a target: when there are more strata it is raised to their
   number, with one warning per event naming both numbers. The strata are counted from the cohorts
   before step 1, so the warning comes before the growth, and a run never stops on it. The pixel
   groups of each stratum are then grouped on their total biomass at every saved year with `stats::kmeans()`
   (Hartigan-Wong, 50 iterations, starting centres at evenly spaced quantiles of biomass at the
   horizon: no random draw); a stratum with no more distinct trajectories than groups gives each its
   own. kmeans' warnings ("did not converge", "Quick-TRANSfer stage steps exceeded") are gathered
   into one warning per event naming the strata; the grouping is still deterministic;
4. makes one curve per group: each species' biomass is the pixel-weighted mean of the members', placed
   at ages `anchor + t`, plus age 0 with the `t = 0` values, and converted to volume by `volumeRule`
   as the bare-ground curves are. The anchor is the age ws3 gives the group's stands:
   biomass_ws3Harvest floors a stand's age to a multiple of the period, so
   `anchor = floor(a0 / ws3PeriodLength) * ws3PeriodLength`, `a0` being the members' pixel-weighted
   mean age. With `ageClassWidth = ws3PeriodLength` (the defaults) every member's floored age is the
   anchor, so ws3 reads the group's `t = 0` value at the age its stands have (with a wider class, a
   multiple of the period, members in the class's later periods are read early). The ID is
   `<lead>|a<anchor, 3 digits>g<n>|<ecoregion>`, e.g. `Pinu_con|a080g03|3_210` (`n` numbers the groups
   of the ecoregion);
5. publishes `yieldCurves` (these curves and all the bare-ground ones), records in the classifier the
   curve of each pixel (by `pixelIndex`: pixel groups are renumbered every year), and publishes
   `regenCurveMap`.

The event leaves the run's random stream (`.Random.seed`) as it found it.

**Classifier.** A pixel gets the curve it had at the last `fromCohorts` event. A pixel that had no
cohorts then (regrown since) gets its bare-ground curve (as with `landrMixFromBareGround`); with
`regenCurves = "landrMixHeadstart"` its head-start curve (`.hs`, of its set or of its first fallback
with one), since that is the curve a regenerated stand was sent to. Before the first event every pixel gets its
bare-ground curve (at the default priorities no inventory is built before it).

**regenCurveMap.** (Since 0.2.2 it is also made at init with `landrMixFromBareGround` and `landrMixHeadstart`: each plain bare-ground curve maps to its `.hs` twin, else to the `.hs` curve of its first fallback that has one, else it is left out and keeps its own curve; init says how many of each. With `regenCurves = NA` there is no map. A twin is missing only when Biomass_yieldTables made no head-start table for it. Known limit: a clear-cut stand regrows on its `.hs` curve within the plan, but at the next plan the bare-ground classifier classifies it by its cohorts onto the plain curve at its real age (unlike `landrFromCohorts`, which keeps regrown pixels on the `.hs` curve).) With `landrFromCohorts`, each from-cohorts curve maps to the bare-ground curve of the (ecoregion, species
set) holding most of its pixels (ties: first by ID); a set with no table takes its first fallback;
`.hs` with `landrMixHeadstart`. The event stops, naming the curve, if none exists. biomass_ws3Harvest
then sends the curve's clear-cut stands to that curve (biomass_ws3Harvest 0.4.0, `curveSource =
"yieldCurves"`).

**Costs.** One Biomass_core run over `horizon` years per plan, as long as the run's own growth over
those years (design estimate for TSA 40: about 7 s a year, so about 12 minutes per plan for a 100-year
horizon); memory for one saved `cohortData` per `saveInterval` (TSA 40: about 20 MB each). The
grouping is small next to that: the grown table (TSA 40, 371,000 pixel groups, 11 saved years:
about 12 million rows, about 250 MB) is summed into groups through two vectors of its length (about
150 MB at that scale) rather than a joined copy; `growFromCohorts()` itself holds the saved cohort
tables while it reads them. On Biomass_yieldTables' small fixture (44 pixel groups), one event takes
about 4 s.

**ws3 development types.** Each plan publishes at most `nCurveGroups` from-cohorts curves (or as many as
strata, if more) plus the
bare-ground (and head-start) curves. The from-cohorts IDs change at every plan, and biomass_ws3Harvest
builds its ws3 model once and keeps the development types of earlier plans (their area is cleared,
the types stay), so the types accumulate over a run: up to `nCurveGroups` (or the strata count) new ones per plan (times the
zone combinations with harvest zones). The cost over many plans is to be measured.

## Growing pixel groups from their cohorts

`growFromCohorts(objects, cohortData, pixelGroupMap, horizon, saveInterval, modulePath)` runs
Biomass_core (the copy in `modulePath`) as a sub-simulation from the given cohorts as they are, with
`seedingAlgorithm = "noSeeding"`, `vegLeadingProportion = 0`, `calcSummaryBGM = NULL`, no plots, no
cache and no parallel threads, and returns `data.table(pixelGroup, t, speciesCode, B)`: the biomass
(g/m2) of each species in each pixel group at `t` = 0, `saveInterval`, ..., `horizon` years from the
start (`t = 0` is the input; a species whose cohorts have died has `B = 0`). `objects` are the run's
objects that Biomass_core expects. Optional: `startTime` (the sub-simulation's start, for
`speciesEcoregion` traits that change over time), `runStart` (the start of the run the cohorts come
from, default `startTime`: when `startTime` is a later succession step of that run, the run's age
reclassification in that year, after its growth, is applied with Biomass_core's own functions, so
young cohorts grow as in the run continued; `startTime - runStart` must be a multiple of
`successionTimestep`, else it stops) and `params`: the run's Biomass_core parameters that affect growth
(`successionTimestep`, `sppEquivCol`, `growthAndMortalityDrivers`, ...), which the caller should pass;
`params` may not set the fixed settings above, `growthInitialTime` / `.plotInitialTime` (both
fixed to `startTime`) or `.saveInitialTime` / `.saveInterval` (it stops, naming them). It leaves `.Random.seed`, the options it sets, terra's temporary folder and the run's
objects as they were (also on error), turns `spades.useRequire` off for the call, and writes only under
`outputDir`, a temporary folder it deletes (terra's temporary rasters included). `startTime` may be
`time(sim)` as it is (its unit attribute is dropped). The `fromCohorts` event calls it.

## Tests

`tests/testthat` runs offline: reproducible's shared folder and URLs are blocked
(`helper-isolation.R`) and the conversion tables are small copies of NFI Appendix 2 rows. The tests of
`growFromCohorts()` and of the `fromCohorts` event need Biomass_yieldTables' small simulation and a folder holding Biomass_core;
they skip unless `YCL_SMALLSIM` (the path of Biomass_yieldTables'
`tests/testthat/testdata/smallSimOut.rds`) and `YCL_BIOMASS_CORE` (the folder containing
`Biomass_core/`) are set.
