# yieldCurves_LandR 0.3.0

* Behaviour change: with `landrFromCohorts`, more strata (ecoregion x leading species x age class)
  than `nCurveGroups` no longer stops the run. `nCurveGroups` is now a target: the `fromCohorts`
  event counts the strata from the cohorts before growing them and uses `max(nCurveGroups, number of
  strata)` groups, with one warning per event naming both numbers. Before, the event stopped
  after the whole landscape had been grown, possibly decades into a run as new age classes
  appeared. Runs whose strata fit in `nCurveGroups` are unchanged. `groupCurves()` follows the same
  rule (it raises the count with the warning instead of stopping). The new helper `raiseCurveGroups()`
  does the counting.

# yieldCurves_LandR 0.2.3

* Fix: with `landrFromCohorts`, young cohorts are now grown on exactly as the run would grow them.
  The run reclassifies cohort ages every `successionTimestep` years from its start, after that
  year's growth, also in a plan year; the growth sub-simulation starts at the plan year and
  Biomass_core skips the reclassification at a simulation's start, so cohorts younger than
  `successionTimestep + 1` were aged a step late and their biomass differed from the run's from the
  second year. `growFromCohorts()` gains `runStart` (the run's start; default `startTime`, as
  before): when the plan year is a later succession step of the run, the sub-simulation runs its
  first year, applies Biomass_core's own `ageReclassification()` (and `squashCohortAges()` with
  `cohortSquash`), then continues; a plan year off the run's succession step stops, naming both
  times. The `fromCohorts` event passes `runStart = start(sim)`. Grown biomass now equals the run
  continued without seeding or disturbance at every saved year. Old cohorts, the first plan (at the
  run's start) and direct calls without `runStart` are unchanged. With `landrFromCohorts`, init now
  stops, naming both values, when `ws3PeriodLength` is not a multiple of Biomass_core's
  `successionTimestep` (the run's, else the default of the copy the events run), rather than the run
  stopping at its second plan.

# yieldCurves_LandR 0.2.2

* With `existingCurves = "landrMixFromBareGround"` and `regenCurves = "landrMixHeadstart"`, init now
  publishes `regenCurveMap`: each plain bare-ground curve maps to its head-start (`.hs`) twin (same
  lead, species set and ecoregion), so biomass_ws3Harvest regenerates clear-cut stands on the
  head-start curves. A curve without a twin maps to the head-start curve of its first fallback that
  has one, else is left out of the map (it keeps its own curve); one init message gives the counts.
  With `regenCurves = NA` there is still no `regenCurveMap`: defaults are unchanged.
  Known limit: a clear-cut stand regrows on its `.hs` curve within the plan, but at the next plan the
  bare-ground classifier classifies it by its cohorts onto the plain curve at its real age (with
  `landrFromCohorts` regrown pixels stay on the `.hs` curve).

# yieldCurves_LandR 0.2.1

* Fix: a head-start curve's ID now carries the lead species of its plain twin (the table of the same
  `yieldTableIndex`), so `hsCurveID(<plain ID>)` always names the twin. Before, the lead was the
  head-start table's own peak lead, and when the head start changed which species leads, the `.hs`
  curve did not match its plain curve's ID: the from-cohorts `regenCurveMap` and classifier then
  missed the twin and fell back to another curve. The lead in an ID is only a label: the volume
  conversion of a head-start curve still uses its own table's peak lead (`leadFixed`), so volumes are
  unchanged. Runs without a lead change (and without `landrMixHeadstart`) are unchanged.

# yieldCurves_LandR 0.2.0

* Curves from cohorts: `existingCurves = "landrFromCohorts"` is built, with `regenCurves` either
  `"landrMixFromBareGround"` or `"landrMixHeadstart"` (`landrFromCohorts` with `NA` stops at init: a
  from-cohorts curve starts at its stands' current age, so regenerated stands need their own
  curves). New event `fromCohorts`, at the start and every `ws3PeriodLength` years, priority 1: every
  pixel group is grown on from its cohorts in the run's Biomass_core (`growFromCohorts()`, from
  `time(sim)`, with the run's Biomass_core parameters), the grown pixel groups are grouped within
  ecoregion x leading species x age class into at most `nCurveGroups` curves
  (`<lead>|a<age>g<n>|<ecoregion>`, placed at ws3's age class: the members' mean age floored to
  `ws3PeriodLength`), and `yieldCurves` (these and the bare-ground curves),
  `standClassifier` and the new output `regenCurveMap` are re-published. The run's random stream is
  left as found.
* The classifier keeps each pixel's curve by `pixelIndex`; pixels without cohorts at the last event
  get their bare-ground curve (the head-start one with `landrMixHeadstart`). With `landrFromCohorts`
  the fallbacks offer bare-ground curves only.
* New parameters `nCurveGroups` (1000), `ageClassWidth` (10), `ws3PeriodLength` (10), `ws3Horizon`
  (10); `biomassCoreModule`, `horizon` and `saveInterval` are now used (with `landrFromCohorts`).
  Biomass_core is taken from the module path when it is there, else fetched from `biomassCoreModule`
  (with SpaDES.project, checked).
* With `landrFromCohorts`, init stops when `ageClassWidth` is not a multiple of `ws3PeriodLength`,
  when biomass_ws3Harvest's `ws3PeriodLength` differs, and when standInventory_LandR and
  biomass_ws3Harvest do not run in the order build < plan after this event (set biomass_ws3Harvest's
  `planPriority` above `inventoryPriority`, e.g. 2.25); and it checks the Boudewyn keys of every
  species of `cohortData` and of the `species` table. kmeans warnings come as one warning per event,
  naming the strata.
* At the defaults (`landrMixFromBareGround`) runs are unchanged: same curves, classifier and
  fallbacks, no `regenCurveMap`, no new event.

# yieldCurves_LandR 0.1.3

* Fix: `growFromCohorts()` with `startTime = time(sim)` (a number with a unit attribute) ran its
  sub-simulation past its end without stopping; the attribute is now dropped.
* Fix: `growFromCohorts()` at a `startTime` after the run's start failed when given the run's
  Biomass_core parameters: their `growthInitialTime` and `.plotInitialTime` (the run's start) lie
  before the sub-simulation's start. Both are now fixed to `startTime`, and `params` may not name
  them (it stops, naming them; a caller drops them from the run's parameters).

# yieldCurves_LandR 0.1.2

* New function `growFromCohorts()`: grows every pixel group of a running LandR simulation on from
  its current cohorts (ages and biomass as they are) in a sub-simulation of the run's Biomass_core,
  with no seeding and no disturbance, and returns the biomass of each pixel group and species every
  `saveInterval` years up to the horizon. The run's random stream (`.Random.seed`), options and
  objects are left as they were; files are written only to a temporary folder that is deleted
  (terra's temporary rasters included). The run's growth settings are passed through `params`,
  which may not change the fixed growth-only settings (no seeding, no plots, no cache, saving).
  This is the first part of curves from cohorts (`landrFromCohorts`); nothing calls it yet.
* New parameters `biomassCoreModule`, `horizon` and `saveInterval` (defaults `NA`) for curves from
  cohorts. They are not used yet: runs at the defaults are unchanged.

# yieldCurves_LandR 0.1.1

* New outputs `standClassifier` and `curveFallbacks`, for biomass_ws3Harvest through
  standInventory_LandR, as yieldCurves_FEMIC publishes them. The classifier gives each stand the
  curve of its species set (every species with a cohort in its pixel group, as Biomass_yieldTables builds its tables) in its ecoregion,
  read from the cohortData and pixelGroupMap it is called with; a set with no table gets an ID
  that the fallbacks resolve (any plain curve of the same ecoregion by species-set overlap, then the same set in another
  ecoregion). Head-start (`.hs`) curves are never assigned or offered.

# yieldCurves_LandR 0.1.0

* First version: curves from bare ground (`landrMixFromBareGround`) and head-start curves
  (`landrMixHeadstart`) from Biomass_yieldTables' tables, published as `yieldCurves`.
* Volume rules `leadFixed` (default), `leadEachAge`, `perSpecies`.
* `landrFromCohorts` is not built yet.
