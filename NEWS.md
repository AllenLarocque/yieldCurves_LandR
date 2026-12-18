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
