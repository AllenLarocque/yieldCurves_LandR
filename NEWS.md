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
