defineModule(sim, list(
  name = "yieldCurves_LandR",
  description = paste(
    "Yield-curve provider for the ws3 harvest planner built on LandR growth: turns the growth",
    "tables of Biomass_yieldTables (Biomass_core grown from bare ground, per ecoregion and species",
    "set) into volume curves with biomassVolumeConversion, and publishes them as the shared",
    "yieldCurves table of integrationSchemas, in the slot of yieldCurves_FEMIC. Curve IDs are",
    "<lead species>|<species set>|<ecoregion>, e.g. Pinu_con|Pice_gla+Pinu_con|3_210 (head-start",
    "curves: set suffixed .hs). Settings: existingCurves / regenCurves choose how the curves are",
    "grown (landrMixFromBareGround, landrMixHeadstart; landrFromCohorts is not built yet),",
    "volumeRule how a mixed stand's biomass becomes volume."
  ),
  keywords = c("yield curves", "LandR", "Biomass_yieldTables", "Boudewyn", "harvest planning"),
  authors = c(
    person(c("Allen"), "Larocque", role = c("aut", "cre"),
           email = "38874024+AllenLarocque@users.noreply.github.com")
  ),
  childModules = character(0),
  version = list(yieldCurves_LandR = "0.1.2"),
  spatialExtent = terra::ext(rep(0, 4)),
  timeframe = as.POSIXlt(c(NA, NA)),
  timeunit = "year",
  citation = list(),
  documentation = list("README.md", "NEWS.md"),
  reqdPkgs = list("data.table", "reproducible", "SpaDES.core", "terra",
                  "AllenLarocque/biomassVolumeConversion@d4736d45cdf7cd9446ff5daca5a2db9f6ac9818e (>= 0.1.1)",
                  "AllenLarocque/integrationSchemas@10e542c34c326820d4dd20d374f117730c82744a (>= 0.5.0)"),
  parameters = bindrows(
    defineParameter("existingCurves", "character", "landrMixFromBareGround", NA, NA,
                    paste("How the curves for the stands that exist are made: \"landrMixFromBareGround\"",
                          "(default; Biomass_yieldTables' tables, all species from bare ground) or",
                          "\"landrFromCohorts\" (not built yet: init stops).")),
    defineParameter("regenCurves", "character", NA_character_, NA, NA,
                    paste("How the curves for regenerating stands are made: NA (default; the",
                          "existing curves serve), \"landrMixFromBareGround\" or \"landrMixHeadstart\"",
                          "(Biomass_yieldTables' head-start tables: serotinous and resprouting",
                          "species grow alone first; their curves get the set suffix .hs).",
                          "Supported pairs with existingCurves: (landrMixFromBareGround, NA) and",
                          "(landrMixFromBareGround, landrMixHeadstart); any other pair stops at init.")),
    defineParameter("volumeRule", "character", "leadFixed", NA, NA,
                    paste("How a mixed stand's biomass becomes volume: \"leadFixed\" (default; the",
                          "total biomass is converted with the Boudewyn keys of one leading species per",
                          "curve, the species with most biomass at the curve's peak total biomass),",
                          "\"leadEachAge\" (the species with most biomass at each age), \"perSpecies\"",
                          "(each species' biomass converted with its own keys, volumes summed; for",
                          "comparison).")),
    defineParameter("volumeConversion", "character", "boudewynSplit", NA, NA,
                    paste("A biomassVolumeConversion method name (merchVolumeMethods()) with direction",
                          "toVolume.")),
    defineParameter("boudewynJurisdiction", "character", "BC", NA, NA,
                    "Boudewyn jurisdiction (juris_id) of the species keys."),
    defineParameter("boudewynEcozone", "integer", NA_integer_, NA, NA,
                    paste("Boudewyn ecozone of the species keys; NA (default) uses each species'",
                          "ecozone_default of the lookup.")),
    defineParameter("minMerchAge", "integer", 15L, 0L, NA,
                    "Age below which stands have no merchantable volume (passed to merchVolume())."),
    defineParameter("biomassCoreModule", "character", NA_character_, NA, NA,
                    paste("For curves from cohorts (landrFromCohorts, not built yet): the run's pinned",
                          "Biomass_core as SpaDES.project::getModule() takes it, e.g.",
                          "\"PredictiveEcology/Biomass_core@<commit>\"; it is fetched into this module's",
                          "folder, under submodules/, and run as a sub-simulation that grows every pixel",
                          "group on from its cohorts (growFromCohorts()). Not used yet.")),
    defineParameter("horizon", "integer", NA_integer_, 1L, NA,
                    paste("For curves from cohorts (not built yet): years the pixel groups are grown on.",
                          "NA (default): ws3Horizon x ws3PeriodLength of .globals. Not used yet.")),
    defineParameter("saveInterval", "integer", NA_integer_, 1L, NA,
                    paste("For curves from cohorts (not built yet): years between the grown states that",
                          "are kept (the horizon is always kept). NA (default): ws3PeriodLength of",
                          ".globals. Not used yet."))
  ),
  inputObjects = bindrows(
    expectsInput("yieldTablesCumulative", "data.table",
                 desc = paste("Biomass_yieldTables' growth tables: yieldTableIndex, speciesCode, age,",
                              "biomass (g/m2), one table per ecoregion x species set, age 0 included.")),
    expectsInput("yieldTablesCumulativeHeadstart", "data.table",
                 desc = paste("Optional (needed when regenCurves is landrMixHeadstart): the head-start",
                              "version of yieldTablesCumulative, with the same yieldTableIndex values.")),
    expectsInput("yieldTablesId", "data.table",
                 desc = "pixelIndex (cell of pixelGroupMap) and yieldTableIndex, from Biomass_yieldTables."),
    expectsInput("cohortData", "data.table",
                 desc = paste("LandR cohorts (pixelGroup, ecoregionGroup, ...) at the start: the",
                              "ecoregion of each table is that of the pixels it starts.")),
    expectsInput("pixelGroupMap", "SpatRaster",
                 desc = "LandR pixel groups at the start; cells are the pixelIndex of yieldTablesId."),
    expectsInput("volumeTables", "list",
                 desc = paste("Optional: the parameter tables of the volumeConversion method, as",
                              "biomassVolumeConversion::merchVolumeTables() returns them. NULL (default)",
                              "loads them there with prepInputs() into inputPath(sim)."))
  ),
  outputObjects = bindrows(
    createsOutput("yieldCurves", "data.table",
                  desc = paste("Yield curves (integrationSchemas::yieldCurvesColumns()): one row per",
                               "curve and age 0..max, curveID <lead>|<set>|<ecoregion>, volume (m3/ha)",
                               "from the biomass of the whole stand (Mg/ha, column biomass) by",
                               "volumeRule; head-start curves (set suffix .hs) added when regenCurves",
                               "is landrMixHeadstart.")),
    createsOutput("curveFallbacks", "function",
                  desc = paste("function(curveID, available) (makeBareGroundFallbacks()): candidate curves",
                               "for a curveID that is not among the curves, best first, with attribute",
                               "reason: the plain curves of the same ecoregion by descending species-set",
                               "overlap (reason \"species set\"; ties: same leading species, larger starting",
                               "area), then the same species set in other ecoregions (\"ecoregion\"). Never",
                               "a head-start curve. For integrationSchemas::resolveCurves(fallbacks = ).")),
    createsOutput("standClassifier", "function",
                  desc = paste("standClassifier(standInventory, cohortData, pixelGroupMap) for",
                               "standInventory_LandR (makeBareGroundClassifier()): fills stratum and curveID",
                               "(the same value) with the curve of each pixel's species set and ecoregion",
                               "(<lead>|<set>|<ecoregion>), taken from the cohortData and pixelGroupMap it is",
                               "given; NA for a pixel without leadingSpecies or age. Assigns plain curve IDs",
                               "only, never head-start (.hs) ones."))
  )
))

doEvent.yieldCurves_LandR <- function(sim, eventTime, eventType) {
  switch(
    eventType,
    init = {
      sim <- InitLandRCurves(sim)
    },
    warning(noEventWarning(sim))
  )
  return(invisible(sim))
}

InitLandRCurves <- function(sim) {
  cfg <- checkCurveSettings(P(sim)$existingCurves, P(sim)$regenCurves)
  checkVolumeRule(P(sim)$volumeRule)
  for (nm in c("yieldTablesCumulative", "yieldTablesId", "cohortData", "pixelGroupMap"))
    if (is.null(sim[[nm]])) stop("yieldCurves_LandR: the input ", nm, " is needed at init", call. = FALSE)
  if (cfg$headstart && is.null(sim$yieldTablesCumulativeHeadstart))
    stop("yieldCurves_LandR: regenCurves = \"landrMixHeadstart\" needs the input ",
         "yieldTablesCumulativeHeadstart (Biomass_yieldTables with headstartYears > 0)", call. = FALSE)

  keysArgs <- list(jurisdiction = P(sim)$boudewynJurisdiction, ecozone = P(sim)$boudewynEcozone)
  species <- sort(unique(as.character(c(sim$yieldTablesCumulative$speciesCode,
                                        if (cfg$headstart) sim$yieldTablesCumulativeHeadstart$speciesCode))))
  # fail before any table is fetched: every species needs Boudewyn keys (stops naming those without)
  biomassVolumeConversion::boudewynKeys(species, jurisdiction = keysArgs$jurisdiction,
                                        ecozone = keysArgs$ecozone)
  if (cfg$headstart) checkHeadstartTables(sim$yieldTablesCumulativeHeadstart, sim$yieldTablesCumulative)

  method <- biomassVolumeConversion::merchVolumeMethod(P(sim)$volumeConversion)
  tables <- sim$volumeTables
  if (is.null(tables))
    tables <- biomassVolumeConversion::merchVolumeTables(methods = list(method), dir = inputPath(sim))

  ecoregionOf <- tableEcoregion(sim$yieldTablesId, sim$pixelGroupMap, sim$cohortData)
  source <- paste("yieldCurves_LandR", as.character(moduleVersion(currentModule(sim), sim = sim)))
  one <- function(yt, headstart)
    bareGroundCurves(yt, ecoregionOf, P(sim)$volumeRule, keysArgs, method, tables,
                     as.integer(P(sim)$minMerchAge), headstart = headstart, source = source)
  curves <- list(one(sim$yieldTablesCumulative, FALSE))
  if (cfg$headstart) curves <- c(curves, list(one(sim$yieldTablesCumulativeHeadstart, TRUE)))
  sim$yieldCurves <- data.table::rbindlist(curves)
  integrationSchemas::validateYieldCurves(sim$yieldCurves)

  # the classifier and fallbacks: plain curves only (head-start curves are for regenerated stands)
  allIDs <- unique(sim$yieldCurves$curveID)
  plain <- allIDs[!parseBareGroundID(allIDs)$headstart]
  area <- bareGroundCurveArea(plain, sim$yieldTablesId, sim$yieldTablesCumulative, ecoregionOf)
  sim$curveFallbacks <- makeBareGroundFallbacks(area)
  ## init runs at priority 1 (.first()), before standInventory_LandR's first build
  sim$standClassifier <- makeBareGroundClassifier(plain)
  invisible(sim)
}
