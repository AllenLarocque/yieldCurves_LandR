defineModule(sim, list(
  name = "yieldCurves_LandR",
  description = paste(
    "Yield-curve provider for the ws3 harvest planner built on LandR growth: turns the growth",
    "tables of Biomass_yieldTables (Biomass_core grown from bare ground, per ecoregion and species",
    "set) into volume curves with biomassVolumeConversion, and publishes them as the shared",
    "yieldCurves table of integrationSchemas, in the slot of yieldCurves_FEMIC. Curve IDs are",
    "<lead species>|<species set>|<ecoregion>, e.g. Pinu_con|Pice_gla+Pinu_con|3_210 (head-start",
    "curves: set suffixed .hs). Settings: existingCurves / regenCurves choose how the curves are",
    "grown (landrMixFromBareGround, landrMixHeadstart, landrFromCohorts), volumeRule how a mixed",
    "stand's biomass becomes volume. With landrFromCohorts, at each ws3 plan (event fromCohorts) every",
    "pixel group is grown on from its cohorts in the run's Biomass_core, the grown curves are grouped",
    "into nCurveGroups curves <lead>|a<age>g<n>|<ecoregion> (at least one per stratum), and",
    "clear-cut stands regenerate",
    "onto the bare-ground (or head-start) curves (regenCurveMap)."
  ),
  keywords = c("yield curves", "LandR", "Biomass_yieldTables", "Boudewyn", "harvest planning"),
  authors = c(
    person(c("Allen"), "Larocque", role = c("aut", "cre"),
           email = "38874024+AllenLarocque@users.noreply.github.com")
  ),
  childModules = character(0),
  version = list(yieldCurves_LandR = "0.3.0"),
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
                          "\"landrFromCohorts\" (at each ws3 plan, every pixel group grown on from its",
                          "cohorts in the run's Biomass_core, grouped into nCurveGroups curves, more",
                          "if there are more strata; event fromCohorts).")),
    defineParameter("regenCurves", "character", NA_character_, NA, NA,
                    paste("How the curves for regenerating stands are made: NA (default; the",
                          "existing curves serve), \"landrMixFromBareGround\" or \"landrMixHeadstart\"",
                          "(Biomass_yieldTables' head-start tables: serotinous and resprouting",
                          "species grow alone first; their curves get the set suffix .hs).",
                          "Supported pairs with existingCurves: (landrMixFromBareGround, NA),",
                          "(landrMixFromBareGround, landrMixHeadstart), (landrFromCohorts,",
                          "landrMixFromBareGround) and (landrFromCohorts, landrMixHeadstart); any other",
                          "pair stops at init (landrFromCohorts needs regenerated-stand curves). Known limit of",
                          "(landrMixFromBareGround, landrMixHeadstart): a clear-cut stand regrows on its .hs",
                          "curve within the plan, but at the next plan the bare-ground classifier puts it",
                          "back on the plain curve at its real age (landrFromCohorts keeps regrown pixels",
                          "on the .hs curve).")),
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
                    paste("For curves from cohorts (landrFromCohorts): the run's pinned Biomass_core as",
                          "SpaDES.project::getModule() takes it, e.g. \"PredictiveEcology/Biomass_core@<commit>\".",
                          "Used only when no folder of the module path holds Biomass_core (a run that has",
                          "Biomass_core in its module path uses that copy): it is then fetched at init into",
                          "this module's folder, under submodules/. Biomass_core runs as a sub-simulation",
                          "that grows every pixel group on from its cohorts (growFromCohorts()).")),
    defineParameter("horizon", "integer", NA_integer_, 1L, NA,
                    paste("For curves from cohorts: years the pixel groups are grown on at each plan.",
                          "NA (default): ws3Horizon x ws3PeriodLength.")),
    defineParameter("saveInterval", "integer", NA_integer_, 1L, NA,
                    paste("For curves from cohorts: years between the grown states that are kept (the",
                          "horizon is always kept); the curves have a point at each. NA (default):",
                          "ws3PeriodLength.")),
    defineParameter("nCurveGroups", "integer", 1000L, 1L, NA,
                    paste("For curves from cohorts: the target number of curves the grown pixel groups",
                          "are grouped into (allotted to the strata, ecoregion x leading species x age",
                          "class, in proportion to their pixels, at least one each). When there are more",
                          "strata, it is raised to their number at that event, with a warning naming both",
                          "numbers (counted before the growth). The ws3 model also holds the",
                          "regenerated-stand curves.")),
    defineParameter("ageClassWidth", "integer", 10L, 1L, NA,
                    paste("For curves from cohorts: width (years) of the age classes of the strata",
                          "(pixel groups' biomass-weighted mean age); a multiple of ws3PeriodLength (init",
                          "stops otherwise), best equal to it: then every stand of a curve has the age ws3",
                          "reads its start at.")),
    defineParameter("ws3PeriodLength", "integer", 10L, 1L, NA,
                    paste("For curves from cohorts: years between ws3 plans, so between fromCohorts events",
                          "(the first at the start), and ws3's age classes, at which curves are anchored;",
                          "the same value as biomass_ws3Harvest's, e.g. through .globals (init stops if",
                          "biomass_ws3Harvest is in the simulation with another value). With",
                          "landrFromCohorts, a multiple of Biomass_core's successionTimestep (init stops",
                          "otherwise).")),
    defineParameter("ws3Horizon", "integer", 10L, 1L, NA,
                    paste("For curves from cohorts: ws3's horizon in periods, as biomass_ws3Harvest's;",
                          "with ws3PeriodLength, the default growth horizon."))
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
                              "ecoregion of each table is that of the pixels it starts. With landrFromCohorts,",
                              "read again at every fromCohorts event: the cohorts grown on.")),
    expectsInput("pixelGroupMap", "SpatRaster",
                 desc = paste("LandR pixel groups at the start; cells are the pixelIndex of yieldTablesId.",
                              "With landrFromCohorts, read again at every fromCohorts event. The fromCohorts",
                              "event also hands Biomass_core's other inputs (species, speciesEcoregion, ...)",
                              "as the run holds them to its sub-simulation.")),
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
                               "is landrMixHeadstart. With landrFromCohorts, re-published at every",
                               "fromCohorts event: the from-cohorts curves <lead>|a<anchor>g<n>|<ecoregion> (ages",
                               "0 and anchor + t, t = 0, saveInterval, ..., horizon; anchor: the members' mean",
                               "age floored to ws3PeriodLength) and all the bare-ground (and",
                               "head-start) curves.")),
    createsOutput("curveFallbacks", "function",
                  desc = paste("function(curveID, available) (makeBareGroundFallbacks()): candidate curves",
                               "for a curveID that is not among the curves, best first, with attribute",
                               "reason: the plain curves of the same ecoregion by descending species-set",
                               "overlap (reason \"species set\"; ties: same leading species, larger starting",
                               "area), then the same species set in other ecoregions (\"ecoregion\"). Never",
                               "a head-start curve. For integrationSchemas::resolveCurves(fallbacks = ).",
                               "With landrFromCohorts, only bare-ground curves are offered, and a",
                               "from-cohorts ID has no candidates.")),
    createsOutput("standClassifier", "function",
                  desc = paste("standClassifier(standInventory, cohortData, pixelGroupMap) for",
                               "standInventory_LandR (makeBareGroundClassifier()): fills stratum and curveID",
                               "(the same value) with the curve of each pixel's species set and ecoregion",
                               "(<lead>|<set>|<ecoregion>), taken from the cohortData and pixelGroupMap it is",
                               "given; NA for a pixel without leadingSpecies or age. Assigns plain curve IDs",
                               "only, never head-start (.hs) ones. With landrFromCohorts",
                               "(makeFromCohortsClassifier()): the curve each pixel (pixelIndex) had at the",
                               "last fromCohorts event; a pixel that had no cohorts then gets its bare-ground",
                               "curve (its .hs curve with regenCurves = landrMixHeadstart).")),
    createsOutput("regenCurveMap", "data.table",
                  desc = paste("With landrFromCohorts, or landrMixFromBareGround with regenCurves =",
                               "landrMixHeadstart (else not made). With the latter, made at init: each plain",
                               "bare-ground curve maps to its head-start (.hs) twin, else to the .hs curve of",
                               "its first fallback that has one; a curve with neither is left out and keeps",
                               "its own curve. Known limit of the latter: a clear-cut stand regrows on the .hs",
                               "curve within the plan, but at the next plan the bare-ground classifier puts it",
                               "back on the plain curve at its real age (landrFromCohorts keeps regrown pixels",
                               "on the .hs curve). With landrFromCohorts: data.table(curveID,",
                               "regenCurveID), one row per from-cohorts curve, for biomass_ws3Harvest: the",
                               "curve its clear-cut stands regenerate onto, the bare-ground curve of the",
                               "ecoregion and species set holding most of its pixels (its first fallback",
                               "when that set has no table; .hs with regenCurves = landrMixHeadstart).",
                               "Re-published at every fromCohorts event."))
  )
))

doEvent.yieldCurves_LandR <- function(sim, eventTime, eventType) {
  switch(
    eventType,
    init = {
      sim <- InitLandRCurves(sim)
      if (identical(P(sim)$existingCurves, "landrFromCohorts"))
        ## priority 1: before standInventory_LandR's build and biomass_ws3Harvest's ws3Plan, whose
        ## order init checks (checkFromCohortsSchedule())
        sim <- scheduleEvent(sim, start(sim), "yieldCurves_LandR", "fromCohorts", eventPriority = 1)
    },
    fromCohorts = {
      ## the run's random stream is left as found (SpaDES.core::inputObjects() draws from it)
      sim <- keepRandomSeed(FromCohortsEvent(sim))
      sim <- scheduleEvent(sim, time(sim) + P(sim)$ws3PeriodLength, "yieldCurves_LandR", "fromCohorts",
                           eventPriority = 1)
    },
    warning(noEventWarning(sim))
  )
  return(invisible(sim))
}

InitLandRCurves <- function(sim) {
  cfg <- checkCurveSettings(P(sim)$existingCurves, P(sim)$regenCurves)
  checkVolumeRule(P(sim)$volumeRule)
  fromCohorts <- identical(P(sim)$existingCurves, "landrFromCohorts")
  if (fromCohorts) {
    checkFromCohortsSettings(P(sim))
    checkFromCohortsSchedule(P(sim), unlist(SpaDES.core::modules(sim)), params(sim))
  }
  for (nm in c("yieldTablesCumulative", "yieldTablesId", "cohortData", "pixelGroupMap"))
    if (is.null(sim[[nm]])) stop("yieldCurves_LandR: the input ", nm, " is needed at init", call. = FALSE)
  if (cfg$headstart && is.null(sim$yieldTablesCumulativeHeadstart))
    stop("yieldCurves_LandR: regenCurves = \"landrMixHeadstart\" needs the input ",
         "yieldTablesCumulativeHeadstart (Biomass_yieldTables with headstartYears > 0)", call. = FALSE)

  keysArgs <- list(jurisdiction = P(sim)$boudewynJurisdiction, ecozone = P(sim)$boudewynEcozone)
  species <- sort(unique(as.character(c(sim$yieldTablesCumulative$speciesCode,
                                        if (cfg$headstart) sim$yieldTablesCumulativeHeadstart$speciesCode,
                                        if (fromCohorts) c(as.character(sim$cohortData$speciesCode),
                                                           as.character(sim$species$speciesCode))))))
  # fail before any table is fetched: every species needs Boudewyn keys (stops naming those without)
  biomassVolumeConversion::boudewynKeys(species, jurisdiction = keysArgs$jurisdiction,
                                        ecozone = keysArgs$ecozone)
  if (cfg$headstart) checkHeadstartTables(sim$yieldTablesCumulativeHeadstart, sim$yieldTablesCumulative)

  method <- biomassVolumeConversion::merchVolumeMethod(P(sim)$volumeConversion)
  tables <- volumeTablesOf(sim)

  ecoregionOf <- tableEcoregion(sim$yieldTablesId, sim$pixelGroupMap, sim$cohortData)
  source <- paste("yieldCurves_LandR", as.character(moduleVersion(currentModule(sim), sim = sim)))
  one <- function(yt, headstart)
    bareGroundCurves(yt, ecoregionOf, P(sim)$volumeRule, keysArgs, method, tables,
                     as.integer(P(sim)$minMerchAge), headstart = headstart, source = source,
                     plainTables = if (headstart) sim$yieldTablesCumulative)
  curves <- list(one(sim$yieldTablesCumulative, FALSE))
  if (cfg$headstart) curves <- c(curves, list(one(sim$yieldTablesCumulativeHeadstart, TRUE)))
  sim$yieldCurves <- data.table::rbindlist(curves)
  integrationSchemas::validateYieldCurves(sim$yieldCurves)

  # the classifier and fallbacks: plain curves only (head-start curves are for regenerated stands)
  allIDs <- unique(sim$yieldCurves$curveID)
  plain <- allIDs[!parseBareGroundID(allIDs)$headstart]
  area <- bareGroundCurveArea(plain, sim$yieldTablesId, sim$yieldTablesCumulative, ecoregionOf)
  sim$curveFallbacks <- makeBareGroundFallbacks(area)
  if (cfg$headstart && !fromCohorts) {
    sim$regenCurveMap <- bareGroundRegenMap(plain, allIDs, sim$curveFallbacks)
    twin <- sum(sim$regenCurveMap$regenCurveID == hsCurveID(sim$regenCurveMap$curveID))
    message("yieldCurves_LandR: regenCurveMap: ", nrow(sim$regenCurveMap), " of ", length(plain),
            " plain curves; ", twin, " to their head-start twin, ", nrow(sim$regenCurveMap) - twin,
            " to the head-start curve of a fallback, ", length(plain) - nrow(sim$regenCurveMap),
            " left out (no head-start curve)")
  }
  ## init runs at priority 1 (.first()), before standInventory_LandR's first build
  if (!fromCohorts) {
    sim$standClassifier <- makeBareGroundClassifier(plain)
    return(invisible(sim))
  }
  ## curves from cohorts: the bare-ground curves are kept for the fromCohorts events (regenerated
  ## stands); until the first event (at the start, priority 1) every stand has its bare-ground curve
  mod$bareCurves <- data.table::copy(sim$yieldCurves)
  mod$bareFallbacks <- sim$curveFallbacks
  mod$biomassCorePath <- keepRandomSeed(biomassCorePath(modulePath(sim), P(sim)$biomassCoreModule,
                                                        moduleDir(modulePath(sim), currentModule(sim))))
  ## the run's Biomass_core successionTimestep (params(sim) holds every Biomass_core parameter when
  ## it is in the simulation), else the default of the copy the events will run
  step <- params(sim)$Biomass_core$successionTimestep
  if (is.null(step)) {
    bcDefaults <- keepRandomSeed(SpaDES.core::moduleParams("Biomass_core", mod$biomassCorePath))
    step <- unlist(bcDefaults$default[bcDefaults$paramName == "successionTimestep"])
  }
  checkSuccessionStep(P(sim)$ws3PeriodLength, step)
  mod$classifier <- makeFromCohortsClassifier(allIDs, cfg$headstart, mod$bareFallbacks)
  sim$standClassifier <- mod$classifier
  sim$curveFallbacks <- makeFromCohortsFallbacks(mod$bareFallbacks, allIDs)
  invisible(sim)
}

# The fromCohorts event (landrFromCohorts): grow every pixel group on from its cohorts in the run's
# Biomass_core, group the grown curves, publish the curves, the classifier's pixel assignment and
# regenCurveMap. Called through keepRandomSeed(): the run's random stream is left as found.
FromCohortsEvent <- function(sim) {
  t0 <- Sys.time()
  horizon <- if (is.na(P(sim)$horizon)) P(sim)$ws3Horizon * P(sim)$ws3PeriodLength else P(sim)$horizon
  saveInterval <- if (is.na(P(sim)$saveInterval)) P(sim)$ws3PeriodLength else P(sim)$saveInterval
  bcPath <- mod$biomassCorePath
  bcInputs <- SpaDES.core::inputObjects(module = "Biomass_core", path = bcPath)$Biomass_core$objectName
  objs <- mget(intersect(bcInputs, ls(envir(sim))), envir = envir(sim))
  ## the run's Biomass_core settings (its growth model), without the ones growFromCohorts() fixes
  bcParams <- params(sim)$Biomass_core
  if (is.null(bcParams)) bcParams <- list()
  bcParams <- bcParams[setdiff(names(bcParams), growFromCohortsReserved())]
  ## the strata, from the cohorts before the growth: nCurveGroups is raised to their number (one
  ## warning) now rather than after the slow growth
  info <- pixelGroupStrata(sim$cohortData, sim$pixelGroupMap, P(sim)$ageClassWidth)
  nGroups <- raiseCurveGroups(info$stratum, P(sim)$nCurveGroups)
  grown <- growFromCohorts(objs, sim$cohortData, sim$pixelGroupMap, horizon = horizon,
                           saveInterval = saveInterval, modulePath = bcPath, startTime = time(sim),
                           runStart = start(sim), params = bcParams)
  groups <- groupCurves(grown, info[, list(pixelGroup, stratum, nPixels)], nGroups)
  ids <- groupCurveIDs(groups, info, P(sim)$ws3PeriodLength)
  source <- paste("yieldCurves_LandR", as.character(moduleVersion(currentModule(sim), sim = sim)))
  fc <- fromCohortsCurves(grown, groups, info, P(sim)$ws3PeriodLength, P(sim)$volumeRule,
                          list(jurisdiction = P(sim)$boudewynJurisdiction, ecozone = P(sim)$boudewynEcozone),
                          biomassVolumeConversion::merchVolumeMethod(P(sim)$volumeConversion),
                          volumeTablesOf(sim), as.integer(P(sim)$minMerchAge), source = source)
  sim$yieldCurves <- data.table::rbindlist(list(fc, mod$bareCurves), use.names = TRUE)
  integrationSchemas::validateYieldCurves(sim$yieldCurves)

  ## each pixel's curve, by pixelIndex (pixel groups are renumbered every year)
  pgCurve <- groups[ids, on = "group", list(pixelGroup, curveID = i.curveID)]
  pgCurve[info, on = "pixelGroup", nPixels := i.nPixels]
  pg <- terra::values(sim$pixelGroupMap, mat = FALSE)
  px <- which(!is.na(pg) & pg %in% pgCurve$pixelGroup)
  setClassifierAssignment(mod$classifier, px, pgCurve$curveID[match(pg[px], pgCurve$pixelGroup)],
                          terra::ncell(sim$pixelGroupMap))
  sim$standClassifier <- mod$classifier

  bareIDs <- unique(mod$bareCurves$curveID)
  plain <- bareIDs[!parseBareGroundID(bareIDs)$headstart]
  keys <- bareGroundKeys(sim$cohortData[sim$cohortData$pixelGroup %in% info$pixelGroup], plain)
  sim$regenCurveMap <- regenMap(pgCurve, keys, bareIDs, P(sim)$regenCurves, mod$bareFallbacks)
  message("yieldCurves_LandR: year ", time(sim), ": ", nrow(ids), " curves from ", nrow(info),
          " pixel groups grown ", horizon, " years (", format(round(difftime(Sys.time(), t0, units = "secs"))), ")")
  invisible(sim)
}

# volumeTablesOf(): the conversion tables: the volumeTables input, else fetched with prepInputs()
# into inputPath(sim) (biomassVolumeConversion::merchVolumeTables()); with landrFromCohorts they are
# kept for the fromCohorts events.
volumeTablesOf <- function(sim) {
  if (!is.null(sim$volumeTables)) return(sim$volumeTables)
  if (!is.null(mod$volumeTables)) return(mod$volumeTables)
  method <- biomassVolumeConversion::merchVolumeMethod(P(sim)$volumeConversion)
  tables <- biomassVolumeConversion::merchVolumeTables(methods = list(method), dir = inputPath(sim))
  if (identical(P(sim)$existingCurves, "landrFromCohorts")) mod$volumeTables <- tables
  tables
}
