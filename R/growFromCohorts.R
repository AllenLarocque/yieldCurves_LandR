# Grow every pixel group of a running LandR simulation on from its current cohorts, in a
# Biomass_core sub-simulation without seeding or disturbance, over the ws3 planning horizon.

#' Grow pixel groups on from their cohorts with Biomass_core
#'
#' Runs Biomass_core (the run's pinned copy, found in `modulePath`) as a sub-simulation from the
#' given cohorts as they are (ages and biomass unchanged), with `seedingAlgorithm = "noSeeding"`
#' and nothing else scheduled, and reads back `cohortData` every `saveInterval` years.
#'
#' The run is left as it was: `.Random.seed` is restored (removed if it did not exist), also on
#' error; the options the sub-simulation sets are restored; the data.tables of `objects` are copied
#' before Biomass_core sees them (it changes some by reference). Files are written only under
#' `outputDir` (all simInit paths and reproducible's cache, temporary and input folders point
#' there, and so does terra's temporary folder), which is deleted on exit. No cache is used;
#' `spades.useRequire` and `Require.install` are off during the call (the run has loaded the
#' packages). The options and terra's temporary folder are restored on exit.
#'
#' Biomass_core's own parameters are its defaults unless given in `params`: the caller should pass
#' every Biomass_core parameter of the run that affects growth (e.g. `successionTimestep`,
#' `sppEquivCol`, `growthAndMortalityDrivers`, `minCohortBiomass`, `initialB`,
#' `cohortDefinitionCols`), e.g. the run's `P(sim, module = "Biomass_core")` without the fixed
#' ones below, or the grown biomass follows a different growth model than the run.
#'
#' @param objects named list: the run's objects that Biomass_core expects (the names of
#'   `SpaDES.core::inputObjects(module = "Biomass_core", path = modulePath)` found in
#'   `envir(sim)`).
#' @param cohortData,pixelGroupMap the cohorts and pixel groups to grow from (they replace those
#'   of `objects`).
#' @param horizon integer > 0: years to grow.
#' @param saveInterval integer > 0: years between saved states; `horizon` is always saved.
#' @param modulePath the folder holding `Biomass_core/`.
#' @param outputDir a folder that does not exist yet; created, and deleted on exit.
#' @param startTime the sub-simulation's start time (default 0). Biomass_core takes the
#'   `speciesEcoregion` traits of the latest `year` at or before the current time, so a caller
#'   whose traits change over time passes the run's `time(sim)`. The sub-simulation also has its
#'   own succession clock, started at `startTime` (cohort age reclassification at
#'   `startTime + successionTimestep`); see `runStart` for the reclassification the run itself
#'   makes at `startTime`. `time(sim)` may be passed as it is (its unit attribute is dropped).
#' @param runStart the start of the run whose cohorts these are (`start(sim)`; default
#'   `startTime`, i.e. a run starting now). Biomass_core reclassifies cohort ages every
#'   `successionTimestep` years from its start (priority 7, after that year's growth, priority 6),
#'   but not at its start. When `startTime` is later than `runStart`, the run reclassifies at
#'   `startTime` too, after the caller's event (the fromCohorts event, priority 1): the
#'   sub-simulation then runs its first year (the save of `t = 0`, Dispersal, mortalityAndGrowth),
#'   applies Biomass_core's own `ageReclassification()` (and `squashCohortAges()` when
#'   `cohortSquash` is set) as the run's `cohortAgeReclassification` event does, and continues to
#'   the horizon; young cohorts then grow exactly as in the run continued without seeding or
#'   disturbance. `startTime - runStart` must be a multiple of `successionTimestep` (the run's
#'   succession step; else the call stops, naming both times). With `successionTimestep = 1`
#'   Biomass_core never reclassifies. The run's `lastReg` is not carried over (Biomass_core's
#'   init sets it to 0): it is read only by `calculateSumB()`, at `lastReg + successionTimestep - 2`,
#'   and without seeding it never changes; at a step-aligned `startTime` the run's `lastReg` is
#'   0 or at most `startTime - successionTimestep`, so that year is never reached after
#'   `startTime` in either case.
#' @param params named list of further Biomass_core parameters (the run's; see above). It may not
#'   name the fixed settings `seedingAlgorithm` ("noSeeding"), `vegLeadingProportion` (0),
#'   `calcSummaryBGM` (NULL), `.plots` (NULL), `.useParallel` (1), `.useCache` (FALSE),
#'   `growthInitialTime` and `.plotInitialTime` (`startTime`), `.saveInitialTime` or `.saveInterval`:
#'   the call stops, naming them. A caller passing the run's parameters drops these names first
#'   (the run's `growthInitialTime` and `.plotInitialTime` are its own start, before a later
#'   `startTime`).
#' @return data.table(pixelGroup, t, speciesCode (character), B): biomass (g/m2) summed over the
#'   cohorts of each species, `t` years from the start (0, saveInterval, ..., horizon). Every
#'   (pixelGroup, speciesCode) of `t = 0` has a row at every `t`; B is 0 once its cohorts have died.
growFromCohorts <- function(objects, cohortData, pixelGroupMap, horizon, saveInterval, modulePath,
                            outputDir = tempfile("growFromCohorts_"), startTime = 0,
                            params = list(), runStart = startTime) {
  isCount <- function(x) length(x) == 1L && is.numeric(x) && !is.na(x) && x >= 1 && x == round(x)
  if (!isCount(horizon))
    stop("growFromCohorts: horizon must be a whole number of years >= 1, not ",
         format(horizon), call. = FALSE)
  if (!isCount(saveInterval))
    stop("growFromCohorts: saveInterval must be a whole number of years >= 1, not ",
         format(saveInterval), call. = FALSE)
  horizon <- as.integer(horizon)
  saveInterval <- as.integer(saveInterval)
  ## settings that make this a growth-only run; params may not change them
  fixed <- list(seedingAlgorithm = "noSeeding", vegLeadingProportion = 0, calcSummaryBGM = NULL,
                .plots = NULL, .useParallel = 1, .useCache = FALSE)
  reserved <- growFromCohortsReserved()
  if (!is.list(params) || (length(params) && is.null(names(params))))
    stop("growFromCohorts: params must be a named list of Biomass_core parameters", call. = FALSE)
  clash <- intersect(names(params), reserved)
  if (length(clash))
    stop("growFromCohorts: params may not set ", paste(clash, collapse = ", "),
         " (fixed for a growth-only sub-simulation)", call. = FALSE)
  if (file.exists(outputDir))
    stop("growFromCohorts: outputDir ", outputDir, " exists already", call. = FALSE)

  if (length(startTime) != 1L || !is.numeric(startTime) || !is.finite(startTime))
    stop("growFromCohorts: startTime must be a single finite number", call. = FALSE)
  ## a bare number: time(sim) carries a unit attribute, with which the sub-simulation's times are
  ## not read as years and it does not stop at its end
  startTime <- as.numeric(startTime)
  if (length(runStart) != 1L || !is.numeric(runStart) || !is.finite(runStart))
    stop("growFromCohorts: runStart must be a single finite number", call. = FALSE)
  runStart <- as.numeric(runStart)
  if (runStart > startTime)
    stop("growFromCohorts: runStart (", runStart, ") is after startTime (", startTime, ")",
         call. = FALSE)
  force(objects); force(cohortData); force(pixelGroupMap)
  loadNamespace("SpaDES.core")  # its .onLoad sets the spades.* options that are saved below

  ## the run's random stream: put back as found, also on error
  genv <- globalenv()
  hadSeed <- exists(".Random.seed", envir = genv, inherits = FALSE)
  if (hadSeed) oldSeed <- get(".Random.seed", envir = genv, inherits = FALSE)
  on.exit({
    if (hadSeed) assign(".Random.seed", oldSeed, envir = genv)
    else if (exists(".Random.seed", envir = genv, inherits = FALSE)) rm(".Random.seed", envir = genv)
  }, add = TRUE)

  dir.create(outputDir, recursive = TRUE)
  on.exit(unlink(outputDir, recursive = TRUE), add = TRUE)
  under <- function(x) file.path(outputDir, x)
  oldOpts <- options(LandR.assertions = FALSE,
                     spades.useRequire = FALSE,     # the run has loaded Biomass_core's packages
                     Require.install = FALSE,
                     spades.saveSimOnExit = FALSE,  # do not keep the sub-simulation in memory
                     reproducible.useCache = FALSE,
                     reproducible.inputPaths = NULL,
                     reproducible.destinationPathShared = NULL,
                     reproducible.cachePath = under("cache"),
                     reproducible.tempPath = under("tmp"))
  ## simInit() sets the spades.*Path options to its paths; keep the run's
  pathOpts <- c("spades.cachePath", "spades.inputPath", "spades.outputPath", "spades.modulePath",
                "spades.scratchPath")
  oldOpts <- c(oldOpts, stats::setNames(lapply(pathOpts, getOption), pathOpts))
  on.exit(options(oldOpts), add = TRUE)
  ## terra's temporary rasters (written when rasters spill to disk) go under outputDir too
  terraDir <- under("terra")
  dir.create(terraDir)
  oldTerraDir <- terra::terraOptions(print = FALSE)$tempdir
  terra::terraOptions(tempdir = terraDir)
  on.exit(terra::terraOptions(tempdir = oldTerraDir), add = TRUE)

  objects <- lapply(objects, function(x) if (is.data.frame(x)) data.table::copy(x) else x)
  objects$cohortData <- data.table::copy(cohortData)
  objects$pixelGroupMap <- terra::deepcopy(pixelGroupMap)  # Biomass_core writes 0s into its map

  saveTimes <- unique(c(seq(0L, horizon, by = saveInterval), horizon))
  ## growth (and Biomass_core's first map event, scheduled even without plots) starts at the
  ## sub-simulation's start: the run's growthInitialTime and .plotInitialTime default to the run's
  ## start(sim), which at a later startTime lies before this start (scheduling then fails)
  bcParams <- c(params, fixed, list(growthInitialTime = startTime, .plotInitialTime = startTime))
  sim <- SpaDES.core::simInit(
    times = list(start = startTime, end = startTime),
    modules = "Biomass_core",
    params = list(Biomass_core = bcParams),
    paths = list(modulePath = modulePath, inputPath = under("inputs"), outputPath = under("outputs"),
                 cachePath = under("cache"), scratchPath = under("scratch"),
                 rasterPath = under("raster"), terraPath = terraDir),
    objects = objects,
    outputs = data.frame(objectName = "cohortData", saveTime = startTime + saveTimes,
                         eventPriority = 1, stringsAsFactors = FALSE))
  ## the run's succession step: when the run reclassifies cohort ages at startTime (after its
  ## growth that year), so does the sub-simulation, between its first and its later years
  bcP <- SpaDES.core::P(sim, module = "Biomass_core")
  step <- bcP$successionTimestep
  reclassify <- step != 1 && startTime > runStart
  if (reclassify && !isTRUE(all.equal((startTime - runStart) %% step, 0)))
    stop("growFromCohorts: startTime ", startTime, " is not on the run's succession step: ",
         "startTime - runStart (", runStart, ") must be a multiple of successionTimestep (", step,
         ")", call. = FALSE)
  ## the first year: t = 0 is saved (priority 1) before the year's growth
  sim <- SpaDES.core::spades(sim, debug = FALSE)
  if (reclassify) {
    ## Biomass_core's own functions, as its cohortAgeReclassification event applies them (that
    ## event skips the sub-simulation's start). SpaDES.core keeps a module's R/ functions in the
    ## simList's module environment, sim$.mods$<module>, and exports no accessor for it; this is
    ## how the pinned module's code is reached without copying it.
    fns <- sim$.mods$Biomass_core
    sim$cohortData <- fns$ageReclassification(
      cohortData = sim$cohortData, successionTimestep = step, stage = "mainSimulation",
      byGroups = bcP$cohortDefinitionCols)
    ## (a Biomass_core without the cohortSquash parameter has no squashing either)
    if (!is.null(bcP$cohortSquash) && !anyNA(bcP$cohortSquash))
      sim$cohortData <- fns$squashCohortAges(
        cohortData = sim$cohortData, squashInterval = bcP$cohortSquash[1],
        successionTimestep = step, bandWidth = bcP$cohortSquash[-1],
        byGroups = bcP$cohortDefinitionCols)
  }
  SpaDES.core::end(sim) <- startTime + horizon
  sim <- SpaDES.core::spades(sim, debug = FALSE)
  saved <- SpaDES.core::outputs(sim)
  rm(list = ls(SpaDES.core::envir(sim), all.names = TRUE), envir = SpaDES.core::envir(sim))
  saved <- saved[saved$saved %in% TRUE, , drop = FALSE]
  if (!setequal(saved$saveTime - startTime, saveTimes))
    stop("growFromCohorts: Biomass_core did not save cohortData at every t (",
         paste(saveTimes, collapse = ", "), ")", call. = FALSE)

  grown <- data.table::rbindlist(lapply(seq_len(nrow(saved)), function(i) {
    cd <- readRDS(saved$file[i])
    cd[, list(t = as.integer(round(saved$saveTime[i] - startTime)), B = sum(B)),
       by = list(pixelGroup, speciesCode = as.character(speciesCode))]
  }))
  ## every (pixelGroup, species) of t = 0 at every t; B = 0 once its cohorts have died
  start <- unique(grown[t == 0L, list(pixelGroup, speciesCode)])
  grid <- start[, list(t = saveTimes), by = list(pixelGroup, speciesCode)]
  out <- grown[grid, on = c("pixelGroup", "speciesCode", "t")]
  out[is.na(B), B := 0L]
  data.table::setcolorder(out, c("pixelGroup", "t", "speciesCode", "B"))
  data.table::setorderv(out, c("pixelGroup", "t", "speciesCode"))
  out[]
}

# growFromCohortsReserved(): the Biomass_core parameters growFromCohorts() fixes, which its
# `params` may not name.
growFromCohortsReserved <- function()
  c("seedingAlgorithm", "vegLeadingProportion", "calcSummaryBGM", ".plots", ".useParallel", ".useCache",
    "growthInitialTime", ".plotInitialTime", ".saveInitialTime", ".saveInterval")
