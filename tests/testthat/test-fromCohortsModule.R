# The fromCohorts event (existingCurves = "landrFromCohorts") on Biomass_yieldTables' small fixture
# (helper-grow.R; skips without it). The run's objects are the fixture's; the bare-ground tables
# are made up from its pixel groups (one table per ecoregion x species set), since only their IDs
# and shape matter here. Biomass_core is found in the module path (YCL_BIOMASS_CORE).

suppressPackageStartupMessages(library(SpaDES.core))

# Bare-ground tables for the fixture: one per (ecoregion, species set) of its pixel groups, each
# species growing 50 g/m2 a year up to age 100; yieldTablesId for every pixel with cohorts.
fixtureTables <- function(cohortData, pixelGroupMap) {
  sets <- data.table::as.data.table(cohortData)[, list(
    ecoregion = as.character(ecoregionGroup[1L]),
    set = paste(sort(unique(as.character(speciesCode))), collapse = "+")), by = pixelGroup]
  sets[, yieldTableIndex := match(paste(ecoregion, set), unique(paste(ecoregion, set)))]
  tabs <- unique(sets[, list(yieldTableIndex, set)])
  yt <- tabs[, list(speciesCode = strsplit(set, "+", fixed = TRUE)[[1L]]), by = yieldTableIndex][
    , list(age = 0:100), by = list(yieldTableIndex, speciesCode)]
  yt[, biomass := 50L * age]
  pg <- terra::values(pixelGroupMap, mat = FALSE)
  px <- which(!is.na(pg) & pg %in% sets$pixelGroup)
  list(yieldTablesCumulative = yt[],
       yieldTablesId = data.table::data.table(pixelIndex = px,
                                              yieldTableIndex = sets$yieldTableIndex[match(pg[px], sets$pixelGroup)]))
}

fromCohortsSim <- function(params = list(), end = 0, map = NULL, headstart = FALSE, bcParams = NULL) {
  objs <- lapply(growFixture(), function(x) if (is.data.frame(x)) data.table::copy(x) else x)
  if (!is.null(map)) objs$pixelGroupMap <- map
  objs <- c(objs, fixtureTables(objs$cohortData, objs$pixelGroupMap),
            list(volumeTables = toyVolumeTables()))
  if (headstart) objs$yieldTablesCumulativeHeadstart <- objs$yieldTablesCumulative
  p <- utils::modifyList(list(existingCurves = "landrFromCohorts", regenCurves = "landrMixFromBareGround",
                              ws3PeriodLength = 10L, ws3Horizon = 1L, nCurveGroups = 30L), params)
  old <- options(LandR.assertions = FALSE, spades.saveSimOnExit = FALSE)
  on.exit(options(old), add = TRUE)
  sim <- simInit(times = list(start = 0, end = end), modules = "yieldCurves_LandR",
                 params = list(yieldCurves_LandR = p, .globals = list(verbose = FALSE)),
                 paths = list(modulePath = c(moduleParent(), Sys.getenv("YCL_BIOMASS_CORE")),
                              inputPath = tempfile("in_"), outputPath = tempfile("out_"),
                              cachePath = tempfile("cache_"), scratchPath = tempfile("scratch_")),
                 objects = objs)
  ## the run's Biomass_core parameters, as a run with Biomass_core holds them
  if (!is.null(bcParams)) params(sim)$Biomass_core <- bcParams
  suppressMessages(spades(sim, debug = FALSE))
}

allPixelsInventory <- function(sim) {
  pg <- terra::values(sim$pixelGroupMap, mat = FALSE)
  px <- which(!is.na(pg) & pg %in% sim$cohortData$pixelGroup)
  data.table::data.table(pixelIndex = px, standID = px, year = time(sim), age = 10,
                         yearsSinceDisturbance = NA_integer_, leadingSpecies = "Popu_tre",
                         stratum = NA_character_, curveID = NA_character_, volume = NA_real_)
}

test_that("fromCohorts: valid yieldCurves, a classifier and a regenCurveMap whose IDs are all in yieldCurves", {
  skipWithoutFixture()
  sim <- fromCohortsSim()
  yc <- sim$yieldCurves
  expect_silent(integrationSchemas::validateYieldCurves(yc))
  ids <- unique(yc$curveID)
  fc <- ids[grepl("^[^|]+\\|a[0-9]{3}g[0-9]{2,}\\|[^|]+$", ids)]
  expect_gt(length(fc), 0L)
  expect_lte(length(fc), 30L)
  ## the bare-ground curves are there too
  bare <- setdiff(ids, fc)
  expect_identical(sort(bare), sort(unique(bareGroundKeys(sim$cohortData, bare)$curveID)))
  ## every ID: three parts, no white space, no "?", no empty part
  parts <- strsplit(ids, "|", fixed = TRUE)
  expect_true(all(lengths(parts) == 3L))
  expect_false(any(grepl("[[:space:]?]", ids)))
  expect_true(all(nzchar(unlist(parts))))
  ## the from-cohorts curves span the horizon (10 years, one period) from their a0, plus age 0
  for (id in fc) {
    a <- yc[curveID == id, age]
    a0 <- as.integer(sub("^a([0-9]{3})g.*$", "\\1", strsplit(id, "|", fixed = TRUE)[[1]][2]))
    expect_identical(a, unique(c(0L, a0 + c(0L, 10L))), info = id)
  }
  ## the classifier gives every pixel with cohorts a from-cohorts curve that is in yieldCurves
  out <- sim$standClassifier(allPixelsInventory(sim), sim$cohortData, sim$pixelGroupMap)
  expect_true(all(out$curveID %in% fc))
  expect_setequal(unique(out$curveID), fc)
  ## regenCurveMap: one row per from-cohorts curve, to a bare-ground curve
  m <- sim$regenCurveMap
  expect_identical(names(m), c("curveID", "regenCurveID"))
  expect_setequal(m$curveID, fc)
  expect_false(anyDuplicated(m$curveID) > 0)
  expect_true(all(m$regenCurveID %in% bare))
  expect_true(all(c(m$curveID, m$regenCurveID) %in% ids))
  ## the fallbacks offer bare-ground curves only
  cand <- sim$curveFallbacks(paste0(strsplit(bare[1], "|", fixed = TRUE)[[1]][1], "|Abie_las+Pice_gla|",
                                    strsplit(bare[1], "|", fixed = TRUE)[[1]][3]), ids)
  expect_true(all(cand %in% bare))
})

test_that("fromCohorts: renumbered pixel groups keep their curve; a pixel not in the plan's map gets its bare-ground key", {
  skipWithoutFixture()
  sim <- fromCohortsSim()
  inv <- allPixelsInventory(sim)
  before <- sim$standClassifier(inv, sim$cohortData, sim$pixelGroupMap)$curveID
  ## renumber: pixel group g becomes 1000 - g in the cohorts and the map
  cd <- data.table::copy(sim$cohortData)[, pixelGroup := 1000L - pixelGroup]
  map <- terra::deepcopy(sim$pixelGroupMap)
  terra::values(map) <- 1000L - terra::values(map, mat = FALSE)
  expect_identical(sim$standClassifier(inv, cd, map)$curveID, before)
  ## pixels with no cohorts at the plan (here the first 10 forested cells, pixel group 0) that have cohorts at a
  ## later build (regrown since) get the bare-ground key of their pixel group
  map0 <- terra::deepcopy(growFixture()$pixelGroupMap)
  cells <- utils::head(which(!is.na(terra::values(map0, mat = FALSE))), 10L)
  map0[cells] <- 0L
  sim0 <- fromCohortsSim(map = map0)
  full <- growFixture()$pixelGroupMap
  out <- sim0$standClassifier(inv, sim0$cohortData, full)
  later <- inv$pixelIndex %in% cells
  bare <- bareGroundKeys(sim0$cohortData, unique(sim0$yieldCurves$curveID))
  want <- bare$curveID[match(terra::values(full, mat = FALSE)[inv$pixelIndex[later]], bare$pixelGroup)]
  expect_identical(out$curveID[later], want)
  expect_true(all(out$curveID[later] %in% sim0$yieldCurves$curveID))
  expect_false(any(grepl("\\|a[0-9]{3}g", out$curveID[later])))
  expect_true(all(grepl("\\|a[0-9]{3}g", out$curveID[!later])))
})

test_that("fromCohorts: .Random.seed unchanged by the event; republished at every plan; landrMixHeadstart", {
  skipWithoutFixture()
  ## simInit() and spades() draw from the stream themselves: the same run without the event is the
  ## reference, from the same seed
  set.seed(11)
  ## plans every 10 years: on Biomass_core's succession step (successionTimestep 10, its default)
  ref <- fromCohortsSim(list(existingCurves = "landrMixFromBareGround", regenCurves = NA_character_,
                             ws3PeriodLength = 10L), end = 10)
  s <- .Random.seed
  set.seed(11)
  sim <- fromCohortsSim(list(ws3PeriodLength = 10L), end = 10)
  expect_identical(.Random.seed, s)
  ev <- completed(sim)[eventType == "fromCohorts"]
  expect_identical(as.numeric(ev$eventTime), c(0, 10))
  expect_true(all(ev$eventPriority == 1))
  ## head-start: regenCurveMap targets .hs curves, which are in yieldCurves
  hs <- fromCohortsSim(list(regenCurves = "landrMixHeadstart"), headstart = TRUE)
  expect_true(all(grepl(".hs|", hs$regenCurveMap$regenCurveID, fixed = TRUE)))
  expect_true(all(hs$regenCurveMap$regenCurveID %in% hs$yieldCurves$curveID))
})

test_that("fromCohorts: two events with the run's Biomass_core parameters (growthInitialTime = start)", {
  skipWithoutFixture()
  bc <- biomassCoreRunParams()
  expect_equal(as.numeric(bc$growthInitialTime), 0)
  ## plans every 10 years: on the run's succession step (successionTimestep 10)
  expect_equal(as.numeric(bc$successionTimestep), 10)
  sim <- fromCohortsSim(list(ws3PeriodLength = 10L), end = 10, bcParams = bc)
  ev <- completed(sim)[eventType == "fromCohorts"]
  expect_identical(as.numeric(ev$eventTime), c(0, 10))
  expect_silent(integrationSchemas::validateYieldCurves(sim$yieldCurves))
  expect_true(all(c(sim$regenCurveMap$curveID, sim$regenCurveMap$regenCurveID) %in% sim$yieldCurves$curveID))
})

test_that("fromCohorts: ageClassWidth not a multiple of ws3PeriodLength stops at init", {
  skipWithoutFixture()
  expect_error(fromCohortsSim(list(ageClassWidth = 7L)), "ageClassWidth \\(7\\).*ws3PeriodLength \\(10\\)")
})

test_that("fromCohorts: ws3PeriodLength off Biomass_core's successionTimestep stops at init", {
  skipWithoutFixture()
  ## Biomass_core's default successionTimestep (10): plans every 5 years would fall off its steps
  err <- tryCatch(fromCohortsSim(list(ws3PeriodLength = 5L, ws3Horizon = 2L)), error = identity)
  expect_s3_class(err, "error")
  expect_match(conditionMessage(err), "ws3PeriodLength \\(5\\).*successionTimestep \\(10\\)")
  expect_match(conditionMessage(err), "init")
  ## the run's own successionTimestep is used when it has one
  sim <- fromCohortsSim(list(ws3PeriodLength = 5L, ws3Horizon = 2L),
                        bcParams = list(successionTimestep = 5))
  expect_true(is.data.frame(sim$yieldCurves))
})

test_that("fromCohorts: more strata than nCurveGroups: one warning, before the growth; one curve per stratum", {
  skipWithoutFixture()
  w <- character()
  collect <- function(expr) withCallingHandlers(expr, warning = function(w_) {
    w <<- c(w, conditionMessage(w_))
    invokeRestart("muffleWarning")
  })
  sim <- collect(fromCohortsSim(list(nCurveGroups = 1L)))
  info <- pixelGroupStrata(growFixture()$cohortData, growFixture()$pixelGroupMap, 10L)
  nStrata <- data.table::uniqueN(info$stratum)
  expect_gt(nStrata, 1L)
  expect_length(w, 1L)
  expect_match(w, paste0("nCurveGroups \\(1\\).*strata \\(", nStrata, ","))
  expect_identical(sum(isFromCohortsID(unique(sim$yieldCurves$curveID))), nStrata)
  ## the strata are counted before the growth: the warning comes even when the growth then stops
  w <- character()
  expect_error(collect(fromCohortsSim(list(nCurveGroups = 1L), bcParams = list(minCohortBiomass = 20, initialB = 10))),
               "minCohortBiomass")
  expect_length(w, 1L)
  expect_match(w, "nCurveGroups \\(1\\)")
})
