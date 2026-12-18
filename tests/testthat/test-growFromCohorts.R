# growFromCohorts() runs the given Biomass_core as a sub-simulation. These tests need
# Biomass_yieldTables' small Biomass_borealDataPrep output (a saved simList, read in place) and a
# folder holding Biomass_core; they skip unless both are named:
#   YCL_SMALLSIM      .../Biomass_yieldTables/tests/testthat/testdata/smallSimOut.rds
#   YCL_BIOMASS_CORE  a module folder containing Biomass_core/
# Biomass_core's messages are silenced with suppressMessages(); nothing else is.

skipWithoutFixture <- function() {
  testthat::skip_if(!nzchar(Sys.getenv("YCL_SMALLSIM")) || !nzchar(Sys.getenv("YCL_BIOMASS_CORE")),
                    "YCL_SMALLSIM and YCL_BIOMASS_CORE are not set")
}

.growFixture <- new.env()
# The run's objects that Biomass_core expects (as growFromCohorts' caller takes them from envir(sim)).
growFixture <- function() {
  if (is.null(.growFixture$objects)) {
    suppressPackageStartupMessages(library(SpaDES.core))
    s <- suppressMessages(suppressWarnings(
      SpaDES.core::loadSimList(Sys.getenv("YCL_SMALLSIM"), projectPath = tempfile("smallSim_"))))
    io <- SpaDES.core::inputObjects(module = "Biomass_core", path = Sys.getenv("YCL_BIOMASS_CORE"))
    nms <- intersect(io$Biomass_core$objectName, ls(SpaDES.core::envir(s)))
    .growFixture$objects <- mget(nms, envir = SpaDES.core::envir(s))
  }
  .growFixture$objects
}

grow <- function(objects = growFixture(), horizon = 10L, saveInterval = 5L, ...)
  suppressMessages(growFromCohorts(objects, cohortData = objects$cohortData,
                                   pixelGroupMap = objects$pixelGroupMap, horizon = horizon,
                                   saveInterval = saveInterval,
                                   modulePath = Sys.getenv("YCL_BIOMASS_CORE"), ...))

# Biomass_core's init stops on these (minCohortBiomass must be below initialB), after simInit.
badParams <- list(minCohortBiomass = 20, initialB = 10)

test_that("the result: pixelGroup, t, speciesCode, B at t = 0, saveInterval, ..., horizon", {
  skipWithoutFixture()
  res <- grow()
  expect_s3_class(res, "data.table")
  expect_identical(names(res), c("pixelGroup", "t", "speciesCode", "B"))
  expect_identical(sort(unique(res$t)), c(0L, 5L, 10L))
  expect_false(anyDuplicated(res[, .(pixelGroup, t, speciesCode)]) > 0)
  ## horizon not a multiple of saveInterval: the horizon is saved too
  expect_identical(sort(unique(grow(horizon = 7L, saveInterval = 5L)$t)), c(0L, 5L, 7L))
})

test_that("t = 0 holds the input cohorts summed by pixel group and species", {
  skipWithoutFixture()
  objs <- growFixture()
  res <- grow()
  want <- objs$cohortData[, .(B = sum(B)), by = .(pixelGroup, speciesCode = as.character(speciesCode))]
  got <- res[t == 0L, .(pixelGroup, speciesCode, B)]
  data.table::setorder(want, pixelGroup, speciesCode)
  data.table::setorder(got, pixelGroup, speciesCode)
  expect_equal(got, want, ignore_attr = TRUE)
  ## the cohorts grow: total biomass changes over the horizon
  expect_false(isTRUE(all.equal(res[t == 0L, sum(B)], res[t == 10L, sum(B)])))
})

# A plain simInitAndSpades() of the same Biomass_core from `start` for 10 years, with the
# growth-only settings and `params`; cohortData summed by pixel group and species at start + 0, 5, 10.
plainRun <- function(start = 0, params = list()) {
  objs <- lapply(growFixture(), function(x) if (is.data.frame(x)) data.table::copy(x) else x)
  d <- tempfile("plainBiomassCore_")
  on.exit(unlink(d, recursive = TRUE), add = TRUE)
  old <- options(LandR.assertions = FALSE, spades.saveSimOnExit = FALSE)
  on.exit(options(old), add = TRUE)
  fixed <- list(seedingAlgorithm = "noSeeding", vegLeadingProportion = 0, calcSummaryBGM = NULL,
                .plots = NULL, .useParallel = 1, .useCache = FALSE)
  out <- suppressMessages(SpaDES.core::simInitAndSpades(
    times = list(start = start, end = start + 10), modules = "Biomass_core",
    params = list(Biomass_core = c(params[setdiff(names(params), names(fixed))], fixed)),
    paths = list(modulePath = Sys.getenv("YCL_BIOMASS_CORE"), inputPath = file.path(d, "in"),
                 outputPath = file.path(d, "out"), cachePath = file.path(d, "cache"),
                 scratchPath = file.path(d, "scratch")),
    objects = objs,
    outputs = data.frame(objectName = "cohortData", saveTime = start + c(0, 5, 10), eventPriority = 1,
                         stringsAsFactors = FALSE),
    debug = FALSE))
  saved <- SpaDES.core::outputs(out)
  data.table::rbindlist(lapply(seq_len(nrow(saved)), function(i) {
    cd <- readRDS(saved$file[i])
    cd[, .(t = as.integer(saved$saveTime[i] - start), B = sum(B)),
       by = .(pixelGroup, speciesCode = as.character(speciesCode))]
  }))
}

expectSameAsPlain <- function(res, ref) {
  for (tt in c(0L, 5L, 10L)) {
    a <- res[t == tt & B > 0, .(pixelGroup, speciesCode, B)]
    b <- ref[t == tt, .(pixelGroup, speciesCode, B)]
    data.table::setorder(a, pixelGroup, speciesCode)
    data.table::setorder(b, pixelGroup, speciesCode)
    expect_equal(a, b, ignore_attr = TRUE, info = paste("t =", tt))
  }
}

test_that("B equals a plain simInitAndSpades() of the same Biomass_core at every saved t", {
  skipWithoutFixture()
  expectSameAsPlain(grow(), plainRun())
})

test_that("the run's own Biomass_core parameters (growthInitialTime = its start) at a later startTime", {
  skipWithoutFixture()
  ## the parameter list a run started at 0 holds for Biomass_core: growthInitialTime is 0
  d <- tempfile("runParams_")
  on.exit(unlink(d, recursive = TRUE), add = TRUE)
  objs <- lapply(growFixture(), function(x) if (is.data.frame(x)) data.table::copy(x) else x)
  s <- suppressMessages(SpaDES.core::simInit(
    times = list(start = 0, end = 10), modules = "Biomass_core",
    paths = list(modulePath = Sys.getenv("YCL_BIOMASS_CORE"), inputPath = file.path(d, "in"),
                 outputPath = file.path(d, "out"), cachePath = file.path(d, "cache"),
                 scratchPath = file.path(d, "scratch")),
    objects = objs))
  runParams <- SpaDES.core::params(s)$Biomass_core
  expect_equal(as.numeric(runParams$growthInitialTime), 0)
  ## growthInitialTime is fixed: naming it stops
  expect_error(grow(params = runParams["growthInitialTime"], startTime = 5), "growthInitialTime")
  ## the caller drops the fixed names, as the fromCohorts event does; growth starts at startTime
  reserved <- c("seedingAlgorithm", "vegLeadingProportion", "calcSummaryBGM", ".plots", ".useParallel",
                ".useCache", "growthInitialTime", ".plotInitialTime", ".saveInitialTime", ".saveInterval")
  kept <- runParams[setdiff(names(runParams), reserved)]
  res <- grow(params = kept, startTime = 5)
  expectSameAsPlain(res, plainRun(start = 5, params = c(kept, list(growthInitialTime = 5,
                                                                   .plotInitialTime = 5))))
  ## and the growth happened: total biomass changes over the horizon
  expect_false(isTRUE(all.equal(res[t == 0L, sum(B)], res[t == 10L, sum(B)])))
})

test_that("a species whose cohorts all die stays with B = 0 until the horizon", {
  skipWithoutFixture()
  res <- grow()
  n <- res[, .N, by = t]$N
  expect_true(all(n == n[1]))
  expect_true(all(res$B >= 0))
})

test_that("the run's objects are not changed", {
  skipWithoutFixture()
  objs <- growFixture()
  before <- lapply(objs, function(x) if (is.data.frame(x)) data.table::copy(x) else x)
  mapBefore <- terra::values(objs$pixelGroupMap, mat = FALSE)
  grow(objs)   # Biomass_core sets the pixels of pixel groups that die out to 0 in its map
  for (nm in names(objs)) if (is.data.frame(objs[[nm]]))
    expect_identical(objs[[nm]], before[[nm]], info = nm)
  expect_identical(terra::values(objs$pixelGroupMap, mat = FALSE), mapBefore)
})

test_that(".Random.seed is left as it was found", {
  skipWithoutFixture()
  objs <- growFixture()
  set.seed(1)
  s <- .Random.seed
  grow(objs)
  expect_identical(.Random.seed, s)
})

test_that(".Random.seed is left absent when it did not exist", {
  skipWithoutFixture()
  objs <- growFixture()
  set.seed(1)
  rm(".Random.seed", envir = globalenv())
  grow(objs)
  expect_false(exists(".Random.seed", envir = globalenv(), inherits = FALSE))
})

test_that(".Random.seed is left as it was found when Biomass_core stops", {
  skipWithoutFixture()
  objs <- growFixture()
  set.seed(2)
  s <- .Random.seed
  expect_error(grow(objs, params = badParams), "minCohortBiomass")
  expect_identical(.Random.seed, s)
})

test_that("only outputDir is written, and it is gone afterwards, also on error", {
  skipWithoutFixture()
  objs <- growFixture()
  ## rasters spill to terra's temporary folder (as on a large landscape)
  terraTmp <- terra::terraOptions(print = FALSE)$tempdir
  terra::terraOptions(todisk = TRUE)
  on.exit(terra::terraOptions(todisk = FALSE), add = TRUE)
  listing <- function(d) sort(list.files(d, recursive = TRUE, all.files = TRUE, include.dirs = TRUE))
  others <- function() list(tmp = listing(tempdir()), terra = listing(terraTmp))
  od <- tempfile("growOut_")
  before <- others()
  opts <- options(spades.useRequire = TRUE)   # the run's value; the function turns it off
  on.exit(options(opts), add = TRUE)
  opts <- options()
  grow(objs, outputDir = od)
  expect_false(dir.exists(od))
  expect_identical(others(), before)
  expect_identical(terra::terraOptions(print = FALSE)$tempdir, terraTmp)
  od2 <- tempfile("growOut_")
  expect_error(grow(objs, outputDir = od2, params = badParams), "minCohortBiomass")
  expect_false(dir.exists(od2))
  expect_identical(others(), before)
  expect_identical(terra::terraOptions(print = FALSE)$tempdir, terraTmp)
  ## the options the sub-simulation sets are restored
  for (nm in c("LandR.assertions", "spades.saveSimOnExit", "reproducible.inputPaths",
               "reproducible.destinationPathShared", "reproducible.cachePath",
               "reproducible.tempPath", "reproducible.useCache", "spades.scratchPath",
               "spades.inputPath", "spades.outputPath", "spades.cachePath",
               "spades.useRequire", "Require.install"))
    expect_identical(getOption(nm), opts[[nm]], info = nm)
})

test_that("params cannot override the fixed settings: it stops, naming them", {
  skipWithoutFixture()
  objs <- growFixture()
  expect_error(grow(objs, params = list(seedingAlgorithm = "wardDispersal")), "seedingAlgorithm")
  expect_error(grow(objs, params = list(.plots = "png", successionTimestep = 1)), "\\.plots")
  expect_error(grow(objs, params = list(.saveInterval = 1)), "\\.saveInterval")
  expect_error(grow(objs, params = list(growthInitialTime = 0)), "growthInitialTime")
  expect_error(grow(objs, params = list(.plotInitialTime = 0)), "\\.plotInitialTime")
  ## other growth settings pass through
  expect_s3_class(grow(objs, params = list(successionTimestep = 1)), "data.table")
})

test_that("bad horizon or saveInterval stops, naming the argument", {
  objs <- list(cohortData = data.table::data.table(), pixelGroupMap = NULL)
  g <- function(h, s) growFromCohorts(objs, objs$cohortData, objs$pixelGroupMap, horizon = h,
                                      saveInterval = s, modulePath = tempdir())
  expect_error(g(NA_integer_, 5L), "horizon")
  expect_error(g(0L, 5L), "horizon")
  expect_error(g(10L, 0L), "saveInterval")
  expect_error(g(10L, 2.5), "saveInterval")
})

test_that("startTime may carry time(sim)'s unit attribute: same result as the bare number", {
  skipWithoutFixture()
  objs <- growFixture()
  ## before the fix, the sub-simulation did not stop at its end with such a startTime
  a <- grow(objs, startTime = structure(3, unit = "year"))
  b <- grow(objs, startTime = 3)
  expect_identical(a, b)
  expect_error(grow(objs, startTime = NA_real_), "startTime")
})
