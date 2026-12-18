suppressPackageStartupMessages(library(SpaDES.core))

makeSim <- function(params = list(), objects = list(), withTables = TRUE) {
  ls <- toyLandscape()
  objs <- c(list(yieldTablesCumulative = toyYieldTables(), yieldTablesId = ls$yieldTablesId,
                 cohortData = ls$cohortData, pixelGroupMap = ls$pixelGroupMap),
            if (withTables) list(volumeTables = toyVolumeTables()))
  objs[names(objects)] <- objects
  simInit(times = list(start = 1, end = 1), modules = "yieldCurves_LandR",
          params = list(yieldCurves_LandR = params, .globals = list(verbose = FALSE)),
          paths = list(modulePath = moduleParent(), inputPath = tempfile("in_"),
                       outputPath = tempfile("out_"), cachePath = tempfile("cache_")),
          objects = objs)
}
run <- function(...) suppressMessages(spades(makeSim(...), debug = FALSE))

test_that("metadata: version, parameters, inputs and the outputs", {
  md <- moduleMetadata(module = "yieldCurves_LandR", path = moduleParent())
  expect_identical(md$version, numeric_version("0.2.3"))
  expect_setequal(md$outputObjects$objectName, c("yieldCurves", "curveFallbacks", "standClassifier", "regenCurveMap"))
  expect_true(all(c("yieldTablesCumulative", "yieldTablesCumulativeHeadstart", "yieldTablesId",
                    "cohortData", "pixelGroupMap") %in% md$inputObjects$objectName))
  p <- md$parameters
  def <- function(n) p$default[[which(p$paramName == n)]]
  expect_identical(def("existingCurves"), "landrMixFromBareGround")
  expect_true(is.na(def("regenCurves")))
  expect_identical(def("volumeRule"), "leadFixed")
  expect_identical(def("volumeConversion"), "boudewynSplit")
  expect_identical(def("boudewynJurisdiction"), "BC")
  expect_true(is.na(def("boudewynEcozone")))
  expect_identical(def("minMerchAge"), 15L)
  expect_identical(def("biomassCoreModule"), NA_character_)
  expect_identical(def("horizon"), NA_integer_)
  expect_identical(def("saveInterval"), NA_integer_)
  expect_identical(def("nCurveGroups"), 1000L)
  expect_identical(def("ageClassWidth"), 10L)
  expect_identical(def("ws3PeriodLength"), 10L)
  expect_identical(def("ws3Horizon"), 10L)
})

test_that("init publishes a valid yieldCurves, one curve per table", {
  sim <- run()
  expect_silent(integrationSchemas::validateYieldCurves(sim$yieldCurves))
  expect_identical(sort(unique(sim$yieldCurves$curveID)),
                   sort(c("Pice_gla|Pice_gla+Popu_tre|3_211", "Pice_gla|Pice_gla|3_210")))
  expect_true(all(sim$yieldCurves$source == "yieldCurves_LandR 0.2.3"))
  expect_identical(max(sim$yieldCurves$age), 100L)
})

test_that("the parameters reach the curves: volumeRule and minMerchAge", {
  a <- run()$yieldCurves
  b <- run(list(volumeRule = "leadEachAge"))$yieldCurves
  k <- "Pice_gla|Pice_gla+Popu_tre|3_211"
  expect_false(isTRUE(all.equal(a[curveID == k & age == 40L, volume], b[curveID == k & age == 40L, volume])))
  c60 <- run(list(minMerchAge = 60L))$yieldCurves
  expect_true(all(c60[age < 60L, volume] == 0))
})

test_that("regenCurves landrMixHeadstart adds the head-start curves", {
  hs <- toyYieldTables()
  sim <- run(list(regenCurves = "landrMixHeadstart"),
             list(yieldTablesCumulativeHeadstart = hs))
  expect_silent(integrationSchemas::validateYieldCurves(sim$yieldCurves))
  expect_identical(sort(unique(sim$yieldCurves$curveID)),
                   sort(c("Pice_gla|Pice_gla+Popu_tre|3_211", "Pice_gla|Pice_gla|3_210",
                          "Pice_gla|Pice_gla+Popu_tre.hs|3_211", "Pice_gla|Pice_gla.hs|3_210")))
})

test_that("a head-start table without a plain counterpart stops; a missing head-start table stops", {
  hs <- toyYieldTables()[yieldTableIndex == 1L][, yieldTableIndex := 5L]
  expect_error(run(list(regenCurves = "landrMixHeadstart"),
                   list(yieldTablesCumulativeHeadstart = hs)), "head-start table 5.*plain")
  expect_error(run(list(regenCurves = "landrMixHeadstart")), "yieldTablesCumulativeHeadstart")
})

test_that("existingCurves and regenCurves: supported pairs, others stop naming the pair", {
  expect_error(run(list(existingCurves = "landrFromCohorts")), "landrFromCohorts.*NA.*not a supported pair")
  expect_error(run(list(existingCurves = "landrMixHeadstart")), "existingCurves.*landrMixHeadstart")
  expect_error(run(list(regenCurves = "landrFromCohorts")), "regenCurves.*landrFromCohorts")
  expect_error(run(list(regenCurves = "landrMixFromBareGround")),
               "landrMixFromBareGround.*landrMixFromBareGround")
})

test_that("a species without Boudewyn keys stops at init, naming it, before any table is read", {
  ## no volumeTables supplied: reaching the fetch would fail on the blocked URLs, not name the species
  yt <- toyYieldTables()[speciesCode == "Pice_gla", speciesCode := "Xxxx_yyy"]
  expect_error(run(objects = list(yieldTablesCumulative = yt), withTables = FALSE), "Xxxx_yyy")
  expect_error(run(list(boudewynJurisdiction = "ZZ"), withTables = FALSE), "ZZ")
})

test_that("a bad volumeRule stops at init", {
  expect_error(run(list(volumeRule = "leadAny")), "volumeRule.*leadAny")
})

test_that("init publishes standClassifier and curveFallbacks; the classifier reproduces yieldTablesId", {
  sim <- run()
  expect_true(is.function(sim$standClassifier))
  expect_true(is.function(sim$curveFallbacks))
  inv <- data.table::data.table(pixelIndex = 1:16, standID = 1:16, year = 1L, age = 10,
                                yearsSinceDisturbance = NA_integer_, leadingSpecies = "Pice_gla",
                                stratum = NA_character_, curveID = NA_character_, volume = NA_real_)
  out <- sim$standClassifier(inv, sim$cohortData, sim$pixelGroupMap)
  expect_identical(out$curveID, c("Pice_gla|Pice_gla|3_210", "Pice_gla|Pice_gla+Popu_tre|3_211")[sim$yieldTablesId$yieldTableIndex])
  expect_true(all(out$curveID %in% sim$yieldCurves$curveID))
})

test_that("with head-start curves the classifier still assigns plain IDs, and fallbacks never offer .hs", {
  sim <- run(list(regenCurves = "landrMixHeadstart"),
             list(yieldTablesCumulativeHeadstart = toyYieldTables()))
  inv <- data.table::data.table(pixelIndex = 1:16, standID = 1:16, year = 1L, age = 10,
                                yearsSinceDisturbance = NA_integer_, leadingSpecies = "Pice_gla",
                                stratum = NA_character_, curveID = NA_character_, volume = NA_real_)
  out <- sim$standClassifier(inv, sim$cohortData, sim$pixelGroupMap)
  expect_false(any(grepl(".hs", out$curveID, fixed = TRUE)))
  expect_true(all(out$curveID %in% sim$yieldCurves$curveID))
  cand <- sim$curveFallbacks("Pice_gla|Abie_las+Pice_gla|3_210", unique(sim$yieldCurves$curveID))
  expect_identical(as.character(cand), c("Pice_gla|Pice_gla|3_210"))
  expect_false(any(grepl(".hs", cand, fixed = TRUE)))
})

test_that("at the defaults no fromCohorts event is scheduled and regenCurveMap is not made", {
  sim <- run()
  expect_null(sim$regenCurveMap)
  expect_false("fromCohorts" %in% completed(sim)$eventType)
})

test_that("landrFromCohorts without Biomass_core in the module path or biomassCoreModule stops", {
  expect_error(run(list(existingCurves = "landrFromCohorts", regenCurves = "landrMixFromBareGround")),
               "Biomass_core.*biomassCoreModule")
})

test_that("init publishes regenCurveMap with (landrMixFromBareGround, landrMixHeadstart), none with NA", {
  sim <- run(list(regenCurves = "landrMixHeadstart"), list(yieldTablesCumulativeHeadstart = toyYieldTables()))
  m <- sim$regenCurveMap
  expect_s3_class(m, "data.table")
  plain <- c("Pice_gla|Pice_gla+Popu_tre|3_211", "Pice_gla|Pice_gla|3_210")
  expect_identical(m$curveID, sort(plain))
  expect_identical(m$regenCurveID, hsCurveID(m$curveID))
  expect_true(all(c(m$curveID, m$regenCurveID) %in% sim$yieldCurves$curveID))
  expect_false(anyDuplicated(m$curveID) > 0)
  expect_null(run()$regenCurveMap)
})

test_that("init says how many plain curves map to a twin, a fallback, or nothing", {
  expect_message(spades(makeSim(list(regenCurves = "landrMixHeadstart"),
                                list(yieldTablesCumulativeHeadstart = toyYieldTables())), debug = FALSE),
                 "regenCurveMap: 2 of 2 plain curves; 2 to their head-start twin")
})
