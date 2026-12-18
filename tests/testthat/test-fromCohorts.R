# Curves from cohorts: strata, group curves and IDs, the regenerated-stand map, the classifier.

bcKeys <- function() biomassVolumeConversion::boudewynKeys(c("Pice_gla", "Popu_tre"), jurisdiction = "BC")
convArgs <- function() list(volumeRule = "leadFixed", keysArgs = list(jurisdiction = "BC", ecozone = NA_integer_),
                            method = biomassVolumeConversion::merchVolumeMethod("boudewynSplit"),
                            tables = toyVolumeTables(), minMerchAge = 15L, source = "yieldCurves_LandR test")

# Three pixel groups: 1 (Pice_gla, 40 y) and 2 (Pice_gla 60 y + Popu_tre 30 y) in 3_210, 3
# (Popu_tre, 20 y) in 3_211; grown 0, 10, 20 years.
toyCohorts <- function() data.table::data.table(
  pixelGroup = c(1L, 2L, 2L, 3L), speciesCode = factor(c("Pice_gla", "Pice_gla", "Popu_tre", "Popu_tre")),
  ecoregionGroup = factor(c("3_210", "3_210", "3_210", "3_211")), age = c(40L, 60L, 30L, 20L),
  B = c(2000L, 3000L, 1000L, 1500L))
toyMap <- function(vals = c(rep(1L, 6), rep(2L, 6), rep(3L, 4)))
  terra::rast(nrows = 4, ncols = 4, xmin = 0, xmax = 400, ymin = 0, ymax = 400, crs = "EPSG:3005",
              vals = vals, names = "pixelGroup")
toyGrownCohorts <- function() {
  cd <- toyCohorts()
  g <- cd[, list(B = sum(B)), by = list(pixelGroup, speciesCode = as.character(speciesCode))]
  data.table::rbindlist(lapply(c(0L, 10L, 20L), function(tt)
    g[, list(pixelGroup, t = tt, speciesCode, B = B + tt * 40L)]))
}

test_that("pixelGroupStrata: ecoregion, leading species by B, B-weighted age, pixels, stratum", {
  s <- pixelGroupStrata(toyCohorts(), toyMap(), 10L)
  expect_identical(s$pixelGroup, 1:3)
  expect_identical(s$ecoregion, c("3_210", "3_210", "3_211"))
  expect_identical(s$lead, c("Pice_gla", "Pice_gla", "Popu_tre"))
  expect_equal(s$age, c(40, (60 * 3000 + 30 * 1000) / 4000, 20))
  expect_identical(s$nPixels, c(6L, 6L, 4L))
  ## pixel groups 1 (age 40) and 2 (age 52.5) are in different 10-year classes
  expect_identical(data.table::uniqueN(s$stratum), 3L)
  expect_identical(data.table::uniqueN(pixelGroupStrata(toyCohorts(), toyMap(), 60L)$stratum), 2L)
  ## a pixel group without pixels is left out
  expect_identical(pixelGroupStrata(toyCohorts(), toyMap(rep(1:2, each = 8)), 10L)$pixelGroup, 1:2)
})

test_that("fromCohortsCurves: valid; a one-member group reproduces its pixel group's curve; ages from the anchor", {
  grown <- toyGrownCohorts()
  info <- pixelGroupStrata(toyCohorts(), toyMap(), 10L)
  groups <- data.table::data.table(pixelGroup = 1:3, group = 1:3)
  a <- convArgs()
  yc <- do.call(fromCohortsCurves, c(list(grown, groups, info, 10L), a))
  expect_silent(integrationSchemas::validateYieldCurves(yc))
  ids <- groupCurveIDs(groups, info, 10L)
  ## anchors: ws3's floored ages of 40, 52.5 and 20 with a 10-year period
  expect_identical(ids$curveID, c("Pice_gla|a040g01|3_210", "Pice_gla|a050g02|3_210", "Popu_tre|a020g01|3_211"))
  expect_setequal(unique(yc$curveID), ids$curveID)
  ## ages: 0, then anchor + t
  expect_identical(yc[curveID == ids$curveID[2], age], c(0L, 50L, 60L, 70L))
  ## pixel group 2 alone: its own species biomass, converted by curveVolume()
  own <- grown[pixelGroup == 2L]
  sb <- rbind(own[t == 0L, list(curveID = "x", age = 0L, speciesCode, biomass_gm2 = B)],
              own[, list(curveID = "x", age = 50L + t, speciesCode, biomass_gm2 = B)])
  v <- curveVolume(sb, a$volumeRule, bcKeys(), a$method, a$tables, a$minMerchAge)
  expect_equal(yc[curveID == ids$curveID[2], volume], v$volume)
  expect_equal(yc[curveID == ids$curveID[2], biomass], v$biomass)
  expect_true(all(yc$source == "yieldCurves_LandR test"))
})

test_that("fromCohortsCurves: a group's biomass is the pixel-weighted mean of its members", {
  grown <- toyGrownCohorts()
  info <- pixelGroupStrata(toyCohorts(), toyMap(c(rep(1L, 4), rep(2L, 8), rep(3L, 4))), 10L)
  groups <- data.table::data.table(pixelGroup = 1:3, group = c(1L, 1L, 2L))
  yc <- do.call(fromCohortsCurves, c(list(grown, groups, info, 10L), convArgs()))
  ids <- groupCurveIDs(groups, info, 10L)
  ## mean age (4 * 40 + 8 * 52.5) / 12 = 48.3: anchor 40
  expect_identical(ids$curveID[1], "Pice_gla|a040g01|3_210")
  tot <- grown[t == 10L, list(B = sum(B)), by = pixelGroup]
  want <- (4 * tot[pixelGroup == 1L, B] + 8 * tot[pixelGroup == 2L, B]) / 12 / 100
  expect_equal(yc[curveID == ids$curveID[1] & age == 50L, biomass], want)
})

test_that("groupCurveIDs: three parts, no white space; group numbers per ecoregion", {
  info <- pixelGroupStrata(toyCohorts(), toyMap(), 10L)
  ids <- groupCurveIDs(data.table::data.table(pixelGroup = 1:3, group = c(5L, 9L, 7L)), info, 10L)
  expect_identical(ids$group, c(5L, 7L, 9L))
  expect_true(all(lengths(strsplit(ids$curveID, "|", fixed = TRUE)) == 3L))
  expect_false(any(grepl("[[:space:]?]", ids$curveID)))
  expect_identical(sort(ids$curveID), sort(c("Pice_gla|a040g01|3_210", "Pice_gla|a050g02|3_210",
                                             "Popu_tre|a020g01|3_211")))
})

test_that("regenMap: the species set holding most pixels wins; missing set: first fallback; .hs", {
  plain <- c("Pice_gla|Pice_gla|3_210", "Pice_gla|Pice_gla+Popu_tre|3_210", "Popu_tre|Popu_tre|3_211")
  hs <- sub("^([^|]*\\|[^|]*)\\|", "\\1.hs|", plain)
  fb <- makeBareGroundFallbacks(stats::setNames(c(10, 5, 1), plain))
  groups <- data.table::data.table(pixelGroup = 1:4, curveID = c("A|a040g01|3_210", "A|a040g01|3_210",
                                                                 "A|a040g01|3_210", "B|a020g01|3_211"),
                                   nPixels = c(10L, 3L, 4L, 2L))
  keys <- data.table::data.table(pixelGroup = 1:4,
                                 curveID = c("Pice_gla|Pice_gla|3_210", "Pice_gla|Pice_gla+Popu_tre|3_210",
                                             "Pice_gla|Pice_gla+Popu_tre|3_210", "Popu_tre|Abie_las+Popu_tre|3_211"))
  m <- regenMap(groups, keys, available = plain, regenCurves = "landrMixFromBareGround", fallbacks = fb)
  expect_identical(names(m), c("curveID", "regenCurveID"))
  expect_identical(m$curveID, c("A|a040g01|3_210", "B|a020g01|3_211"))
  ## 10 pixels against 7; the set {Abie_las, Popu_tre} has no table in 3_211: its first fallback
  expect_identical(m$regenCurveID, c("Pice_gla|Pice_gla|3_210", "Popu_tre|Popu_tre|3_211"))
  keys$curveID[1] <- "Pice_gla|Pice_gla+Popu_tre|3_210"
  m <- regenMap(groups, keys, available = plain, regenCurves = "landrMixFromBareGround", fallbacks = fb)
  expect_identical(m$regenCurveID[1], "Pice_gla|Pice_gla+Popu_tre|3_210")
  ## head-start: the .hs curve of the same set
  m <- regenMap(groups, keys, available = c(plain, hs), regenCurves = "landrMixHeadstart", fallbacks = fb)
  expect_identical(m$regenCurveID, c("Pice_gla|Pice_gla+Popu_tre.hs|3_210", "Popu_tre|Popu_tre.hs|3_211"))
  ## no candidate at all stops, naming the curve
  expect_error(regenMap(groups[4], keys[4], available = plain[1:2], regenCurves = "landrMixFromBareGround",
                        fallbacks = fb), "B\\|a020g01\\|3_211")
})

test_that("classifier: assignments kept by pixelIndex when pixel groups are renumbered", {
  ls <- toyLandscape()
  plain <- c("Pice_gla|Pice_gla|3_210", "Pice_gla|Pice_gla+Popu_tre|3_211")
  cl <- makeFromCohortsClassifier(plain, headstart = FALSE, fallbacks = makeBareGroundFallbacks(numeric()))
  ## the plan's map: pixels 1..12 (pixels 13..16 had no cohorts at the plan)
  ids <- c(rep("Pice_gla|a040g01|3_210", 8), rep("Pice_gla|a020g01|3_211", 4))
  setClassifierAssignment(cl, pixelIndex = 1:12, curveID = ids, ncell = 16L)
  inv <- data.table::data.table(pixelIndex = 1:16, standID = 1:16, year = 1L, age = 10,
                                yearsSinceDisturbance = NA_integer_, leadingSpecies = "Pice_gla",
                                stratum = NA_character_, curveID = NA_character_, volume = NA_real_)
  out <- cl(inv, ls$cohortData, ls$pixelGroupMap)
  expect_identical(out$curveID, c(ids, rep("Pice_gla|Pice_gla+Popu_tre|3_211", 4)))
  expect_identical(out$stratum, out$curveID)
  ## renumber the pixel groups (1 <-> 2, then 7 and 9): same curve for every pixel
  cd <- data.table::copy(ls$cohortData)[, pixelGroup := c(9L, 7L, 7L)[match(pixelGroup, c(1L, 2L, 2L))]]
  map <- terra::deepcopy(ls$pixelGroupMap)
  terra::values(map) <- c(9L, 7L)[terra::values(map, mat = FALSE)]
  expect_identical(cl(inv, cd, map)$curveID, out$curveID)
  ## the input is not modified; pixels without a leading species get NA
  inv2 <- data.table::copy(inv)[1:2, leadingSpecies := NA_character_]
  res <- cl(inv2, cd, map)
  expect_true(all(is.na(res$curveID[1:2])))
  expect_true(all(is.na(inv$curveID)))
})

test_that("classifier with head-start: regrown pixels get the .hs key; before any plan, all do", {
  ls <- toyLandscape()
  plain <- c("Pice_gla|Pice_gla|3_210", "Pice_gla|Pice_gla+Popu_tre|3_211")
  hs <- c("Pice_gla|Pice_gla.hs|3_210", "Pice_gla|Pice_gla+Popu_tre.hs|3_211")
  cl <- makeFromCohortsClassifier(c(plain, hs), headstart = TRUE,
                                  fallbacks = makeBareGroundFallbacks(stats::setNames(c(1, 1), plain)))
  inv <- data.table::data.table(pixelIndex = 1:16, leadingSpecies = "Pice_gla", age = 5)
  expect_identical(cl(inv, ls$cohortData, ls$pixelGroupMap)$curveID, rep(hs, each = 8))
  setClassifierAssignment(cl, pixelIndex = 1:4, curveID = rep("Pice_gla|a040g01|3_210", 4), ncell = 16L)
  expect_identical(cl(inv, ls$cohortData, ls$pixelGroupMap)$curveID,
                   c(rep("Pice_gla|a040g01|3_210", 4), rep(hs, c(4, 8))))
  ## a set with no table: the .hs curve of its first fallback
  cd <- data.table::copy(ls$cohortData)
  cd <- rbind(cd, data.table::data.table(pixelGroup = 1L, speciesCode = factor("Popu_tre"),
                                         ecoregionGroup = factor("3_210"), age = 1L, B = 1L))
  expect_identical(cl(inv, cd, ls$pixelGroupMap)$curveID[5:8], rep(hs[1], 4))
  ## a map with another number of cells than the plan's stops
  small <- terra::rast(nrows = 2, ncols = 2, vals = 1L)
  expect_error(cl(inv[1:4], ls$cohortData, small), "cells")
})

test_that("fromCohorts fallbacks: bare-ground curves only, none for a from-cohorts ID", {
  plain <- c("Pice_gla|Pice_gla|3_210", "Pice_gla|Pice_gla+Popu_tre|3_210")
  fb <- makeFromCohortsFallbacks(makeBareGroundFallbacks(stats::setNames(c(1, 1), plain)), plain)
  avail <- c(plain, "Pice_gla|a040g01|3_210", "Pice_gla|a050g02|3_210")
  cand <- fb("Pice_gla|Abie_las+Pice_gla|3_210", avail)
  expect_identical(as.character(cand), c("Pice_gla|Pice_gla|3_210", "Pice_gla|Pice_gla+Popu_tre|3_210"))
  expect_length(fb("Pice_gla|a070g03|3_210", avail), 0L)
  expect_identical(attr(fb("Pice_gla|a070g03|3_210", avail), "reason"), character())
})

test_that("keepRandomSeed: the stream is put back, also on error; left absent when it was", {
  set.seed(3)
  s <- .Random.seed
  expect_identical(keepRandomSeed({ stats::runif(5); 7 }), 7)
  expect_identical(.Random.seed, s)
  expect_error(keepRandomSeed({ stats::runif(5); stop("boom") }), "boom")
  expect_identical(.Random.seed, s)
  rm(".Random.seed", envir = globalenv())
  keepRandomSeed(stats::runif(1))
  expect_false(exists(".Random.seed", envir = globalenv(), inherits = FALSE))
  set.seed(3)
})

test_that("fromCohortsCurves: ws3's floored age of every member reads the group's t = 0 volume", {
  ## members of one 10-year class (ages 41..49), ws3 period 10: anchor 40 for all of them
  cd <- data.table::data.table(pixelGroup = 1:5, speciesCode = factor("Pice_gla"),
                               ecoregionGroup = factor("3_210"), age = c(41L, 43L, 45L, 47L, 49L),
                               B = c(2000L, 2200L, 2400L, 2600L, 2800L))
  map <- toyMap(rep(1:5, c(4, 3, 3, 3, 3)))
  info <- pixelGroupStrata(cd, map, 10L)
  grown <- data.table::rbindlist(lapply(c(0L, 10L, 20L), function(tt)
    cd[, list(pixelGroup, t = tt, speciesCode = as.character(speciesCode), B = B + tt * 50L)]))
  groups <- data.table::data.table(pixelGroup = 1:5, group = 1L)
  a <- convArgs()
  yc <- do.call(fromCohortsCurves, c(list(grown, groups, info, 10L), a))
  id <- groupCurveIDs(groups, info, 10L)$curveID
  ## the group's t = 0 curve value: the pixel-weighted mean biomass, converted
  b0 <- sum(info$nPixels * cd$B) / sum(info$nPixels)
  v0 <- curveVolume(data.table::data.table(curveID = "x", age = 40L, speciesCode = "Pice_gla",
                                           biomass_gm2 = b0),
                    a$volumeRule, bcKeys(), a$method, a$tables, a$minMerchAge)$volume
  ws3Age <- as.integer(floor(info$age / 10) * 10)   # biomass_ws3Harvest's ws3AgeClass()
  expect_true(all(ws3Age == 40L))
  for (wa in ws3Age) expect_equal(yc[curveID == id & age == wa, volume], v0)
  expect_gt(v0, 0)
})

test_that("fromCohortsCurves: same curves whatever the order of grown's rows", {
  grown <- toyGrownCohorts()
  info <- pixelGroupStrata(toyCohorts(), toyMap(), 10L)
  groups <- data.table::data.table(pixelGroup = 1:3, group = c(1L, 1L, 2L))
  a <- do.call(fromCohortsCurves, c(list(grown, groups, info, 10L), convArgs()))
  b <- do.call(fromCohortsCurves, c(list(grown[rev(seq_len(nrow(grown)))], groups, info, 10L), convArgs()))
  expect_equal(a, b)
})

test_that("biomassCorePath: module path first; without SpaDES.project a clear stop; neither: stop", {
  d <- tempfile("mp_")
  dir.create(file.path(d, "Biomass_core"), recursive = TRUE)
  writeLines("", file.path(d, "Biomass_core", "Biomass_core.R"))
  expect_identical(biomassCorePath(c(tempdir(), d), NA_character_, tempdir()), d)
  expect_error(biomassCorePath(tempdir(), "PredictiveEcology/Biomass_core@abc", tempfile("own_"),
                               hasPackage = function(p) FALSE), "SpaDES.project is not installed")
  expect_error(biomassCorePath(tempdir(), NA_character_, tempdir()), "biomassCoreModule is not set")
})
