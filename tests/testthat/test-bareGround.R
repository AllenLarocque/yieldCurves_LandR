curves <- function(rule = "leadFixed", yieldTables = toyYieldTables(), headstart = FALSE, ...)
  bareGroundCurves(yieldTables, toyEcoregions(), rule, list(jurisdiction = "BC", ecozone = NA),
                   "boudewynSplit", toyVolumeTables(), 15L, headstart = headstart, ...)

test_that("bareGroundCurves() output passes validateYieldCurves(): one curve per table, ages 0..max", {
  res <- curves()
  expect_silent(integrationSchemas::validateYieldCurves(res))
  expect_identical(sort(unique(res$curveID)),
                   sort(c("Pice_gla|Pice_gla+Popu_tre|3_211", "Pice_gla|Pice_gla|3_210")))
  expect_identical(nrow(res), 2L * 101L)
  expect_identical(res[, .(a = min(age), b = max(age), n = .N), by = curveID][, unique(a)], 0L)
  expect_identical(res[, max(age), by = curveID]$V1, c(100L, 100L))
  expect_true(all(res[, .(ok = identical(age, 0:100)), by = curveID]$ok))
})

test_that("the schema columns carry the source, native, conversion and utilisation", {
  res <- curves(source = "yieldCurves_LandR 0.1.0")
  expect_true(all(res$source == "yieldCurves_LandR 0.1.0"))
  expect_true(all(res$native == "biomass"))
  expect_true(all(res$conversion == biomassVolumeConversion::merchVolumeMethod("boudewynSplit")$label))
  expect_true(all(res$utilisation == "CanFI/BC"))
  expect_true(all(res$volumeBasis == "unknown"))
  expect_true(all(is.na(res$volumeTotal)))
  expect_type(res$lowConfidence, "logical")
})

test_that("the biomass column is g/m2 / 100 and the volume agrees with merchVolume()", {
  res <- curves()[curveID == "Pice_gla|Pice_gla|3_210"]
  expect_equal(res[age == 80L, biomass], toyPice[81] / 100)
  k <- biomassVolumeConversion::boudewynKeys("Pice_gla")
  x <- data.table::data.table(AGB = toyPice[81] / 100, age = 80L, canfi_species = k$canfi_species,
                              juris_id = "BC", ecozone = k$ecozone)
  expect_equal(res[age == 80L, volume],
               biomassVolumeConversion::merchVolume(x, "boudewynSplit", tables = toyVolumeTables())$vol)
})

test_that("headstart tables get the .hs suffix, with the same ecoregion mapping", {
  res <- curves(headstart = TRUE)
  expect_identical(sort(unique(res$curveID)),
                   sort(c("Pice_gla|Pice_gla+Popu_tre.hs|3_211", "Pice_gla|Pice_gla.hs|3_210")))
  expect_silent(integrationSchemas::validateYieldCurves(res))
})

test_that("the volumeRule is passed through", {
  fx <- curves("leadFixed"); ea <- curves("leadEachAge"); ps <- curves("perSpecies")
  k <- "Pice_gla|Pice_gla+Popu_tre|3_211"
  expect_false(isTRUE(all.equal(fx[curveID == k & age == 40L, volume], ea[curveID == k & age == 40L, volume])))
  expect_false(isTRUE(all.equal(fx[curveID == k & age == 40L, volume], ps[curveID == k & age == 40L, volume])))
})

test_that("a table without an ecoregion stops, naming it", {
  expect_error(bareGroundCurves(toyYieldTables(), toyEcoregions()[yieldTableIndex == 1L], "leadFixed",
                                list(jurisdiction = "BC", ecozone = NA), "boudewynSplit",
                                toyVolumeTables(), 15L), "table 2.*no ecoregion")
})

test_that("two tables with the same lead, set and ecoregion stop", {
  er <- data.table::copy(toyEcoregions())
  yt <- toyYieldTables()
  yt3 <- data.table::copy(yt[yieldTableIndex == 1L])[, yieldTableIndex := 3L]
  er <- rbind(er, data.table::data.table(yieldTableIndex = 3L, ecoregionGroup = "3_210"))
  expect_error(bareGroundCurves(rbind(yt, yt3), er, "leadFixed", list(jurisdiction = "BC", ecozone = NA),
                                "boudewynSplit", toyVolumeTables(), 15L), "same curveID.*3")
})

test_that("a species without Boudewyn keys stops, naming it", {
  yt <- toyYieldTables()
  yt[speciesCode == "Popu_tre", speciesCode := "Xxxx_yyy"]
  expect_error(curves(yieldTables = yt), "Xxxx_yyy")
})

test_that("the ecoregion is written as text (a factor works) and a bad one stops", {
  er <- toyEcoregions()[, ecoregionGroup := factor(ecoregionGroup)]
  res <- bareGroundCurves(toyYieldTables(), er, "leadFixed", list(jurisdiction = "BC", ecozone = NA),
                          "boudewynSplit", toyVolumeTables(), 15L)
  expect_true(all(grepl("\\|3_21[01]$", res$curveID)))
  er2 <- data.table::copy(toyEcoregions())[1, ecoregionGroup := "3 210"]
  expect_error(bareGroundCurves(toyYieldTables(), er2, "leadFixed", list(jurisdiction = "BC", ecozone = NA),
                                "boudewynSplit", toyVolumeTables(), 15L), "ecoregion")
})

test_that("a table with an age gap stops; a table without an age 0 row gets one", {
  yt <- toyYieldTables()
  expect_error(curves(yieldTables = yt[!(yieldTableIndex == 1L & age == 50L)]), "table 1.*ages")
  res <- curves(yieldTables = yt[age > 0L])
  expect_identical(res[curveID == "Pice_gla|Pice_gla|3_210", age], 0:100)
  expect_equal(res[age == 0L, volume], c(0, 0))
})

test_that("a table with no rows, or with NA ages, stops with a clear message", {
  yt <- toyYieldTables()
  expect_error(curves(yieldTables = yt[0L]), "no rows")
  yna <- data.table::copy(yt)[1L, age := NA_integer_]
  expect_error(curves(yieldTables = yna), "must not be NA")
})

# a table where the head start changes the peak lead: Popu_tre leads the plain table, Pice_gla the .hs one
leadChangeTables <- function() {
  mk <- function(idx, pice, popu)
    data.table::rbindlist(list(
      data.table::data.table(yieldTableIndex = idx, speciesCode = "Pice_gla", age = 0:100, biomass = as.integer(pice * (0:100))),
      data.table::data.table(yieldTableIndex = idx, speciesCode = "Popu_tre", age = 0:100, biomass = as.integer(popu * (0:100)))))
  list(plain = mk(1L, 20, 40), hs = mk(1L, 60, 40))
}

test_that("a head-start curve's ID carries the lead of its plain twin; its volume still uses its own lead", {
  tb <- leadChangeTables()
  args <- list(toyEcoregions()[yieldTableIndex == 1L], "leadFixed", list(jurisdiction = "BC", ecozone = NA),
               "boudewynSplit", toyVolumeTables(), 15L)
  plain <- do.call(bareGroundCurves, c(list(tb$plain), args))
  hs <- do.call(bareGroundCurves, c(list(tb$hs), args, list(headstart = TRUE, plainTables = tb$plain)))
  expect_identical(unique(plain$curveID), "Popu_tre|Pice_gla+Popu_tre|3_210")
  expect_identical(unique(hs$curveID), "Popu_tre|Pice_gla+Popu_tre.hs|3_210")
  expect_identical(unique(hs$curveID), hsCurveID(unique(plain$curveID)))
  # the conversion is that of the .hs table on its own (lead Pice_gla): same volumes as without the plain tables
  own <- do.call(bareGroundCurves, c(list(tb$hs), args))
  expect_identical(own$volume, hs$volume)
  expect_identical(unique(own$curveID), "Pice_gla|Pice_gla+Popu_tre|3_210")
  # and the from-cohorts regenerated-stand target finds the twin
  ids <- c(unique(plain$curveID), unique(hs$curveID))
  fb <- makeBareGroundFallbacks(stats::setNames(1, unique(plain$curveID)))
  expect_identical(regenTarget(unique(plain$curveID), ids, TRUE, fb), unique(hs$curveID))
})

test_that("a head-start table without a plain table stops when the plain tables are given", {
  tb <- leadChangeTables()
  expect_error(bareGroundCurves(tb$hs[, yieldTableIndex := 7L], toyEcoregions()[, yieldTableIndex := c(7L, 8L)],
                                "leadFixed", list(jurisdiction = "BC", ecozone = NA), "boudewynSplit",
                                toyVolumeTables(), 15L, headstart = TRUE, plainTables = tb$plain),
               "head-start table 7.*plain")
})
