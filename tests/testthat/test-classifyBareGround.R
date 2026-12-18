library(data.table)

ids <- c("Pice_gla|Pice_gla|3_210", "Pice_gla|Pice_gla+Popu_tre|3_211")
toyInventory <- function(n = 16L) data.table(pixelIndex = seq_len(n), standID = seq_len(n),
                                             year = 2020L, age = 50, yearsSinceDisturbance = NA_integer_,
                                             leadingSpecies = "Pice_gla", stratum = NA_character_,
                                             curveID = NA_character_, volume = NA_real_)

test_that("the classifier reproduces the table of every pixel with cohorts (toy yieldTablesId)", {
  ls <- toyLandscape()
  cls <- makeBareGroundClassifier(ids)
  inv <- toyInventory()
  out <- cls(inv, ls$cohortData, ls$pixelGroupMap)
  expected <- ids[ls$yieldTablesId$yieldTableIndex]
  has <- !is.na(out$curveID)
  expect_true(all(has))
  expect_identical(out$curveID[has], expected)
  expect_identical(out$stratum, out$curveID)
})

test_that("NA leadingSpecies or age gives NA; other columns, row order and the inputs are unchanged", {
  ls <- toyLandscape()
  cls <- makeBareGroundClassifier(ids)
  inv <- toyInventory()
  inv[3, leadingSpecies := NA_character_]
  inv[12, age := NA_real_]
  inv <- inv[sample(.N)]  # rows not in pixel order
  invBefore <- data.table::copy(inv)
  cdBefore <- data.table::copy(ls$cohortData)
  pgBefore <- terra::values(ls$pixelGroupMap, mat = FALSE)
  out <- cls(inv, ls$cohortData, ls$pixelGroupMap)
  expect_true(all(is.na(out$curveID[is.na(out$leadingSpecies) | is.na(out$age)])))
  expect_identical(sum(is.na(out$curveID)), 2L)
  expect_identical(out$pixelIndex, inv$pixelIndex)
  expect_identical(out[, setdiff(names(out), c("stratum", "curveID")), with = FALSE],
                   inv[, setdiff(names(inv), c("stratum", "curveID")), with = FALSE])
  expect_identical(names(out), names(inv))
  expect_identical(inv, invBefore)
  expect_identical(ls$cohortData, cdBefore)
  expect_identical(terra::values(ls$pixelGroupMap, mat = FALSE), pgBefore)
  expect_type(out$curveID, "character")
  # zero rows
  expect_identical(nrow(cls(inv[0], ls$cohortData, ls$pixelGroupMap)), 0L)
})

test_that("it reads the cohortData and pixelGroupMap it is given: renumbered pixel groups, new cohorts", {
  ls <- toyLandscape()
  cls <- makeBareGroundClassifier(ids)
  cd <- data.table::copy(ls$cohortData)
  cd[, pixelGroup := c(7L, 9L, 9L)]
  pgm <- ls$pixelGroupMap
  terra::values(pgm) <- c(7L, 9L)[rep(1:2, each = 8)]
  expect_identical(cls(toyInventory(), cd, pgm)$curveID, ids[rep(1:2, each = 8)])
  # succession: aspen disappears from group 2 (B = 0): its set is {Pice_gla}, in 3_211
  cd2 <- data.table::copy(ls$cohortData)[speciesCode == "Popu_tre", B := 0L]
  out <- cls(toyInventory(), cd2, ls$pixelGroupMap)
  expect_identical(out$curveID[9:16], rep("Pice_gla|Pice_gla|3_211", 8L))
})

test_that("bareGroundKeys: species set is B > 0, lead is most B, ties alphabetical, hs ignored", {
  cd <- data.table(pixelGroup = c(1L, 1L, 1L, 2L, 2L, 3L), speciesCode = c("Pinu_con", "Abie_las", "Betu_pap", "Pinu_con", "Abie_las", "Betu_pap"),
                   ecoregionGroup = c("3_210", "3_210", "3_210", "3_210", "3_210", "3_211"),
                   B = c(100L, 100L, 0L, 5L, 50L, 7L))
  k <- bareGroundKeys(cd, c("Abie_las|Abie_las+Pinu_con.hs|3_210"))
  expect_identical(k$pixelGroup, 1:3)
  expect_identical(k$curveID, c("Abie_las|Abie_las+Pinu_con|3_210", "Abie_las|Abie_las+Pinu_con|3_210",
                                "Betu_pap|Betu_pap|3_211"))
  # an existing plain curve for the set is used, whatever its lead label
  k2 <- bareGroundKeys(cd, c("Pinu_con|Abie_las+Pinu_con|3_210"))
  expect_identical(k2$curveID[1:2], rep("Pinu_con|Abie_las+Pinu_con|3_210", 2L))
  # cohorts of one species add up
  cd3 <- data.table(pixelGroup = 1L, speciesCode = c("A_a", "A_a", "B_b"), ecoregionGroup = "e", B = c(3L, 3L, 5L))
  expect_identical(bareGroundKeys(cd3, character())$curveID, "A_a|A_a+B_b|e")
})

test_that("a pixel group with no table gets an ID absent from available; no B or no group stops", {
  ls <- toyLandscape()
  cd <- rbind(ls$cohortData,
              data.table(pixelGroup = 3L, speciesCode = factor(c("Pice_gla", "Popu_tre", "Abie_las")),
                         ecoregionGroup = factor("3_210"), age = 1L, B = c(30L, 20L, 10L)),
              fill = TRUE)
  pgm <- ls$pixelGroupMap
  terra::values(pgm) <- c(rep(1L, 7), 3L, rep(2L, 8))
  cls <- makeBareGroundClassifier(ids)
  out <- cls(toyInventory(), cd, pgm)
  expect_identical(out$curveID[8], "Pice_gla|Abie_las+Pice_gla+Popu_tre|3_210")
  expect_false(out$curveID[8] %in% ids)
  # pixel group 0 or without cohorts, with a leading species and age: stops, with the count
  pgm0 <- ls$pixelGroupMap
  terra::values(pgm0) <- c(0L, rep(1L, 15))
  expect_error(cls(toyInventory(), ls$cohortData, pgm0), "1 pixel.*pixel group")
  noB <- data.table::copy(ls$cohortData)[, B := 0L]
  expect_error(cls(toyInventory(), noB, ls$pixelGroupMap), "16 pixel")
  # but not for a pixel without leading species
  inv <- toyInventory(); inv[1, leadingSpecies := NA_character_]
  expect_silent(cls(inv, ls$cohortData, pgm0))
})

test_that("a pixel group in two ecoregions stops", {
  ls <- toyLandscape()
  cd <- data.table::copy(ls$cohortData)[3, ecoregionGroup := "3_210"]
  expect_error(bareGroundKeys(cd, ids), "two ecoregions")
})

test_that("the classifier's environment does not carry the module or a simList", {
  cls <- makeBareGroundClassifier(ids)
  expect_identical(parent.env(environment(cls)), globalenv())
})

test_that("curve areas count the pixels of the tables' curves", {
  ls <- toyLandscape()
  a <- bareGroundCurveArea(c(ids, "Pice_gla|Pice_gla+Popu_tre.hs|3_211"), ls$yieldTablesId, toyYieldTables(),
                           toyEcoregions())
  expect_identical(a, stats::setNames(c(8, 8), ids))
})
