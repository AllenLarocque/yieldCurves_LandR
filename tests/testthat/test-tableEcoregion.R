test_that("tableEcoregion() gives each table the ecoregion of its pixels", {
  ls <- toyLandscape()
  res <- tableEcoregion(ls$yieldTablesId, ls$pixelGroupMap, ls$cohortData)
  expect_s3_class(res, "data.table")
  expect_named(res, c("yieldTableIndex", "ecoregionGroup"))
  expect_identical(res$yieldTableIndex, 1:2)
  expect_identical(as.character(res$ecoregionGroup), c("3_210", "3_211"))
})

test_that("tableEcoregion() ignores a pixel whose pixel group is 0 or has no cohorts", {
  ls <- toyLandscape()
  v <- terra::values(ls$pixelGroupMap, mat = FALSE)
  v[1] <- 0L      # table 1 pixel in group 0
  v[16] <- 7L     # table 2 pixel in a group with no cohorts
  terra::values(ls$pixelGroupMap) <- v
  id <- data.table::copy(ls$yieldTablesId)
  id[pixelIndex == 1L, yieldTableIndex := 2L]    # would put table 2 in 3_210 if counted
  id[pixelIndex == 16L, yieldTableIndex := 1L]   # would put table 1 in 3_211 if counted
  res <- tableEcoregion(id, ls$pixelGroupMap, ls$cohortData)
  expect_identical(as.character(res$ecoregionGroup), c("3_210", "3_211"))
})

test_that("tableEcoregion() stops on a table with pixels in two ecoregions", {
  ls <- toyLandscape()
  id <- data.table::copy(ls$yieldTablesId)
  id[pixelIndex == 1L, yieldTableIndex := 2L]
  expect_error(tableEcoregion(id, ls$pixelGroupMap, ls$cohortData), "table 2.*two ecoregions")
})

test_that("tableEcoregion() stops on a table none of whose pixels has cohorts", {
  ls <- toyLandscape()
  v <- terra::values(ls$pixelGroupMap, mat = FALSE)
  v[1:8] <- 0L
  terra::values(ls$pixelGroupMap) <- v
  expect_error(tableEcoregion(ls$yieldTablesId, ls$pixelGroupMap, ls$cohortData),
               "table 1.*no pixel")
})

test_that("tableEcoregion() stops on a pixel group in two ecoregions", {
  ls <- toyLandscape()
  ls$cohortData[3, ecoregionGroup := "3_210"]
  expect_error(tableEcoregion(ls$yieldTablesId, ls$pixelGroupMap, ls$cohortData),
               "pixel group 2.*two ecoregions")
})
