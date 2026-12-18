test_that("bareGroundCurveID() joins lead, sorted species set and ecoregion", {
  expect_identical(bareGroundCurveID("Pinu_con", c("Popu_tre", "Pinu_con"), "3_210"),
                   "Pinu_con|Pinu_con+Popu_tre|3_210")
  expect_identical(bareGroundCurveID("Pinu_con", c("Popu_tre", "Pinu_con"), "3_210", headstart = TRUE),
                   "Pinu_con|Pinu_con+Popu_tre.hs|3_210")
})

test_that("the IDs pass biomass_ws3Harvest's key rules: no space, three non-empty parts", {
  id <- bareGroundCurveID("Pice_gla", c("Pice_gla", "Popu_tre"), "3_211")
  expect_false(grepl("\\s", id))
  parts <- strsplit(id, "|", fixed = TRUE)[[1]]
  expect_length(parts, 3L)
  expect_true(all(nzchar(parts)))
})

test_that("bareGroundCurveID() is vectorised over curves (set as a list)", {
  ids <- bareGroundCurveID(c("Pice_gla", "Popu_tre"), list("Pice_gla", c("Popu_tre", "Pice_gla")),
                           c("3_210", "3_211"))
  expect_identical(ids, c("Pice_gla|Pice_gla|3_210", "Popu_tre|Pice_gla+Popu_tre|3_211"))
})

test_that("bareGroundCurveID() stops on a lead outside the set and on forbidden characters", {
  expect_error(bareGroundCurveID("Abie_las", c("Pice_gla"), "3_210"), "Abie_las.*not in the set")
  expect_error(bareGroundCurveID("Pice_gla", "Pice_gla", "3 210"), "ecoregion.*3 210")
  expect_error(bareGroundCurveID("Pice_gla", "Pice_gla", "3|210"), "ecoregion")
  expect_error(bareGroundCurveID("Pice_gla", "Pice_gla", "3_210?"), "ecoregion")
  expect_error(bareGroundCurveID("Pice_gla", "Pice_gla", NA_character_), "ecoregion")
  expect_error(bareGroundCurveID("Pice_gla", "Pice gla", "3_210"), "species")
})
