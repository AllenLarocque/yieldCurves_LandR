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

test_that("checkCurveSettings(): the four supported pairs; landrFromCohorts with NA stops", {
  expect_identical(checkCurveSettings("landrMixFromBareGround", NA_character_), list(headstart = FALSE))
  expect_identical(checkCurveSettings("landrMixFromBareGround", "landrMixHeadstart"), list(headstart = TRUE))
  expect_identical(checkCurveSettings("landrFromCohorts", "landrMixFromBareGround"), list(headstart = FALSE))
  expect_identical(checkCurveSettings("landrFromCohorts", "landrMixHeadstart"), list(headstart = TRUE))
  expect_error(checkCurveSettings("landrFromCohorts", NA_character_), "landrFromCohorts.*NA.*not a supported pair")
})

test_that("checkFromCohortsSettings(): whole numbers >= 1; horizon and saveInterval may be NA", {
  ok <- list(nCurveGroups = 1000L, ageClassWidth = 10L, ws3PeriodLength = 10L, ws3Horizon = 10L,
             horizon = NA_integer_, saveInterval = NA_integer_)
  expect_true(checkFromCohortsSettings(ok))
  expect_error(checkFromCohortsSettings(modifyList(ok, list(nCurveGroups = 0L))), "nCurveGroups")
  expect_error(checkFromCohortsSettings(modifyList(ok, list(ageClassWidth = 2.5))), "ageClassWidth")
  expect_error(checkFromCohortsSettings(modifyList(ok, list(ws3PeriodLength = NA_integer_))), "ws3PeriodLength")
  expect_error(checkFromCohortsSettings(modifyList(ok, list(horizon = 0L))), "horizon")
})

test_that("checkFromCohortsSchedule(): age classes, the period, and the event order", {
  own <- list(ageClassWidth = 10L, ws3PeriodLength = 10L)
  ok <- list(standInventory_LandR = list(inventoryPriority = 2),
             biomass_ws3Harvest = list(planPriority = 2.25, ws3PeriodLength = 10L))
  both <- c("standInventory_LandR", "biomass_ws3Harvest")
  expect_true(checkFromCohortsSchedule(own, both, ok))
  expect_true(checkFromCohortsSchedule(modifyList(own, list(ageClassWidth = 20L)), character(), list()))
  expect_error(checkFromCohortsSchedule(modifyList(own, list(ageClassWidth = 15L)), character(), list()),
               "ageClassWidth \\(15\\).*ws3PeriodLength \\(10\\)")
  ## the period must be biomass_ws3Harvest's
  expect_error(checkFromCohortsSchedule(own, "biomass_ws3Harvest",
                                        list(biomass_ws3Harvest = list(ws3PeriodLength = 5L))),
               "ws3PeriodLength \\(10\\) differs from biomass_ws3Harvest's \\(5\\)")
  ## equal priorities (both modules' defaults, 2): the plan may run before the build
  same <- modifyList(ok, list(biomass_ws3Harvest = list(planPriority = 2)))
  expect_error(checkFromCohortsSchedule(own, both, same), "planPriority = 2.25")
  expect_error(checkFromCohortsSchedule(own, both, modifyList(ok, list(standInventory_LandR =
                                                                         list(inventoryPriority = 1)))),
               "inventoryPriority = 1")
  ## one of the two modules alone: no order to check
  expect_true(checkFromCohortsSchedule(own, "standInventory_LandR", same))
  ## defaults of the other modules when their parameters are not in params(sim)
  expect_error(checkFromCohortsSchedule(own, both, list()), "planPriority = 2\\)")
})

test_that("checkSuccessionStep(): ws3PeriodLength a multiple of Biomass_core's successionTimestep", {
  expect_true(checkSuccessionStep(10L, 10))
  expect_true(checkSuccessionStep(20L, 10))
  expect_true(checkSuccessionStep(5L, 1))
  expect_error(checkSuccessionStep(5L, 10), "ws3PeriodLength \\(5\\).*successionTimestep \\(10\\)")
  expect_error(checkSuccessionStep(15L, 10), "ws3PeriodLength \\(15\\).*successionTimestep \\(10\\)")
})
