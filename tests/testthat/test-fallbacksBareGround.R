av <- c("Pice_gla|Pice_gla|3_210", "Pice_gla|Pice_gla+Popu_tre|3_210", "Popu_tre|Popu_tre|3_210",
        "Pice_gla|Pice_gla+Popu_tre|3_211", "Abie_las|Abie_las|3_210",
        "Pice_gla|Pice_gla+Popu_tre.hs|3_210", "Pice_gla|Pice_gla.hs|3_210", "Betu_pap|Betu_pap|3_210")
missing <- "Pice_gla|Abie_las+Pice_gla+Popu_tre|3_210"
noArea <- stats::setNames(numeric(), character())

test_that("same ecoregion by species-set overlap; ties by lead, then area, then ID; no head-start", {
  area <- c("Popu_tre|Popu_tre|3_210" = 5, "Abie_las|Abie_las|3_210" = 1)
  cand <- makeBareGroundFallbacks(area)(missing, av)
  expect_identical(as.character(cand),
                   c("Pice_gla|Pice_gla+Popu_tre|3_210",   # 2/3
                     "Pice_gla|Pice_gla|3_210",            # 1/3, same lead
                     "Popu_tre|Popu_tre|3_210",            # 1/3, larger area
                     "Abie_las|Abie_las|3_210",            # 1/3
                     "Betu_pap|Betu_pap|3_210"))           # 0: no species in common, last
  expect_identical(attr(cand, "reason"), rep("species set", 5L))
  # without areas, ties end by ID
  c0 <- makeBareGroundFallbacks(noArea)(missing, av)
  expect_identical(as.character(c0)[3:4], c("Abie_las|Abie_las|3_210", "Popu_tre|Popu_tre|3_210"))
})

test_that("a stand sharing no species with any curve of its ecoregion still gets a plain curve of it, not the generic one", {
  f <- makeBareGroundFallbacks(noArea)
  cand <- f("Quer_rub|Quer_rub|3_210", av)
  expect_identical(attr(cand, "reason"), rep("species set", 5L))
  expect_identical(as.character(cand)[1:2], c("Abie_las|Abie_las|3_210", "Betu_pap|Betu_pap|3_210"))
  expect_false(any(grepl(".hs", cand, fixed = TRUE)))
  # no curve in the ecoregion at all: nothing from this ecoregion (the same set elsewhere only)
  expect_length(f("Quer_rub|Quer_rub|9_9", av), 0L)
})

test_that("then the same set in other ecoregions, sorted, with reason ecoregion", {
  av2 <- c(av, "Pice_gla|Abie_las+Pice_gla+Popu_tre|3_212", "Abie_las|Abie_las+Pice_gla+Popu_tre|3_211")
  cand <- makeBareGroundFallbacks(noArea)(missing, av2)
  n <- length(cand)
  expect_identical(as.character(cand)[(n - 1):n],
                   c("Abie_las|Abie_las+Pice_gla+Popu_tre|3_211", "Pice_gla|Abie_las+Pice_gla+Popu_tre|3_212"))
  expect_identical(attr(cand, "reason")[(n - 1):n], c("ecoregion", "ecoregion"))
  expect_false(any(grepl(".hs", cand, fixed = TRUE)))
})

test_that("a head-start or malformed ID has no candidates; head-start never offered for a plain ID", {
  f <- makeBareGroundFallbacks(noArea)
  expect_length(f("Pice_gla|Pice_gla+Popu_tre.hs|3_211", av), 0L)
  expect_length(f("nonsense", av), 0L)
  expect_identical(attr(f("nonsense", av), "reason"), character())
  expect_length(f(missing, character()), 0L)
  hsOnly <- c("Pice_gla|Pice_gla.hs|3_210")
  expect_length(f(missing, hsOnly), 0L)
})

test_that("it works through integrationSchemas::resolveCurves(), with the classifier", {
  ls <- toyLandscape()
  cd <- rbind(ls$cohortData,
              data.table::data.table(pixelGroup = 3L, speciesCode = factor(c("Pice_gla", "Popu_tre", "Abie_las")),
                                     ecoregionGroup = factor("3_210"), age = 1L, B = c(30L, 20L, 10L)),
              fill = TRUE)
  pgm <- ls$pixelGroupMap
  terra::values(pgm) <- c(rep(1L, 7), 3L, rep(2L, 8))
  curves <- c("Pice_gla|Pice_gla|3_210", "Pice_gla|Pice_gla+Popu_tre|3_211",
              "Pice_gla|Pice_gla+Popu_tre|3_210", "Pice_gla|Pice_gla+Popu_tre.hs|3_210")
  inv <- data.table::data.table(pixelIndex = 1:16, standID = 1:16, year = 2020L, age = 50,
                                yearsSinceDisturbance = NA_integer_, leadingSpecies = "Pice_gla",
                                stratum = NA_character_, curveID = NA_character_, volume = NA_real_)
  out <- makeBareGroundClassifier(curves)(inv, cd, pgm)
  expect_silent(integrationSchemas::validateStandInventory(out))
  r <- integrationSchemas::resolveCurves(out$curveID, 1, curves, fallbacks = makeBareGroundFallbacks(noArea))
  expect_identical(r$curveID, missing)
  expect_identical(r$usedCurveID, "Pice_gla|Pice_gla+Popu_tre|3_210")
  expect_identical(r$reason, "species set")
  expect_identical(r$area, 1)
})
