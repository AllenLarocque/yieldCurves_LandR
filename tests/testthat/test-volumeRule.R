speciesBOf <- function(ids = c(a = "t1", b = "t2")) {
  yt <- toyYieldTables()
  data.table::setnames(yt, c("biomass"), c("biomass_gm2"))
  yt[, curveID := ifelse(yieldTableIndex == 1L, ids[["a"]], ids[["b"]])][, yieldTableIndex := NULL]
  yt[]
}
toyKeys <- function() biomassVolumeConversion::boudewynKeys(c("Pice_gla", "Popu_tre"))
vol <- function(sb, rule, keys = toyKeys(), minMerchAge = 15L)
  curveVolume(sb, rule, keys, "boudewynSplit", toyVolumeTables(), minMerchAge)

# one single-species conversion, as the package gives it
single <- function(species, age, AGB, minMerchAge = 15L) {
  k <- toyKeys()[speciesCode == species]
  x <- data.table::data.table(AGB = AGB, age = age, canfi_species = k$canfi_species,
                              juris_id = k$juris_id, ecozone = k$ecozone)
  biomassVolumeConversion::merchVolume(x, "boudewynSplit", tables = toyVolumeTables(),
                                       minMerchAge = minMerchAge)
}

test_that("curveVolume() returns curveID, age, volume, biomass, lowConfidence, lead", {
  res <- vol(speciesBOf(), "leadFixed")
  expect_named(res, c("curveID", "age", "volume", "biomass", "lowConfidence", "lead"))
  expect_identical(nrow(res), 2L * 101L)
  expect_identical(res$curveID, rep(c("t1", "t2"), each = 101L))
  expect_identical(res$age, rep(0:100, 2L))
  expect_type(res$lowConfidence, "logical")
})

test_that("biomass is the whole stand in Mg/ha (g/m2 / 100); volume is 0 before minMerchAge", {
  res <- vol(speciesBOf(), "leadFixed")
  t2 <- res[curveID == "t2"]
  expect_equal(t2[age == 100L, biomass], (toyPice[101] + toyPopu[101]) / 100)
  expect_equal(t2[age == 40L, biomass], (toyPice[41] + toyPopu[41]) / 100)
  expect_true(all(res[age < 15L, volume] == 0))
  expect_true(all(res[age >= 15L, volume] > 0))
  expect_true(all(res[age == 0L, biomass] == 0))
})

test_that("at an age where aspen leads, leadEachAge uses aspen keys and leadFixed spruce keys", {
  sb <- speciesBOf()
  each <- vol(sb, "leadEachAge")[curveID == "t2"]
  fixed <- vol(sb, "leadFixed")[curveID == "t2"]
  ## age 40: aspen 4000 g/m2, spruce 2000 -> aspen leads; the peak (age 100) is led by spruce
  expect_identical(each[age == 40L, lead], "Popu_tre")
  expect_identical(each[age == 100L, lead], "Pice_gla")
  expect_true(all(fixed$lead == "Pice_gla"))
  tot40 <- (toyPice[41] + toyPopu[41]) / 100
  expect_equal(each[age == 40L, volume], single("Popu_tre", 40L, tot40)$vol)
  expect_equal(fixed[age == 40L, volume], single("Pice_gla", 40L, tot40)$vol)
  expect_false(isTRUE(all.equal(each[age == 40L, volume], fixed[age == 40L, volume])))
  ## same total biomass in every rule
  expect_equal(each$biomass, fixed$biomass)
})

test_that("the lead of a one-species curve is that species; ties go alphabetically", {
  res <- vol(speciesBOf(), "leadFixed")
  expect_true(all(res[curveID == "t1", lead] == "Pice_gla"))
  tie <- data.table::data.table(curveID = "x", age = c(0L, 0L, 50L, 50L),
                                speciesCode = c("Pice_gla", "Popu_tre", "Pice_gla", "Popu_tre"),
                                biomass_gm2 = c(0, 0, 3000, 3000))
  expect_identical(vol(tie, "leadFixed")[age == 50L, lead], "Pice_gla")
  expect_identical(vol(tie, "leadEachAge")[age == 50L, lead], "Pice_gla")
})

test_that("leadFixed takes the peak total biomass's lead; the earliest peak age wins a tie", {
  sb <- data.table::data.table(curveID = "x", age = rep(c(0L, 30L, 60L), each = 2L),
                               speciesCode = rep(c("Pice_gla", "Popu_tre"), 3L),
                               biomass_gm2 = c(0, 0, 1000, 4000, 4000, 1000))
  ## total is 5000 at ages 30 and 60: age 30 (aspen) is the peak
  expect_true(all(vol(sb, "leadFixed")$lead == "Popu_tre"))
})

test_that("perSpecies volume is the sum of two single-species merchVolume() calls", {
  res <- vol(speciesBOf(), "perSpecies")[curveID == "t2"]
  for (a in c(30L, 40L, 70L, 100L)) {
    sp <- single("Pice_gla", a, toyPice[a + 1] / 100)$vol
    po <- single("Popu_tre", a, toyPopu[a + 1] / 100)$vol
    expect_equal(res[age == a, volume], sp + po)
  }
  expect_true(all(is.na(res$lead)))
  expect_equal(res[age == 100L, biomass], (toyPice[101] + toyPopu[101]) / 100)
})

test_that("a species with no keys stops, naming it (lead rules: the lead; perSpecies: any)", {
  keys <- toyKeys()[speciesCode == "Pice_gla"]
  ## aspen is not the lead of the fixed rule here, so only perSpecies and leadEachAge need it
  expect_silent(vol(speciesBOf(), "leadFixed", keys = keys))
  expect_error(vol(speciesBOf(), "leadEachAge", keys = keys), "Popu_tre")
  expect_error(vol(speciesBOf(), "perSpecies", keys = keys), "Popu_tre")
  expect_error(vol(speciesBOf(), "leadFixed", keys = toyKeys()[speciesCode == "Popu_tre"]),
               "Pice_gla")
})

test_that("an unknown rule, missing columns or a bad minMerchAge stop", {
  expect_error(vol(speciesBOf(), "leadAny"), "volumeRule.*leadAny")
  expect_error(vol(speciesBOf()[, !"age"], "leadFixed"), "age")
  expect_error(vol(speciesBOf(), "leadFixed", minMerchAge = NA_integer_), "minMerchAge")
})

test_that("minMerchAge is passed to the conversion", {
  r15 <- vol(speciesBOf(), "leadFixed", minMerchAge = 15L)
  r60 <- vol(speciesBOf(), "leadFixed", minMerchAge = 60L)
  expect_true(all(r60[age < 60L, volume] == 0))
  expect_true(any(r15[age %in% 20:59, volume] > 0))
})
