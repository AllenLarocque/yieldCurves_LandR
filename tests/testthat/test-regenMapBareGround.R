test_that("bareGroundRegenMap: every plain curve maps to its head-start twin; one row per curveID", {
  plain <- c("Pice_gla|Pice_gla|3_210", "Pice_gla|Pice_gla+Popu_tre|3_211")
  avail <- c(plain, hsCurveID(plain))
  fb <- makeBareGroundFallbacks(stats::setNames(c(5, 3), plain))
  m <- bareGroundRegenMap(plain, avail, fb)
  expect_s3_class(m, "data.table")
  expect_identical(names(m), c("curveID", "regenCurveID"))
  expect_identical(m$curveID, sort(plain))
  expect_identical(m$regenCurveID, hsCurveID(m$curveID))
  expect_false(anyDuplicated(m$curveID) > 0)
})

test_that("bareGroundRegenMap: a missing twin takes the first head-start fallback, else is left out", {
  plain <- c("Pice_gla|Pice_gla|3_210", "Pice_gla|Pice_gla+Popu_tre|3_211", "Abie_las|Abie_las|3_212")
  # head-start for the first only; the second falls back in its own ecoregion (none), the third likewise
  avail <- c(plain, hsCurveID(plain[1]))
  fb <- makeBareGroundFallbacks(stats::setNames(c(5, 3, 1), plain))
  m <- bareGroundRegenMap(plain, avail, fb)
  expect_identical(m$curveID, plain[1])
  # same ecoregion: the plain curve with no twin falls back to a candidate that has one
  plain2 <- c("Pice_gla|Pice_gla|3_210", "Pice_gla|Pice_gla+Popu_tre|3_210")
  avail2 <- c(plain2, hsCurveID(plain2[1]))
  fb2 <- makeBareGroundFallbacks(stats::setNames(c(5, 3), plain2))
  m2 <- bareGroundRegenMap(plain2, avail2, fb2)
  expect_identical(m2[curveID == plain2[2], regenCurveID], hsCurveID(plain2[1]))
  expect_identical(nrow(m2), 2L)
})

test_that("bareGroundRegenMap: a curve with no twin in its ecoregion takes the .hs curve of the same set in another ecoregion", {
  plain <- c("Pice_gla|Pice_gla|3_210", "Pice_gla|Pice_gla|3_211")
  avail <- c(plain, hsCurveID(plain[2]))
  fb <- makeBareGroundFallbacks(stats::setNames(c(5, 3), plain))
  expect_identical(as.character(fb(plain[1], avail)), plain[2])
  expect_identical(attr(fb(plain[1], avail), "reason"), "ecoregion")
  m <- bareGroundRegenMap(plain, avail, fb)
  expect_identical(m$curveID, plain)
  expect_identical(m$regenCurveID, rep(hsCurveID(plain[2]), 2L))
})
