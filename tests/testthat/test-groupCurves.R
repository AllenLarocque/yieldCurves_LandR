# groupCurves(): grouping grown pixel groups into at most nCurveGroups curves, within strata.

# A toy grown table: pixel groups 1..nA in stratum A, then B, then C, one species, saved at t = 0,
# 5, 10; every pixel group has its own trajectory (B grows with the pixel group's number).
toyGrown <- function(nA = 20L, nB = 10L, nC = 5L, pixA = 56, pixB = 29, pixC = 15) {
  pg <- seq_len(nA + nB + nC)
  stratum <- rep(c("A", "B", "C"), c(nA, nB, nC))
  nPixels <- c(rep(pixA / nA, nA), rep(pixB / nB, nB), rep(pixC / nC, nC))
  grown <- data.table::CJ(pixelGroup = pg, t = c(0L, 5L, 10L))
  grown[, `:=`(speciesCode = "Pice_gla", B = 1000 + 37 * pixelGroup + (10 + pixelGroup %% 7) * t * pixelGroup)]
  list(grown = grown[], strata = data.table::data.table(pixelGroup = pg, stratum = stratum, nPixels = nPixels))
}

test_that("allotGroups: largest remainder, at least one each (hand-computed)", {
  ## quotas 5.6, 2.9, 1.5: floors 5, 2, 1; the 2 left go to the remainders .9 and .6
  expect_identical(allotGroups(c(A = 56, B = 29, C = 15), 10L), c(A = 6L, B = 3L, C = 1L))
  ## quotas 9, 0.8, 0.2: B and C get 1 each, A the 8 left
  expect_identical(allotGroups(c(90, 8, 2), 10L), c(8L, 1L, 1L))
  ## equal remainders: more pixels first
  expect_identical(allotGroups(c(50, 30, 20), 5L), c(3L, 1L, 1L))
  expect_error(allotGroups(c(1, 1, 1), 2L), "needs at least 3")
})

test_that("groupCurves: 3 strata, 10 groups: the allotment, groups within strata", {
  toy <- toyGrown()
  g <- groupCurves(toy$grown, toy$strata, 10L)
  expect_identical(names(g), c("pixelGroup", "group"))
  expect_identical(g$pixelGroup, toy$strata$pixelGroup)
  per <- toy$strata[g, on = "pixelGroup"][, list(n = data.table::uniqueN(group)), by = stratum]
  expect_identical(per$n, c(6L, 3L, 1L))
  ## no group crosses strata; groups are numbered 1..10
  expect_true(all(toy$strata[g, on = "pixelGroup"][, data.table::uniqueN(stratum), by = group]$V1 == 1L))
  expect_identical(sort(unique(g$group)), 1:10)
})

test_that("groupCurves: nCurveGroups below the number of strata: one group per stratum, a warning", {
  toy <- toyGrown()
  expect_warning(g <- groupCurves(toy$grown, toy$strata, 2L),
                 "nCurveGroups \\(2\\).*strata \\(3,")
  expect_identical(sort(unique(g$group)), 1:3)
  expect_true(all(toy$strata[g, on = "pixelGroup"][, data.table::uniqueN(group), by = stratum]$V1 == 1L))
})

test_that("raiseCurveGroups: nCurveGroups, or the number of strata with one warning naming both", {
  st <- c("1/Pice_gla/0003", "1/Pice_gla/0003", "1/Pinu_con/0008", "2/Pice_gla/0003")
  expect_silent(n <- raiseCurveGroups(st, 3L))
  expect_identical(n, 3L)
  expect_identical(raiseCurveGroups(st, 1000L), 1000L)
  w <- list()
  n <- withCallingHandlers(raiseCurveGroups(st, 2L),
                           warning = function(w_) { w[[length(w) + 1L]] <<- conditionMessage(w_)
                                                    invokeRestart("muffleWarning") })
  expect_identical(n, 3L)
  expect_length(w, 1L)
  expect_match(w[[1L]], "nCurveGroups \\(2\\).*strata \\(3,")
  expect_identical(raiseCurveGroups(character(), 5L), 5L)
})

test_that("groupCurves: same result on two calls; .Random.seed unchanged", {
  toy <- toyGrown(nA = 200L)
  set.seed(42)
  s <- .Random.seed
  a <- groupCurves(toy$grown, toy$strata, 10L)
  expect_identical(.Random.seed, s)
  b <- groupCurves(toy$grown, toy$strata, 10L)
  expect_identical(a, b)
  expect_identical(.Random.seed, s)
})

test_that("groupCurves: fewer distinct members than groups: each its own group", {
  toy <- toyGrown(nA = 20L, nB = 2L, nC = 5L, pixA = 20, pixB = 60, pixC = 20)
  g <- toy$strata[groupCurves(toy$grown, toy$strata, 10L), on = "pixelGroup"]
  expect_identical(g[stratum == "B", data.table::uniqueN(group)], 2L)
  ## identical trajectories share one group
  toy$grown[pixelGroup == 22L, B := toy$grown[pixelGroup == 21L, B]]
  g <- toy$strata[groupCurves(toy$grown, toy$strata, 10L), on = "pixelGroup"]
  expect_identical(g[stratum == "B", data.table::uniqueN(group)], 1L)
})

test_that("groupCurves: similar trajectories end up together", {
  ## two clusters far apart in one stratum, two groups
  grown <- data.table::CJ(pixelGroup = 1:10, t = c(0L, 10L))
  grown[, `:=`(speciesCode = "Pice_gla", B = ifelse(pixelGroup <= 5L, 100, 10000) + pixelGroup + t)]
  strata <- data.table::data.table(pixelGroup = 1:10, stratum = "A", nPixels = 1)
  g <- groupCurves(grown, strata, 2L)
  expect_identical(g$group, rep(1:2, each = 5L))
})

test_that("groupCurves: a pixel group of strata not in grown stops", {
  toy <- toyGrown()
  expect_error(groupCurves(toy$grown[pixelGroup != 3L], toy$strata, 10L), "pixel group.*3.*not in grown")
})

test_that("groupCurves: kmeans warnings come as one warning naming the strata", {
  toy <- toyGrown(nA = 200L, nB = 50L)
  kmeansReal <- stats::kmeans
  testthat::local_mocked_bindings(
    kmeans = function(...) { warning("did not converge in 50 iterations"); kmeansReal(...) },
    .package = "stats")
  w <- testthat::capture_warnings(g <- groupCurves(toy$grown, toy$strata, 10L))
  expect_length(w, 1L)
  expect_match(w, "2 stratum/strata \\(A, B\\).*did not converge in 50 iterations")
  ## the grouping itself is unchanged
  testthat::local_mocked_bindings(kmeans = kmeansReal, .package = "stats")
  expect_identical(g, groupCurves(toy$grown, toy$strata, 10L))
})
