# Fallbacks for bare-ground curve IDs (published as sim$curveFallbacks), for
# integrationSchemas::resolveCurves(fallbacks = ).

# makeBareGroundFallbacks(curveArea): function(curveID, available) giving the candidates for a
# curve ID that is not available, best first, with attribute "reason" (same length):
#  1. the plain curves of the same ecoregion, by descending species-set overlap
#     |A and B| / |A or B| (curves sharing no species score 0 and come last); ties: the same
#     leading species first, then the larger curveArea, then by ID   reason "species set";
#  2. the curves of the same species set in other ecoregions, by ID   reason "ecoregion".
# Only plain curves are offered: head-start (.hs) IDs in `available` are never candidates, and an
# ID that is not of the form <lead>|<set>|<ecoregion>, or is a head-start ID, has none. A curve
# Any plain curve of the ecoregion is a candidate, so resolveCurves()' generic curve (which could be a
# head-start one) is reached only when the ecoregion has none.
#   curveArea  named numeric: area by curve ID (bareGroundCurveArea()); IDs not in it count 0
makeBareGroundFallbacks <- function(curveArea) {
  if (!is.numeric(curveArea) || (length(curveArea) && (is.null(names(curveArea)) || anyNA(names(curveArea)))))
    stop("curveArea must be a named numeric (names are curve IDs)", call. = FALSE)
  env <- new.env(parent = globalenv())
  env$curveArea <- curveArea
  fn <- get("parseBareGroundID", mode = "function")
  environment(fn) <- env
  env$parseBareGroundID <- fn
  fallbacks <- function(curveID, available) {
    stopifnot(length(curveID) == 1L, !is.na(curveID))
    none <- structure(character(), reason = character())
    p <- parseBareGroundID(curveID)
    if (is.na(p$lead) || p$headstart) return(none)
    a <- parseBareGroundID(unique(as.character(available[!is.na(available)])))
    a <- a[!is.na(lead) & !headstart & curveID != p$curveID]
    if (!nrow(a)) return(none)
    mine <- p$set[[1L]]
    inter <- vapply(a$set, function(s) length(intersect(s, mine)), 1L)
    union <- vapply(a$set, function(s) length(union(s, mine)), 1L)
    area <- curveArea[a$curveID]
    area[is.na(area)] <- 0
    same <- a$ecoregion == p$ecoregion
    i1 <- which(same)
    i1 <- i1[order(-(inter[i1] / union[i1]), a$lead[i1] != p$lead, -area[i1], a$curveID[i1], method = "radix")]
    i2 <- which(!same & a$setText == p$setText)
    i2 <- i2[order(a$curveID[i2], method = "radix")]
    structure(c(a$curveID[i1], a$curveID[i2]),
              reason = c(rep("species set", length(i1)), rep("ecoregion", length(i2))))
  }
  environment(fallbacks) <- env
  fallbacks
}
