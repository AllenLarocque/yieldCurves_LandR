# Grouping of grown curves (curves from cohorts): the pixel groups grown on from their cohorts
# (growFromCohorts()) are grouped, within strata, into nCurveGroups curves for ws3 (more when there
# are more strata: one per stratum at least).

# allotGroups(): how many groups each stratum gets, in proportion to its pixels, by largest
# remainder, at least one each.
#   nPixels: numeric, pixels of each stratum (> 0), named or not
#   n:       the number of groups, >= length(nPixels)
# A stratum whose quota (n * share) is below 1 gets exactly 1, and the others share the rest in
# proportion to their pixels (repeated until every remaining quota is at least 1); the remaining
# strata get the floor of their quota, and the groups left over go one each to the largest
# remainders (ties: more pixels first, then the stratum's position). Returns an integer vector
# summing to n, in the order of nPixels (names kept).
allotGroups <- function(nPixels, n) {
  s <- length(nPixels)
  if (!s) return(integer())
  if (anyNA(nPixels) || any(nPixels <= 0)) stop("allotGroups: nPixels must be > 0", call. = FALSE)
  if (n < s)
    stop("nCurveGroups = ", n, " is too small: the strata (ecoregion x leading species x age class) ",
         "needs at least ", s, " groups, one per stratum", call. = FALSE)
  out <- integer(s)
  free <- rep(TRUE, s)
  left <- n
  repeat {
    q <- left * nPixels / sum(nPixels[free])
    low <- free & q < 1
    if (!any(low)) break
    out[low] <- 1L
    free[low] <- FALSE
    left <- n - sum(out)
  }
  if (any(free)) {
    q <- left * nPixels[free] / sum(nPixels[free])
    base <- floor(q + 1e-9)
    extra <- left - sum(base)
    idx <- which(free)
    if (extra > 0) {
      ord <- order(-(q - base), -nPixels[free], seq_along(q))
      base[ord[seq_len(extra)]] <- base[ord[seq_len(extra)]] + 1
    }
    out[idx] <- as.integer(base)
  }
  names(out) <- names(nPixels)
  out
}

# raiseCurveGroups(): the number of groups to use: nCurveGroups, or the number of strata when
# there are more (each stratum needs a group), with one warning naming both numbers.
#   strata: character, the stratum of each pixel group (pixelGroupStrata()$stratum; repeats
#           allowed): counted from the cohorts, before any growth
#   nCurveGroups: the target number of groups
# Returns an integer.
raiseCurveGroups <- function(strata, nCurveGroups) {
  nCurveGroups <- as.integer(nCurveGroups)
  nStrata <- length(unique(strata))
  if (nStrata <= nCurveGroups) return(nCurveGroups)
  warning("nCurveGroups (", nCurveGroups, ") is below the number of strata (", nStrata,
          ", ecoregion x leading species x age class): ", nStrata,
          " curve groups are used, one per stratum", call. = FALSE)
  nStrata
}

# groupCurves(): the group of each grown pixel group.
#   grown:  data.table(pixelGroup, t, speciesCode, B) (growFromCohorts())
#   strata: data.table(pixelGroup, stratum, nPixels): each pixel group's stratum (ecoregion x
#           leading species x age class, pixelGroupStrata()) and its pixels; only these pixel groups
#           are grouped, and each must be in `grown`
#   nCurveGroups: the target number of groups; raised to the number of strata when below it, with a
#           warning (raiseCurveGroups(); the fromCohorts event raises it before the growth)
# Groups are allotted to strata by allotGroups(). Within a stratum, the members are grouped on their total
# biomass at every saved t with stats::kmeans(algorithm = "Hartigan-Wong", iter.max = 50), the
# initial centres being the members at evenly spaced quantiles of biomass at the horizon (the
# distinct trajectories ordered by biomass at the horizon, then at the earlier t): no random draw,
# so the result is the same on every call and .Random.seed is not touched. A stratum with no more
# distinct trajectories than groups gives each distinct trajectory its own group (identical
# trajectories share one). kmeans' warnings (e.g. "did not converge in 50 iterations") are
# collected and given as one warning at the end, naming the strata. Groups are numbered 1.. over
# all strata: strata in sorted order, and
# within a stratum by ascending mean biomass at the horizon.
# Returns data.table(pixelGroup, group), ordered by pixelGroup.
groupCurves <- function(grown, strata, nCurveGroups) {
  if (length(nCurveGroups) != 1L || is.na(nCurveGroups) || nCurveGroups < 1)
    stop("nCurveGroups must be a single number >= 1", call. = FALSE)
  st <- data.table::as.data.table(strata)
  miss <- setdiff(c("pixelGroup", "stratum", "nPixels"), names(st))
  if (length(miss)) stop("strata lacks the column(s): ", paste(miss, collapse = ", "), call. = FALSE)
  st <- st[, list(pixelGroup = as.integer(pixelGroup), stratum = as.character(stratum),
                  nPixels = as.numeric(nPixels))]
  if (anyDuplicated(st$pixelGroup)) stop("strata: a pixel group is listed twice", call. = FALSE)
  if (!nrow(st)) return(data.table::data.table(pixelGroup = integer(), group = integer()))
  tot <- data.table::as.data.table(grown)[, list(B = sum(as.numeric(B))), by = list(pixelGroup, t)]
  ts <- sort(unique(tot$t))
  absent <- setdiff(st$pixelGroup, tot$pixelGroup)
  if (length(absent))
    stop("groupCurves: pixel group(s) ", paste(utils::head(absent, 5L), collapse = ", "),
         " of strata are not in grown", call. = FALSE)
  wide <- data.table::dcast(tot[pixelGroup %in% st$pixelGroup], pixelGroup ~ t, value.var = "B", fill = 0)
  mat <- as.matrix(wide[, -1L, with = FALSE])
  rownames(mat) <- wide$pixelGroup

  perStratum <- st[, list(n = sum(nPixels)), by = stratum][order(stratum)]
  k <- allotGroups(stats::setNames(perStratum$n, perStratum$stratum),
                   raiseCurveGroups(perStratum$stratum, nCurveGroups))
  h <- ncol(mat)   # the horizon's column
  offset <- 0L
  warned <- list()
  out <- vector("list", nrow(perStratum))
  for (i in seq_len(nrow(perStratum))) {
    pg <- sort(st$pixelGroup[st$stratum == perStratum$stratum[i]])
    x <- mat[as.character(pg), , drop = FALSE]
    rowKey <- do.call(paste, c(lapply(seq_len(ncol(x)), function(j) x[, j]), sep = " "))
    distinct <- x[!duplicated(rowKey), , drop = FALSE]
    distinctKey <- rowKey[!duplicated(rowKey)]
    # distinct trajectories by biomass at the horizon, then at the earlier t
    o <- do.call(order, rev(lapply(seq_len(h), function(j) distinct[, j])))
    distinct <- distinct[o, , drop = FALSE]
    distinctKey <- distinctKey[o]
    nd <- nrow(distinct)
    if (nd <= k[[i]]) {
      cl <- match(rowKey, distinctKey)
    } else if (k[[i]] == 1L) {
      cl <- rep(1L, nrow(x))
    } else {
      pos <- unique(as.integer(round(1 + (seq_len(k[[i]]) - 1) * (nd - 1) / (k[[i]] - 1))))
      km <- withCallingHandlers(
        stats::kmeans(x, centers = distinct[pos, , drop = FALSE], iter.max = 50L,
                      algorithm = "Hartigan-Wong"),
        warning = function(w) {
          warned[[length(warned) + 1L]] <<- c(perStratum$stratum[i], conditionMessage(w))
          invokeRestart("muffleWarning")
        })
      cl <- km$cluster
    }
    # renumber by ascending mean biomass at the horizon (ties: first cluster number)
    used <- sort(unique(cl))
    meanH <- vapply(used, function(c) mean(x[cl == c, h]), 0)
    rank <- match(cl, used[order(meanH, used)])
    out[[i]] <- data.table::data.table(pixelGroup = pg, group = offset + as.integer(rank))
    offset <- offset + length(used)
  }
  if (length(warned)) {
    w <- do.call(rbind, warned)
    st <- unique(w[, 1L])
    warning("groupCurves: stats::kmeans() warned in ", length(st), " stratum/strata (",
            paste(utils::head(st, 10L), collapse = ", "), if (length(st) > 10L) ", ...", "): ",
            paste(unique(w[, 2L]), collapse = "; "), call. = FALSE)
  }
  data.table::rbindlist(out)[order(pixelGroup)]
}
