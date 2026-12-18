# Curves from cohorts (existingCurves = "landrFromCohorts"): at each ws3 plan every pixel group is
# grown on from its cohorts (growFromCohorts()), the grown pixel groups are grouped
# (groupCurves()), and each group becomes one curve, "<lead>|a<a0>g<n>|<ecoregion>". The stands
# get their group's curve through a classifier that remembers, by pixelIndex, the curve each pixel
# had at the last plan; clear-cut stands regenerate onto a bare-ground curve (regenMap()).

# isFromCohortsID(): is each ID a from-cohorts curve ID (middle part a<3 digits>g<2+ digits>)?
isFromCohortsID <- function(id) grepl("^[^|]+\\|a[0-9]{3}g[0-9]{2,}\\|[^|]+$", as.character(id))

# hsCurveID(): the head-start version of bare-ground curve IDs (".hs" appended to the set).
hsCurveID <- function(id) sub("^([^|]*\\|[^|]*)\\|", "\\1.hs|", as.character(id))

# pixelGroupStrata(): each pixel group with pixels in pixelGroupMap and cohorts in cohortData:
# ecoregion, leading species (most B summed over its cohorts; ties, and B all 0: first
# alphabetically), age (B-weighted mean age of its cohorts; the plain mean when B is all 0), nPixels
# (its cells in pixelGroupMap), and stratum (ecoregion x leading species x age class, the class
# being floor(age / ageClassWidth)). Stops on a pixel group in two ecoregions.
# Returns data.table(pixelGroup, ecoregion, lead, age, nPixels, stratum), ordered by pixelGroup.
pixelGroupStrata <- function(cohortData, pixelGroupMap, ageClassWidth) {
  if (length(ageClassWidth) != 1L || is.na(ageClassWidth) || ageClassWidth < 1)
    stop("ageClassWidth must be a single number >= 1", call. = FALSE)
  miss <- setdiff(c("pixelGroup", "speciesCode", "ecoregionGroup", "age", "B"), names(cohortData))
  if (length(miss)) stop("cohortData lacks the column(s): ", paste(miss, collapse = ", "), call. = FALSE)
  cd <- data.table::data.table(pixelGroup = as.integer(cohortData$pixelGroup),
                               speciesCode = as.character(cohortData$speciesCode),
                               ecoregion = as.character(cohortData$ecoregionGroup),
                               age = as.numeric(cohortData$age), B = as.numeric(cohortData$B))
  twice <- unique(cd[, list(pixelGroup, ecoregion)])[duplicated(pixelGroup), pixelGroup]
  if (length(twice))
    stop("cohortData: pixel group ", paste(utils::head(twice, 3L), collapse = ", "),
         " has cohorts in two ecoregions", call. = FALSE)
  pg <- terra::values(if (inherits(pixelGroupMap, "SpatRaster")) pixelGroupMap else terra::rast(pixelGroupMap),
                      mat = FALSE)
  pg <- pg[!is.na(pg) & pg > 0]
  nPix <- data.table::data.table(pixelGroup = as.integer(pg))[, list(nPixels = .N), by = pixelGroup]
  cd <- cd[pixelGroup %in% nPix$pixelGroup]
  sp <- cd[, list(B = sum(B)), by = list(pixelGroup, speciesCode)]
  data.table::setorderv(sp, c("pixelGroup", "B", "speciesCode"), c(1L, -1L, 1L))
  lead <- sp[!duplicated(pixelGroup), list(pixelGroup, lead = speciesCode)]
  out <- cd[, list(ecoregion = ecoregion[1L],
                   age = if (sum(B) > 0) sum(B * age) / sum(B) else mean(age)), by = pixelGroup]
  out <- out[lead, on = "pixelGroup"][nPix, on = "pixelGroup", nomatch = NULL]
  out[, stratum := paste(ecoregion, lead, sprintf("%04d", as.integer(floor(age / ageClassWidth))), sep = "/")]
  data.table::setcolorder(out, c("pixelGroup", "ecoregion", "lead", "age", "nPixels", "stratum"))
  out[order(pixelGroup)]
}

# groupCurveIDs(): the curve ID of each group.
#   groups: data.table(pixelGroup, group) (groupCurves())
#   ages:   data.table(pixelGroup, ecoregion, lead, age, nPixels) (pixelGroupStrata())
#   periodLength: ws3's period (years)
# A group's anchor is the age ws3 gives its stands: biomass_ws3Harvest floors a stand's age to a
# multiple of the period (ws3AgeClass()), so anchor = floor(a0 / periodLength) * periodLength, a0
# being the pixel-weighted mean age of the members. When the strata's age classes are a period wide
# (ageClassWidth = ws3PeriodLength), every member's floored age is the anchor. Its lead and
# ecoregion are those of most of its pixels (one each when the groups come from groupCurves(), which
# never crosses strata). The ID is "<lead>|a<anchor, 3 digits>g<n, 2 digits or more>|<ecoregion>",
# n numbering the groups of each ecoregion 1.. in the order of their group number, so IDs are unique.
# Returns data.table(group, curveID, anchor, lead, ecoregion, nPixels), ordered by group.
groupCurveIDs <- function(groups, ages, periodLength) {
  if (length(periodLength) != 1L || is.na(periodLength) || periodLength < 1)
    stop("periodLength must be a single number >= 1", call. = FALSE)
  m <- data.table::as.data.table(ages)[data.table::as.data.table(groups)[, list(pixelGroup, group)],
                                       on = "pixelGroup"]
  if (anyNA(m$nPixels))
    stop("groups: pixel group(s) ", paste(utils::head(m$pixelGroup[is.na(m$nPixels)], 5L), collapse = ", "),
         " have no row in ages", call. = FALSE)
  majority <- function(x, w) {
    s <- tapply(w, x, sum)
    names(s)[order(-s, names(s))][1L]
  }
  g <- m[, list(anchor = as.integer(floor(sum(age * nPixels) / sum(nPixels) / periodLength) * periodLength),
                lead = majority(lead, nPixels), ecoregion = majority(ecoregion, nPixels),
                nPixels = sum(nPixels)), by = group][order(group)]
  if (any(g$anchor > 999L)) stop("a group's age is above 999", call. = FALSE)
  .checkIdPart(g$lead, "lead species", "[[:space:]?|+]")
  .checkIdPart(g$ecoregion, "ecoregion", "[[:space:]?|]")
  g[, n := seq_len(.N), by = ecoregion]
  g[, curveID := sprintf("%s|a%03dg%02d|%s", lead, anchor, n, ecoregion)]
  g[, list(group, curveID, anchor, lead, ecoregion, nPixels)]
}

# fromCohortsCurves(): one yieldCurves curve per group.
#   grown:  data.table(pixelGroup, t, speciesCode, B) (growFromCohorts(), B in g/m2)
#   groups: data.table(pixelGroup, group) (groupCurves())
#   ages:   data.table(pixelGroup, ecoregion, lead, age, nPixels) (pixelGroupStrata())
#   periodLength: ws3's period (years), for the anchor (groupCurveIDs())
#   volumeRule, keysArgs, method, tables, minMerchAge, source: as for bareGroundCurves()
# A group's biomass of each species at each t is the pixel-weighted mean of its members' (a species
# a member lacks counts 0 for it); it is placed at age anchor + t (groupCurveIDs()), so ws3 reads
# the t = 0 values at the age it gives the group's stands, with one more row at age 0 holding the
# t = 0 values (none when the anchor is 0), and converted by curveVolume(). The members' rows are
# summed into (group, t, species) without a joined copy of `grown`.
# Returns the curves as bareGroundCurves() does (yieldCurves columns and lowConfidence), validated.
fromCohortsCurves <- function(grown, groups, ages, periodLength, volumeRule, keysArgs, method, tables,
                              minMerchAge, source = "yieldCurves_LandR") {
  ids <- groupCurveIDs(groups, ages, periodLength)
  members <- data.table::as.data.table(groups)[, list(pixelGroup, group)][
    data.table::as.data.table(ages)[, list(pixelGroup, nPixels)], on = "pixelGroup", nomatch = NULL]
  gr <- data.table::as.data.table(grown)
  absent <- setdiff(members$pixelGroup, gr$pixelGroup)
  if (length(absent))
    stop("fromCohortsCurves: pixel group(s) ", paste(utils::head(absent, 5L), collapse = ", "),
         " are not in grown", call. = FALSE)
  ## two vectors the length of grown (each row's group and pixel-weighted B), no joined copy
  idx <- match(gr$pixelGroup, members$pixelGroup)
  rowGroup <- members$group[idx]
  w <- as.numeric(gr$B) * as.numeric(members$nPixels)[idx]
  sb <- gr[, list(B = sum(w[.I])), by = list(group = rowGroup, t, speciesCode)][!is.na(group)]
  rm(idx, rowGroup, w)
  sb[ids, on = "group", `:=`(B = B / i.nPixels, anchor = i.anchor, curveID = i.curveID)]
  sb <- rbind(sb[t == 0L & anchor > 0L][, age := 0L], sb[, age := anchor + t])
  speciesB <- sb[, list(curveID, age = as.integer(age), speciesCode = as.character(speciesCode),
                        biomass_gm2 = B)]
  jurisdiction <- if (is.null(keysArgs$jurisdiction)) "BC" else keysArgs$jurisdiction
  ecozone <- if (is.null(keysArgs$ecozone)) NA_integer_ else keysArgs$ecozone
  keys <- biomassVolumeConversion::boudewynKeys(sort(unique(speciesB$speciesCode)),
                                                jurisdiction = jurisdiction, ecozone = ecozone)
  data.table::setorderv(speciesB, c("curveID", "age", "speciesCode"))
  speciesB <- speciesB[order(match(curveID, ids$curveID))]
  v <- curveVolume(speciesB, volumeRule, keys, method, tables, minMerchAge)
  asYieldCurves(v, source, method, jurisdiction)
}

# regenTarget(): for each bare-ground key, the bare-ground curve its stands regenerate onto: the
# key itself, else the first candidate of `fallbacks(key, available)` (makeBareGroundFallbacks());
# with headstart, the head-start (.hs) version of the first of those that has one in `available`.
# NA where none has. `available`: the bare-ground curve IDs (plain and .hs).
regenTarget <- function(key, available, headstart, fallbacks) {
  key <- as.character(key)
  u <- unique(key)
  hit <- vapply(u, function(k) {
    cands <- c(k, as.character(fallbacks(k, available)))
    want <- if (headstart) hsCurveID(cands) else cands
    want <- want[want %in% available]
    if (length(want)) want[[1L]] else NA_character_
  }, "", USE.NAMES = FALSE)
  hit[match(key, u)]
}

# regenMap(): the regenCurveMap of biomass_ws3Harvest: the curve each from-cohorts curve's
# clear-cut stands regenerate onto.
#   groups:      data.table(pixelGroup, curveID, nPixels): each pixel group's from-cohorts curve
#   keys:        data.table(pixelGroup, curveID): each pixel group's bare-ground key (bareGroundKeys())
#   available:   the bare-ground curve IDs in yieldCurves (plain, and .hs ones with head-start)
#   regenCurves: "landrMixFromBareGround" or "landrMixHeadstart"
#   fallbacks:   makeBareGroundFallbacks()'s function
# Per curve, the key holding most of its pixels (ties: first by ID); its regenTarget() (with
# headstart for landrMixHeadstart). Stops, naming the curves, when one has no target.
# Returns data.table(curveID, regenCurveID), one row per curve, ordered by curveID.
regenMap <- function(groups, keys, available, regenCurves, fallbacks) {
  if (!(length(regenCurves) == 1L && regenCurves %in% c("landrMixFromBareGround", "landrMixHeadstart")))
    stop("regenMap: regenCurves must be \"landrMixFromBareGround\" or \"landrMixHeadstart\"", call. = FALSE)
  x <- data.table::as.data.table(groups)[, list(pixelGroup, curveID, nPixels)][
    data.table::as.data.table(keys)[, list(pixelGroup, key = curveID)], on = "pixelGroup", nomatch = NULL]
  if (!nrow(x)) return(data.table::data.table(curveID = character(), regenCurveID = character()))
  per <- x[, list(n = sum(nPixels)), by = list(curveID, key)]
  data.table::setorderv(per, c("curveID", "n", "key"), c(1L, -1L, 1L))
  top <- per[!duplicated(curveID)]
  top[, regenCurveID := regenTarget(key, as.character(available), regenCurves == "landrMixHeadstart",
                                    fallbacks)]
  if (anyNA(top$regenCurveID))
    stop("regenMap: no bare-ground curve", if (regenCurves == "landrMixHeadstart") " with a head-start curve",
         " for the regenerated stands of ", paste(utils::head(top$curveID[is.na(top$regenCurveID)], 5L),
                                                  collapse = ", "),
         " (its species set has no table and no fallback)", call. = FALSE)
  top[, list(curveID, regenCurveID)]
}

# bareGroundRegenMap(): the regenCurveMap of (landrMixFromBareGround, landrMixHeadstart): each plain
# bare-ground curve maps to its head-start twin (same lead, set + ".hs", same ecoregion), else to the
# head-start curve of its first fallback that has one (regenTarget()); a curve with neither is left
# out (it keeps its own curve in biomass_ws3Harvest).
#   plain:     the plain bare-ground curve IDs
#   available: all the bare-ground curve IDs in yieldCurves (plain and .hs)
#   fallbacks: makeBareGroundFallbacks()'s function
# Returns data.table(curveID, regenCurveID), one row per curveID, ordered by curveID.
bareGroundRegenMap <- function(plain, available, fallbacks) {
  plain <- sort(unique(as.character(plain)))
  to <- regenTarget(plain, as.character(available), TRUE, fallbacks)
  m <- data.table::data.table(curveID = plain, regenCurveID = to)
  m[!is.na(regenCurveID)]
}

# makeFromCohortsClassifier(): the standClassifier with existingCurves = "landrFromCohorts", for
# standInventory_LandR (standClassifier(standInventory, cohortData, pixelGroupMap)).
#   curveIDs:  the bare-ground curve IDs in yieldCurves (plain, and .hs with head-start)
#   headstart: regenCurves is landrMixHeadstart
#   fallbacks: makeBareGroundFallbacks()'s function
# Each pixel with a leading species and an age gets stratum = curveID = the curve its pixel had at
# the last fromCohorts event (setClassifierAssignment(), by pixelIndex: pixel groups are renumbered
# every year). A pixel absent from it (no cohorts then: regrown since) gets its bare-ground key
# (bareGroundKeys() of its pixel group now); with headstart, the .hs curve of it or of its first
# fallback with one (regenTarget()), since that is the curve a regenerated stand was sent to, or the
# plain key when none has. Other pixels get NA. Stops on a pixel that needs a bare-ground key and
# whose pixel group is 0, NA or has no cohort, and on a pixelGroupMap with another number of cells
# than the last event's. The inputs are never modified. The environment holds the assignment and
# copies of the helpers; its parent is the global environment.
makeFromCohortsClassifier <- function(curveIDs, headstart, fallbacks) {
  curveIDs <- as.character(curveIDs)
  plain <- curveIDs[!parseBareGroundID(curveIDs)$headstart]
  checkOneCurvePerSet(plain)
  env <- new.env(parent = globalenv())
  env$plain <- plain
  env$available <- curveIDs
  env$headstart <- isTRUE(headstart)
  env$fallbacks <- fallbacks
  env$assigned <- NULL
  for (h in c("bareGroundKeys", "checkOneCurvePerSet", "parseBareGroundID", "bareGroundCurveID",
              ".checkIdPart", "regenTarget", "hsCurveID")) {
    fn <- get(h, mode = "function")
    environment(fn) <- env
    assign(h, fn, envir = env)
  }
  classifier <- function(standInventory, cohortData, pixelGroupMap) {
    inv <- data.table::copy(data.table::as.data.table(standInventory))
    if (!all(c("pixelIndex", "leadingSpecies") %in% names(inv)))
      stop("yieldCurves_LandR classifier: standInventory needs pixelIndex and leadingSpecies",
           call. = FALSE)
    has <- !is.na(inv$leadingSpecies)
    if ("age" %in% names(inv)) has <- has & !is.na(inv$age)
    key <- rep(NA_character_, nrow(inv))
    if (any(has)) {
      if (!inherits(pixelGroupMap, "SpatRaster")) pixelGroupMap <- terra::rast(pixelGroupMap)
      nc <- terra::ncell(pixelGroupMap)
      px <- inv$pixelIndex[has]
      if (anyNA(px) || any(px < 1L | px > nc))
        stop("yieldCurves_LandR classifier: pixelIndex outside 1..", nc, " (the cells of pixelGroupMap)",
             call. = FALSE)
      k <- rep(NA_character_, length(px))
      if (!is.null(assigned)) {
        if (assigned$ncell != nc)
          stop("yieldCurves_LandR classifier: pixelGroupMap has ", nc, " cells, the map of the last ",
               "fromCohorts event ", assigned$ncell, " cells", call. = FALSE)
        a <- assigned$idx[px]
        k[a > 0L] <- assigned$ids[a[a > 0L]]
      }
      need <- is.na(k)
      if (any(need)) {
        pg <- as.integer(terra::values(pixelGroupMap, mat = FALSE)[px[need]])
        keys <- bareGroundKeys(cohortData, plain)
        b <- keys$curveID[match(pg, keys$pixelGroup)]
        if (anyNA(b))
          stop("yieldCurves_LandR classifier: ", sum(is.na(b)), " pixel(s) have a leading species and an ",
               "age, no curve from the last fromCohorts event and a pixel group that is 0, NA or has no ",
               "cohort in cohortData (pixelIndex ", paste(utils::head(px[need][is.na(b)], 5L), collapse = ", "),
               if (sum(is.na(b)) > 5L) ", ...", "): an upstream contract violation", call. = FALSE)
        if (headstart) {
          hs <- regenTarget(b, available, TRUE, fallbacks)
          b[!is.na(hs)] <- hs[!is.na(hs)]
        }
        k[need] <- b
      }
      key[has] <- k
    }
    data.table::set(inv, j = "stratum", value = key)
    data.table::set(inv, j = "curveID", value = key)
    inv[]
  }
  environment(classifier) <- env
  classifier
}

# setClassifierAssignment(): record in a makeFromCohortsClassifier() classifier the curve of each
# pixel at this fromCohorts event (pixelIndex: cells of a pixelGroupMap of `ncell` cells); pixels
# not listed have none. Replaces the previous assignment. Returns the classifier, invisibly.
setClassifierAssignment <- function(classifier, pixelIndex, curveID, ncell) {
  env <- environment(classifier)
  if (!exists("assigned", envir = env, inherits = FALSE))
    stop("setClassifierAssignment: not a from-cohorts classifier", call. = FALSE)
  if (length(pixelIndex) != length(curveID) || anyNA(curveID) || anyNA(pixelIndex) ||
      any(pixelIndex < 1L | pixelIndex > ncell) || anyDuplicated(pixelIndex))
    stop("setClassifierAssignment: pixelIndex must be distinct cells 1..ncell, one curveID each", call. = FALSE)
  ids <- unique(as.character(curveID))
  idx <- integer(ncell)
  idx[pixelIndex] <- match(as.character(curveID), ids)
  env$assigned <- list(ncell = as.integer(ncell), ids = ids, idx = idx)
  invisible(classifier)
}

# makeFromCohortsFallbacks(): the curveFallbacks with existingCurves = "landrFromCohorts": `base`
# (makeBareGroundFallbacks()) offering only the bare-ground curves `bareIDs` (never a from-cohorts
# curve); a from-cohorts ID has no candidates.
makeFromCohortsFallbacks <- function(base, bareIDs) {
  env <- new.env(parent = globalenv())
  env$base <- base
  env$bareIDs <- as.character(bareIDs)
  fn <- get("isFromCohortsID", mode = "function")
  environment(fn) <- env
  env$isFromCohortsID <- fn
  fallbacks <- function(curveID, available) {
    if (isFromCohortsID(curveID)) return(structure(character(), reason = character()))
    base(curveID, available[!is.na(available) & available %in% bareIDs])
  }
  environment(fallbacks) <- env
  fallbacks
}

# biomassCorePath(): the module path holding the Biomass_core that grows the cohorts: the first of
# `modulePath` with a Biomass_core folder (the run's pinned copy); else, when `biomassCoreModule` is
# set, `<ownDir>/submodules`, where SpaDES.project::getModule() fetches it (stops with a clear
# message if SpaDES.project is not installed; `hasPackage` is for tests); else it stops.
biomassCorePath <- function(modulePath, biomassCoreModule, ownDir,
                            hasPackage = function(p) requireNamespace(p, quietly = TRUE)) {
  has <- function(p) file.exists(file.path(p, "Biomass_core", "Biomass_core.R"))
  hit <- modulePath[has(modulePath)]
  if (length(hit)) return(hit[[1L]])
  if (length(biomassCoreModule) == 1L && !is.na(biomassCoreModule) && nzchar(biomassCoreModule)) {
    if (!hasPackage("SpaDES.project"))
      stop("yieldCurves_LandR: biomassCoreModule = \"", biomassCoreModule, "\" is fetched with ",
           "SpaDES.project::getModule(), but SpaDES.project is not installed; install it, or put ",
           "Biomass_core in the module path", call. = FALSE)
    sub <- file.path(ownDir, "submodules")
    dir.create(sub, showWarnings = FALSE, recursive = TRUE)
    SpaDES.project::getModule(biomassCoreModule, modulePath = sub)
    if (!has(sub))
      stop("yieldCurves_LandR: SpaDES.project::getModule(\"", biomassCoreModule, "\") did not put ",
           "Biomass_core in ", sub, call. = FALSE)
    return(sub)
  }
  stop("yieldCurves_LandR: existingCurves = \"landrFromCohorts\" needs Biomass_core: no Biomass_core ",
       "folder in the module path (", paste(modulePath, collapse = ", "), ") and biomassCoreModule is ",
       "not set", call. = FALSE)
}

# keepRandomSeed(): evaluate `expr` and put .Random.seed back as it was (removed if it did not
# exist), also on error, so the run's random stream is not moved by work that should not draw
# from it (e.g. SpaDES.core::inputObjects() draws).
keepRandomSeed <- function(expr) {
  genv <- globalenv()
  had <- exists(".Random.seed", envir = genv, inherits = FALSE)
  if (had) old <- get(".Random.seed", envir = genv, inherits = FALSE)
  on.exit({
    if (had) assign(".Random.seed", old, envir = genv)
    else if (exists(".Random.seed", envir = genv, inherits = FALSE)) rm(".Random.seed", envir = genv)
  })
  expr
}
