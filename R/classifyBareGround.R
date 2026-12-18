# Stand classifier for the bare-ground curves (published as sim$standClassifier).
#
# A stand's curve is that of its species set: the species with biomass in its pixel group, in
# its ecoregion. The classifier reads the cohortData and pixelGroupMap it is called with (never
# a pixel group cached at init), so it follows succession and a renumbering of pixel groups.

# parseBareGroundID(): splits curve IDs "<lead>|<set>|<ecoregion>" (bareGroundCurveID()).
# Returns data.table(curveID, lead, setText, ecoregion, headstart, set); one row per ID, NA
# lead/setText/ecoregion (headstart FALSE, set an empty vector) for an ID not of that form. setText
# has no ".hs" suffix (headstart says it); set is the list of species vectors.
parseBareGroundID <- function(id) {
  id <- as.character(id)
  p <- strsplit(id, "|", fixed = TRUE)
  ok <- lengths(p) == 3L & !is.na(id)
  part <- function(k) {
    v <- vapply(p, function(x) if (length(x) == 3L) x[k] else NA_character_, "")
    v[!ok] <- NA_character_
    v
  }
  setText <- part(2L)
  hs <- !is.na(setText) & grepl(".hs", setText, fixed = TRUE) & endsWith(setText, ".hs")
  setText[hs] <- substr(setText[hs], 1L, nchar(setText[hs]) - 3L)
  data.table::data.table(curveID = id, lead = part(1L), setText = setText, ecoregion = part(3L),
                         headstart = hs,
                         set = lapply(setText, function(s) if (is.na(s)) character() else strsplit(s, "+", fixed = TRUE)[[1L]]))
}

# bareGroundKeys(): the curve ID of each pixel group of cohortData.
#   cohortData: data.table(pixelGroup, speciesCode, ecoregionGroup, B)
#   curveIDs:   the bare-ground curve IDs that exist (head-start IDs, with set suffix ".hs", are
#               ignored: head-start curves are for regenerated stands only)
# A pixel group's species set is the species whose B (summed over its cohorts) is above 0, its
# leading species the one with most B (ties: first alphabetically). The curve is that of the
# (ecoregion, set) when one of curveIDs has it; else bareGroundCurveID(lead, set, ecoregion), an ID
# absent from curveIDs, which resolveCurves() then resolves with the fallbacks
# (makeBareGroundFallbacks()). Pixel groups without B above 0 are left out. Stops on a pixel group
# in two ecoregions. Never modifies cohortData.
# Returns data.table(pixelGroup, curveID), one row per pixel group, ordered by pixelGroup.
bareGroundKeys <- function(cohortData, curveIDs) {
  miss <- setdiff(c("pixelGroup", "speciesCode", "ecoregionGroup", "B"), names(cohortData))
  if (length(miss))
    stop("cohortData lacks the column(s): ", paste(miss, collapse = ", "), call. = FALSE)
  cd <- data.table::data.table(pixelGroup = as.integer(cohortData$pixelGroup),
                               speciesCode = as.character(cohortData$speciesCode),
                               ecoregion = as.character(cohortData$ecoregionGroup),
                               B = as.numeric(cohortData$B))
  if (anyNA(cd$B)) stop("cohortData: NA in B", call. = FALSE)
  cd <- cd[B > 0]
  empty <- data.table::data.table(pixelGroup = integer(), curveID = character())
  if (!nrow(cd)) return(empty)
  twice <- cd[, list(n = data.table::uniqueN(ecoregion)), by = pixelGroup][n > 1L, pixelGroup]
  if (length(twice))
    stop("cohortData: pixel group ", paste(utils::head(twice, 3L), collapse = ", "),
         " has cohorts in two ecoregions", call. = FALSE)
  sp <- cd[, list(B = sum(B)), by = list(pixelGroup, ecoregion, speciesCode)]
  data.table::setorderv(sp, c("pixelGroup", "B", "speciesCode"), c(1L, -1L, 1L))
  grp <- sp[, list(ecoregion = ecoregion[1L], lead = speciesCode[1L],
                   setText = paste(sort(unique(speciesCode)), collapse = "+")), by = pixelGroup]
  ex <- parseBareGroundID(curveIDs)
  ex <- ex[!is.na(lead) & !headstart]
  hit <- ex$curveID[match(paste(grp$ecoregion, grp$setText), paste(ex$ecoregion, ex$setText))]
  # one set per group: build the missing IDs from the species of each group
  bySet <- split(sp$speciesCode, sp$pixelGroup)[as.character(grp$pixelGroup)]
  miss <- is.na(hit)
  if (any(miss))
    hit[miss] <- bareGroundCurveID(grp$lead[miss], unname(bySet[miss]), grp$ecoregion[miss])
  data.table::data.table(pixelGroup = grp$pixelGroup, curveID = hit)[order(pixelGroup)]
}

# makeBareGroundClassifier(curveIDs): a standClassifier for standInventory_LandR
# (standClassifier(standInventory, cohortData, pixelGroupMap), integrationSchemas' contract).
# Every pixel with a leading species and an age gets stratum = curveID = the curve of its pixel
# group (bareGroundKeys()); the others get NA. All other columns and the row order are kept; the
# inputs are never modified. Stops, naming the number, on a pixel with a leading species and an
# age whose pixel group is 0, NA or has no cohort with B above 0. Plain curve IDs only: the
# classifier never assigns a head-start (.hs) curve.
# The function's environment is a new environment whose parent is the global environment, holding
# the curve IDs and copies of the helpers it calls, so it carries no module or simList environment.
makeBareGroundClassifier <- function(curveIDs) {
  env <- new.env(parent = globalenv())
  env$curveIDs <- as.character(curveIDs)
  for (h in c("bareGroundKeys", "parseBareGroundID", "bareGroundCurveID", ".checkIdPart")) {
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
      px <- inv$pixelIndex[has]
      if (anyNA(px) || any(px < 1L | px > terra::ncell(pixelGroupMap)))
        stop("yieldCurves_LandR classifier: pixelIndex outside 1..", terra::ncell(pixelGroupMap),
             " (the cells of pixelGroupMap)", call. = FALSE)
      pg <- as.integer(terra::values(pixelGroupMap, mat = FALSE)[px])
      keys <- bareGroundKeys(cohortData, curveIDs)
      k <- keys$curveID[match(pg, keys$pixelGroup)]
      if (anyNA(k))
        stop("yieldCurves_LandR classifier: ", sum(is.na(k)), " pixel(s) have a leading species and an ",
             "age but a pixel group that is 0, NA or has no cohort with biomass (e.g. pixelIndex ",
             paste(utils::head(px[is.na(k)], 3L), collapse = ", "), ")", call. = FALSE)
      key[has] <- k
    }
    data.table::set(inv, j = "stratum", value = key)
    data.table::set(inv, j = "curveID", value = key)
    inv[]
  }
  environment(classifier) <- env
  classifier
}

# bareGroundCurveArea(): the area (pixels) each bare-ground curve starts, for the tie-break of the
# fallbacks. yieldTablesId's pixels are counted per table; a table's curve is the one of the plain
# curveIDs with its ecoregion and species set (from yieldTables). Returns a named numeric (names
# are curve IDs); a curve no pixel starts has 0.
bareGroundCurveArea <- function(curveIDs, yieldTablesId, yieldTables, ecoregionOf) {
  ex <- parseBareGroundID(curveIDs)
  ex <- ex[!is.na(lead) & !headstart]
  sets <- data.table::as.data.table(yieldTables)[
    , list(setText = paste(sort(unique(as.character(speciesCode))), collapse = "+")), by = yieldTableIndex]
  sets[, ecoregion := as.character(ecoregionOf$ecoregionGroup[match(yieldTableIndex, ecoregionOf$yieldTableIndex)])]
  sets[, curveID := ex$curveID[match(paste(ecoregion, setText), paste(ex$ecoregion, ex$setText))]]
  n <- data.table::as.data.table(yieldTablesId)[, list(n = .N), by = yieldTableIndex]
  sets[, n := n$n[match(yieldTableIndex, n$yieldTableIndex)]]
  sets[is.na(n), n := 0L]
  out <- stats::setNames(rep(0, length(ex$curveID)), ex$curveID)
  s <- sets[!is.na(curveID), list(n = sum(n)), by = curveID]
  out[s$curveID] <- as.numeric(s$n)
  out
}
