# bareGroundCurves(): Biomass_yieldTables' growth tables as yieldCurves (integrationSchemas), one
# curve per table, curveID "<lead>|<set>|<ecoregion>" (bareGroundCurveID()).
#   yieldTables: yieldTablesCumulative, or yieldTablesCumulativeHeadstart with `headstart = TRUE`:
#                data.table(yieldTableIndex, speciesCode, age, biomass), biomass in g/m2
#   ecoregionOf: data.table(yieldTableIndex, ecoregionGroup) (tableEcoregion()); a head-start table
#                takes the ecoregion of the plain table of the same yieldTableIndex
#   volumeRule, method, tables, minMerchAge: as for curveVolume()
#   keysArgs:    list(jurisdiction =, ecozone =) for biomassVolumeConversion::boudewynKeys()
#                (defaults "BC" and NA, the lookup's ecozone)
#   headstart:   the tables are head-start tables: ".hs" is added to the set of each ID
#   plainTables: with `headstart`, the plain tables (same columns): the lead written in a head-start ID
#                is the peak lead of the plain table of the same yieldTableIndex, so that
#                hsCurveID(plain ID) always names the twin. The lead is a label: the volume
#                conversion (leadFixed) keeps the head-start table's own peak lead. NULL: the
#                table's own lead. Stops on a head-start table with no plain one.
#   source:      the `source` column (the module passes "yieldCurves_LandR <version>")
# Ages run 0..max(age) of each table with no gap; a table without an age-0 row gets one (0 biomass),
# and a species absent at an age counts as 0 there. `biomass` is Mg/ha (g/m2 / 100); `native` is
# "biomass"; `conversion` is the method's label; `utilisation` is "CanFI/<jurisdiction>"; the extra
# column `lowConfidence` is kept. Stops, naming the tables or species, on a table without an
# ecoregion, on two tables with the same curveID, and on a species without Boudewyn keys.
bareGroundCurves <- function(yieldTables, ecoregionOf, volumeRule, keysArgs, method, tables,
                             minMerchAge, headstart = FALSE, source = "yieldCurves_LandR",
                             plainTables = NULL) {
  yt <- data.table::as.data.table(yieldTables)
  miss <- setdiff(c("yieldTableIndex", "speciesCode", "age", "biomass"), names(yt))
  if (length(miss)) stop("yieldTables lacks the column(s): ", paste(miss, collapse = ", "), call. = FALSE)
  if (!is.character(source) || length(source) != 1L || is.na(source) || !nzchar(source))
    stop("source must be a single string", call. = FALSE)
  yt <- yt[, c("yieldTableIndex", "speciesCode", "age", "biomass"), with = FALSE]
  yt[, `:=`(speciesCode = as.character(speciesCode), age = as.integer(age))]
  if (!nrow(yt)) stop("yieldTables has no rows", call. = FALSE)
  if (anyNA(yt$yieldTableIndex) || anyNA(yt$age))
    stop("yieldTables: yieldTableIndex and age must not be NA", call. = FALSE)
  if (anyNA(yt$biomass)) stop("yieldTables: biomass must not be NA", call. = FALSE)
  what <- if (headstart) "head-start table" else "table"

  idx <- sort(unique(yt$yieldTableIndex))
  er <- data.table::as.data.table(ecoregionOf)
  noEco <- setdiff(idx, er$yieldTableIndex[!is.na(er$ecoregionGroup)])
  if (length(noEco))
    stop(what, " ", paste(utils::head(noEco, 5L), collapse = ", "),
         " has no ecoregion (tableEcoregion() gives none)", call. = FALSE)

  # ages 0..max without a gap; absent species-ages are 0
  grid <- yt[, list(maxAge = max(age), ages = list(sort(unique(age)))), by = yieldTableIndex]
  gap <- grid[mapply(function(a, m) !identical(sort(union(a, 0L)), 0:m), ages, maxAge), yieldTableIndex]
  if (length(gap))
    stop(what, " ", paste(utils::head(gap, 5L), collapse = ", "),
         " has ages that are not 0..max without a gap", call. = FALSE)
  full <- unique(yt[, c("yieldTableIndex", "speciesCode"), with = FALSE])[
    grid, on = "yieldTableIndex"][, list(age = 0:maxAge[1L]), by = c("yieldTableIndex", "speciesCode")]
  yt <- yt[full, on = c("yieldTableIndex", "speciesCode", "age")]
  yt[is.na(biomass), biomass := 0]

  jurisdiction <- if (is.null(keysArgs$jurisdiction)) "BC" else keysArgs$jurisdiction
  ecozone <- if (is.null(keysArgs$ecozone)) NA_integer_ else keysArgs$ecozone
  keys <- biomassVolumeConversion::boudewynKeys(sort(unique(yt$speciesCode)), jurisdiction = jurisdiction,
                                                ecozone = ecozone)

  sb <- data.table::data.table(tableIndex = yt$yieldTableIndex, age = yt$age,
                               speciesCode = yt$speciesCode, biomass_gm2 = yt$biomass)
  sb[, curveID := as.character(tableIndex)]
  lead <- peakLead(sb)
  info <- yt[, list(set = list(sort(unique(speciesCode)))), by = yieldTableIndex]
  info[, `:=`(curveKey = as.character(yieldTableIndex),
              ecoregion = as.character(er$ecoregionGroup[match(yieldTableIndex, er$yieldTableIndex)]))]
  info[, lead := lead$lead[match(curveKey, lead$curveID)]]
  idLead <- info$lead
  if (headstart && !is.null(plainTables)) {
    pt <- data.table::as.data.table(plainTables)
    noPlain <- setdiff(info$yieldTableIndex, pt$yieldTableIndex)
    if (length(noPlain))
      stop("head-start table ", paste(utils::head(noPlain, 5L), collapse = ", "),
           " has no plain counterpart in the plain tables (same yieldTableIndex)", call. = FALSE)
    pt <- pt[yieldTableIndex %in% info$yieldTableIndex]
    pl <- peakLead(data.table::data.table(curveID = as.character(pt$yieldTableIndex), age = as.integer(pt$age),
                                          speciesCode = as.character(pt$speciesCode), biomass_gm2 = pt$biomass))
    idLead <- pl$lead[match(info$curveKey, pl$curveID)]
  }
  info[, curveID := bareGroundCurveID(idLead, set, ecoregion, headstart = headstart)]
  dup <- info[curveID %in% curveID[duplicated(curveID)]]
  if (nrow(dup))
    stop("tables give the same curveID '", dup$curveID[1L], "': ", what, "s ",
         paste(dup[curveID == dup$curveID[1L], yieldTableIndex], collapse = ", "), call. = FALSE)
  sb[, curveID := info$curveID[match(curveID, info$curveKey)]][, tableIndex := NULL]

  v <- curveVolume(sb, volumeRule, keys, method, tables, minMerchAge)
  asYieldCurves(v, source, method, jurisdiction)
}

# asYieldCurves(): curveVolume()'s result as a yieldCurves table (integrationSchemas), validated:
# biomass in Mg/ha, native "biomass", conversion the method's label, utilisation
# "CanFI/<jurisdiction>", volumeBasis "unknown", volumeTotal NA; the extra column lowConfidence kept.
asYieldCurves <- function(v, source, method, jurisdiction) {
  label <- biomassVolumeConversion::merchVolumeMethod(method)$label
  out <- data.table::data.table(
    curveID = v$curveID, age = as.integer(v$age), volume = v$volume, biomass = v$biomass,
    source = source, volumeTotal = NA_real_, native = "biomass", conversion = label,
    utilisation = paste0("CanFI/", jurisdiction), volumeBasis = "unknown",
    lowConfidence = v$lowConfidence)
  integrationSchemas::validateYieldCurves(out)
  out[]
}

# checkHeadstartTables(): every head-start table has a plain counterpart (same yieldTableIndex), so
# the plain tables' ecoregion mapping applies to it. Stops naming the head-start tables without one.
checkHeadstartTables <- function(headstart, plain) {
  extra <- setdiff(unique(headstart$yieldTableIndex), unique(plain$yieldTableIndex))
  if (length(extra))
    stop("head-start table ", paste(utils::head(extra, 5L), collapse = ", "),
         " has no plain counterpart in yieldTablesCumulative (same yieldTableIndex)", call. = FALSE)
  invisible(TRUE)
}
