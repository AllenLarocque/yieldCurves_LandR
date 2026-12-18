# tableEcoregion(): the ecoregionGroup of each yield table, from the pixels that start it.
#   yieldTablesId: data.table(pixelIndex, yieldTableIndex) (Biomass_yieldTables); pixelIndex is the
#                  cell of pixelGroupMap
#   pixelGroupMap: LandR pixel groups (SpatRaster)
#   cohortData:    LandR cohorts (pixelGroup, ecoregionGroup)
# Only pixels whose pixel group is non-zero and has cohorts count: Biomass_yieldTables gives pixels
# without cohorts the table most common around them, which says nothing about their ecoregion.
# Stops, naming the table, when a table has pixels in two ecoregions or no counted pixel.
# Returns data.table(yieldTableIndex, ecoregionGroup), one row per table, ordered by table.
tableEcoregion <- function(yieldTablesId, pixelGroupMap, cohortData) {
  need <- function(x, cols, what)
    if (!all(cols %in% names(x)))
      stop(what, " lacks the column(s): ", paste(setdiff(cols, names(x)), collapse = ", "), call. = FALSE)
  need(yieldTablesId, c("pixelIndex", "yieldTableIndex"), "yieldTablesId")
  need(cohortData, c("pixelGroup", "ecoregionGroup"), "cohortData")
  pg <- terra::values(if (inherits(pixelGroupMap, "SpatRaster")) pixelGroupMap else terra::rast(pixelGroupMap),
                      mat = FALSE)
  # pixel group -> ecoregion, from the cohorts; a group in two ecoregions is an error in the cohorts
  grp <- unique(data.table::data.table(pixelGroup = cohortData$pixelGroup,
                                       ecoregionGroup = as.character(cohortData$ecoregionGroup)))
  twice <- grp[, .N, by = pixelGroup][N > 1L, pixelGroup]
  if (length(twice))
    stop("cohortData: pixel group ", paste(utils::head(twice, 3L), collapse = ", "),
         " has cohorts in two ecoregions", call. = FALSE)
  px <- data.table::data.table(yieldTableIndex = yieldTablesId$yieldTableIndex,
                               pixelGroup = pg[yieldTablesId$pixelIndex])
  px[, ecoregionGroup := grp$ecoregionGroup[match(pixelGroup, grp$pixelGroup)]]
  px[pixelGroup == 0L | is.na(pixelGroup), ecoregionGroup := NA_character_]
  perTable <- px[, list(ecoregions = list(sort(unique(stats::na.omit(ecoregionGroup))))),
                 by = yieldTableIndex][order(yieldTableIndex)]
  n <- lengths(perTable$ecoregions)
  if (any(n == 0L))
    stop("yieldTablesId: table ", perTable$yieldTableIndex[n == 0L][1L],
         " has no pixel whose pixel group has cohorts, so its ecoregion is unknown", call. = FALSE)
  if (any(n > 1L)) {
    i <- which(n > 1L)[1L]
    stop("yieldTablesId: table ", perTable$yieldTableIndex[i], " has pixels in two ecoregions (",
         paste(perTable$ecoregions[[i]], collapse = ", "), ")", call. = FALSE)
  }
  data.table::data.table(yieldTableIndex = perTable$yieldTableIndex,
                         ecoregionGroup = vapply(perTable$ecoregions, `[`, "", 1L))
}
