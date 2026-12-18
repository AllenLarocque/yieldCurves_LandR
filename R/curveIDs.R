# bareGroundCurveID(): the curveID of a bare-ground curve, "<lead>|<set>|<ecoregion>".
#   lead:      the leading species of the curve (a label; see peakLead())
#   set:       the species of the table, sorted and joined by "+": a character vector (one set), or
#              a list of them (one per curve)
#   ecoregion: the ecoregionGroup as text, e.g. "3_210" (a factor is read as its labels)
#   headstart: TRUE for a head-start table: ".hs" is appended to the set
# The three parts are what ws3 reads as its three themes. Characters that break an ID (white space,
# "?", "|"; and "+" in a species name) stop the call, naming the part, instead of being dropped.
# Vectorised: lead and ecoregion are recycled to the longest, a single set is recycled too.
bareGroundCurveID <- function(lead, set, ecoregion, headstart = FALSE) {
  if (!is.logical(headstart) || length(headstart) != 1L || is.na(headstart))
    stop("headstart must be TRUE or FALSE")
  lead <- as.character(lead)
  ecoregion <- as.character(ecoregion)
  sets <- if (is.list(set)) lapply(set, as.character) else list(as.character(set))
  n <- max(length(lead), length(sets), length(ecoregion))
  if (min(length(lead), length(sets), length(ecoregion)) == 0L) return(character(0))
  lead <- rep_len(lead, n); ecoregion <- rep_len(ecoregion, n); sets <- rep_len(sets, n)
  .checkIdPart(lead, "lead species", "[[:space:]?|+]")
  .checkIdPart(unlist(sets), "species", "[[:space:]?|+]")
  .checkIdPart(ecoregion, "ecoregion", "[[:space:]?|]")
  inSet <- mapply(function(l, s) l %in% s, lead, sets)
  if (!all(inSet))
    stop("lead species ", paste0("'", unique(lead[!inSet]), "'", collapse = ", "),
         " is not in the set of its curve", call. = FALSE)
  setText <- vapply(sets, function(s) paste(sort(unique(s)), collapse = "+"), "")
  if (headstart) setText <- paste0(setText, ".hs")
  paste(lead, setText, ecoregion, sep = "|")
}

.checkIdPart <- function(x, what, forbidden) {
  bad <- is.na(x) | !nzchar(x) | grepl(forbidden, x)
  if (any(bad))
    stop(what, " cannot be written in a curveID (empty, NA, or with white space, \"?\", \"|\"",
         if (what != "ecoregion") " or \"+\"", "): ",
         paste0("'", unique(x[bad]), "'", collapse = ", "), call. = FALSE)
}

# checkCurveSettings(): the existingCurves / regenCurves pair of the module. Stops on a value that
# is not allowed and on a pair that is not supported: (landrMixFromBareGround, NA),
# (landrMixFromBareGround, landrMixHeadstart), (landrFromCohorts, landrMixFromBareGround) and
# (landrFromCohorts, landrMixHeadstart) are (landrFromCohorts needs regenerated-stand curves: a
# from-cohorts curve starts at its stands' current age).
# Returns list(headstart =) : are head-start curves wanted?
checkCurveSettings <- function(existingCurves, regenCurves) {
  one <- function(x, nm, allowed, naOk) {
    ok <- length(x) == 1L && ((is.na(x) && naOk) || (!is.na(x) && is.character(x) && x %in% allowed))
    if (!ok)
      stop(nm, " must be one of ", paste0(c(if (naOk) "NA", paste0("\"", allowed, "\"")), collapse = ", "),
           ", got ", paste(format(x), collapse = ", "), call. = FALSE)
  }
  one(existingCurves, "existingCurves", c("landrMixFromBareGround", "landrFromCohorts"), FALSE)
  one(regenCurves, "regenCurves", c("landrMixFromBareGround", "landrMixHeadstart"), TRUE)
  supported <- list(c("landrMixFromBareGround", NA), c("landrMixFromBareGround", "landrMixHeadstart"),
                    c("landrFromCohorts", "landrMixFromBareGround"), c("landrFromCohorts", "landrMixHeadstart"))
  if (!any(vapply(supported, identical, NA, c(existingCurves, regenCurves))))
    stop("existingCurves = \"", existingCurves, "\" with regenCurves = ", if (is.na(regenCurves)) "NA"
         else paste0("\"", regenCurves, "\""), " is not a supported pair; supported: (landrMixFromBareGround, NA), ",
         "(landrMixFromBareGround, landrMixHeadstart), (landrFromCohorts, landrMixFromBareGround), ",
         "(landrFromCohorts, landrMixHeadstart)", call. = FALSE)
  list(headstart = identical(regenCurves, "landrMixHeadstart"))
}

# checkFromCohortsSettings(): the parameters of curves from cohorts (P(sim) of the module) are
# whole numbers in range. Stops naming the first that is not.
checkFromCohortsSettings <- function(p) {
  count <- function(nm, naOk = FALSE) {
    x <- p[[nm]]
    ok <- length(x) == 1L && is.numeric(x) && ((is.na(x) && naOk) || (!is.na(x) && x >= 1 && x == round(x)))
    if (!ok) stop(nm, " must be a whole number >= 1", if (naOk) " or NA", ", got ",
                  paste(format(x), collapse = ", "), call. = FALSE)
  }
  for (nm in c("nCurveGroups", "ageClassWidth", "ws3PeriodLength", "ws3Horizon")) count(nm)
  for (nm in c("horizon", "saveInterval")) count(nm, naOk = TRUE)
  invisible(TRUE)
}
