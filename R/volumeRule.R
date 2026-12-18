# volumeRules(): the values of the volumeRule parameter.
volumeRules <- function() c("leadFixed", "leadEachAge", "perSpecies")

# checkVolumeRule(): stops, naming the allowed values, unless `x` is one volume rule.
checkVolumeRule <- function(x) {
  if (!is.character(x) || length(x) != 1L || !x %in% volumeRules())
    stop("volumeRule must be one of ", paste0("\"", volumeRules(), "\"", collapse = ", "), ", got ",
         paste(format(x), collapse = ", "), call. = FALSE)
  invisible(x)
}

# peakLead(): the leading species of each curve, for the curve's ID and for the leadFixed rule: the
# species with most biomass at the age of the curve's peak total biomass (the earliest such age on
# a tie); ties between species go alphabetically.
#   speciesB: data.table(curveID, age, speciesCode, biomass_gm2)
# Returns data.table(curveID, lead), in the order the curves first appear.
peakLead <- function(speciesB) {
  sb <- data.table::as.data.table(speciesB)[, c("curveID", "age", "speciesCode", "biomass_gm2"), with = FALSE]
  sb[, speciesCode := as.character(speciesCode)]
  tot <- sb[, list(total = sum(biomass_gm2)), by = c("curveID", "age")]
  peak <- tot[order(curveID, -total, age)][, .SD[1L], by = curveID][, c("curveID", "age"), with = FALSE]
  atPeak <- sb[peak, on = c("curveID", "age")]
  lead <- atPeak[order(curveID, -biomass_gm2, speciesCode)][, list(lead = speciesCode[1L]), by = curveID]
  lead[match(unique(sb$curveID), curveID)]
}

# curveVolume(): volume (m3/ha) and whole-stand biomass (Mg/ha) along each curve.
#   speciesB:     data.table(curveID, age, speciesCode, biomass_gm2): biomass of each species (g/m2);
#                 a species absent at an age counts as 0 there
#   volumeRule:   "leadFixed": the stand's total biomass is converted with the keys of the curve's
#                 peak lead (peakLead()) at every age; "leadEachAge": with the keys of the species
#                 with most biomass at that age (ties: alphabetical); "perSpecies": each species'
#                 biomass is converted with its own keys and the volumes are summed
#   ecoregionKeys: data.table(speciesCode, canfi_species, juris_id, ecozone), one row per species
#                 (biomassVolumeConversion::boudewynKeys()): the Boudewyn keys of the species, which
#                 hold for every ecoregion of the run (jurisdiction and ecozone are module parameters)
#   method, tables, minMerchAge: as for biomassVolumeConversion::merchVolume()
# Returns data.table(curveID, age, volume, biomass, lowConfidence, lead), ordered by curve (in the
# order they first appear) and age. `lead` is the species whose keys converted the stand at that age
# (NA for perSpecies, which uses all of them); `lowConfidence` is the conversion's flag (any species'
# flag for perSpecies). With leadEachAge, age 0 (no biomass) has no real lead: the alphabetically first
# species is named there and the volume is 0 whatever its keys.
curveVolume <- function(speciesB, volumeRule, ecoregionKeys, method, tables, minMerchAge) {
  checkVolumeRule(volumeRule)
  if (length(minMerchAge) != 1L || !is.numeric(minMerchAge) || is.na(minMerchAge))
    stop("minMerchAge must be a single non-missing number", call. = FALSE)
  sb <- data.table::as.data.table(speciesB)
  miss <- setdiff(c("curveID", "age", "speciesCode", "biomass_gm2"), names(sb))
  if (length(miss)) stop("speciesB lacks the column(s): ", paste(miss, collapse = ", "), call. = FALSE)
  sb <- sb[, c("curveID", "age", "speciesCode", "biomass_gm2"), with = FALSE]
  sb[, `:=`(speciesCode = as.character(speciesCode), age = as.integer(age))]
  if (anyNA(sb$biomass_gm2)) stop("speciesB: biomass_gm2 must not be NA", call. = FALSE)
  if (anyDuplicated(sb, by = c("curveID", "age", "speciesCode")))
    stop("speciesB has duplicate (curveID, age, speciesCode) rows", call. = FALSE)
  miss <- setdiff(c("speciesCode", "canfi_species", "juris_id", "ecozone"), names(ecoregionKeys))
  if (length(miss)) stop("ecoregionKeys lacks the column(s): ", paste(miss, collapse = ", "), call. = FALSE)
  keys <- data.table::as.data.table(ecoregionKeys)
  curveOrder <- unique(sb$curveID)

  convert <- function(AGB, age, species) {
    hit <- match(species, keys$speciesCode)
    if (anyNA(hit))
      stop("No Boudewyn keys for species ", paste0("'", unique(species[is.na(hit)]), "'", collapse = ", "),
           " (ecoregionKeys)", call. = FALSE)
    x <- data.table::data.table(AGB = AGB, age = as.integer(age),
                                canfi_species = as.integer(keys$canfi_species[hit]),
                                juris_id = as.character(keys$juris_id[hit]),
                                ecozone = as.integer(keys$ecozone[hit]))
    out <- biomassVolumeConversion::merchVolume(x, method, tables = tables,
                                                minMerchAge = as.integer(minMerchAge))
    list(volume = out$vol, lowConfidence = out$lowConfidence %in% TRUE)
  }
  byStand <- c("curveID", "age")
  total <- sb[, list(biomass_gm2 = sum(biomass_gm2)), by = byStand]
  total[, ord := match(curveID, curveOrder)]
  data.table::setorderv(total, c("ord", "age"))
  total[, ord := NULL]

  if (volumeRule == "perSpecies") {
    r <- convert(sb$biomass_gm2 / 100, sb$age, sb$speciesCode)
    sb[, `:=`(volume = r$volume, lowConfidence = r$lowConfidence)]
    sums <- sb[, list(volume = sum(volume), lowConfidence = any(lowConfidence)), by = byStand]
    res <- sums[total, on = byStand]
    res[, lead := NA_character_]
  } else {
    lead <- if (volumeRule == "leadFixed") {
      total[peakLead(sb), on = "curveID", lead := i.lead]
      total$lead
    } else {
      each <- sb[order(curveID, age, -biomass_gm2, speciesCode)][, list(lead = speciesCode[1L]), by = byStand]
      each$lead[match(paste(total$curveID, total$age), paste(each$curveID, each$age))]
    }
    res <- data.table::copy(total)
    res[, lead := lead]
    r <- convert(res$biomass_gm2 / 100, res$age, res$lead)
    res[, `:=`(volume = r$volume, lowConfidence = r$lowConfidence)]
  }
  res[, biomass := biomass_gm2 / 100]
  res[, c("curveID", "age", "volume", "biomass", "lowConfidence", "lead"), with = FALSE]
}
