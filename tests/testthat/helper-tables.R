# Make the module's helpers available to unit tests (SpaDES sources R/ itself in a run).
local({
  root <- normalizePath(testthat::test_path("..", ".."), mustWork = TRUE)
  for (f in list.files(file.path(root, "R"), pattern = "[.]R$", full.names = TRUE))
    source(f, local = FALSE)
})

moduleRoot <- function() normalizePath(testthat::test_path("..", ".."), mustWork = TRUE)
moduleParent <- function() {
  root <- moduleRoot()
  stopifnot(file.exists(file.path(root, "yieldCurves_LandR.R")))
  dirname(root)
}

# ---- toy Biomass_yieldTables output --------------------------------------------------------
# Two tables: table 1 {Pice_gla} in ecoregion 3_210, table 2 {Pice_gla, Popu_tre} in 3_211.
# In table 2 aspen leads up to about age 63 and spruce after; the total biomass peaks at age 100
# (the last age), where spruce leads. Biomass in g/m2, ages 0..100 (age 0: 0).
toyAges <- 0:100
toyPice <- ifelse(toyAges <= 60, 50 * toyAges, 3000 + 150 * (toyAges - 60))
toyPopu <- ifelse(toyAges <= 40, 100 * toyAges, 4000 - 20 * (toyAges - 40))

toyYieldTables <- function() {
  data.table::rbindlist(list(
    data.table::data.table(yieldTableIndex = 1L, speciesCode = "Pice_gla", age = toyAges,
                           biomass = as.integer(toyPice)),
    data.table::data.table(yieldTableIndex = 2L, speciesCode = "Pice_gla", age = toyAges,
                           biomass = as.integer(toyPice)),
    data.table::data.table(yieldTableIndex = 2L, speciesCode = "Popu_tre", age = toyAges,
                           biomass = as.integer(toyPopu))))
}

# A 4 x 4 landscape: pixels 1-8 in pixel group 1 (ecoregion 3_210, table 1), pixels 9-16 in pixel
# group 2 (ecoregion 3_211, table 2).
toyLandscape <- function() {
  list(
    pixelGroupMap = terra::rast(nrows = 4, ncols = 4, xmin = 0, xmax = 400, ymin = 0, ymax = 400,
                                crs = "EPSG:3005", vals = rep(1:2, each = 8), names = "pixelGroup"),
    cohortData = data.table::data.table(
      pixelGroup = c(1L, 2L, 2L), speciesCode = factor(c("Pice_gla", "Pice_gla", "Popu_tre")),
      ecoregionGroup = factor(c("3_210", "3_211", "3_211")), age = 1L, B = 10L),
    yieldTablesId = data.table::data.table(pixelIndex = 1:16, yieldTableIndex = rep(1:2, each = 8)))
}

# ---- toy conversion tables (offline) --------------------------------------------------------
# NFI Appendix 2 rows (BC, ecozone 9) for white spruce (105) and trembling aspen (1201), and the
# merchantability parameters, copied from the source files (as biomassVolumeConversion's own tests do).
toyTableCsv <- list(
  `appendix2_table3.csv` = c(
    "juris_id,ecozone,canfi_species,genus,species,variety,a,b,volm,count,rmse",
    "BC,9,105,PICE,GLA,,0.6755711703,0.9145318106,762.47661989000005,533,5.4799412072999996",
    "BC,9,1201,POPU,TRE,,0.9492330567,0.8729564501,689.20102503999999,536,5.0689651954999997"),
  `appendix2_table4.csv` = c(
    "juris_id,ecozone,canfi_species,genus,species,variety,a,b,k,cap,volm,count,rmse",
    "BC,9,105,PICE,GLA,,57.3861980550,-1.3718783110,1.0789067050,4.9314276416,762.47661989000005,25,0.22665645770000001",
    "BC,9,1201,POPU,TRE,,40.1050238020,-1.0309468150,0.8297184845,5.6609669897000003,689.20102503999999,27,0.069943085700000004"),
  `appendix2_table5.csv` = c(
    "\"juris_id\",\"ecozone\",\"canfi_genus\",\"genus\",\"a\",\"b\",\"k\",\"cap\",\"volm\",\"count\",\"rmse\"",
    "BC,9,1,PICE,2.19977,-1.13986,0.994399,1.0229021259,542.7139,18,0.005723",
    "BC,9,9,POPU,100.00000,-2.15263,0.998571,1.0233627224,562.7311,26,0.001889"),
  `appendix2_table6.csv` = c(
    "juris_id,ecozone,canfi_species,genus,species,variety,a1,a2,a3,b1,b2,b3,c1,c2,c3,count",
    "BC,9,105,PICE,GLA,,-1.9779030000,-0.0004069000,0.0183103000,-0.5624909000,-0.0006567000,-0.2039605000,-0.2357621000,-0.0005384000,-0.3749542000,533",
    "BC,9,1201,POPU,TRE,,-1.0064560000,-0.0002876000,-0.0675527000,-2.0188320000,-0.0009973000,0.0314381000,-2.1827290000,-0.0008020000,-0.2125665000,536"),
  `appendix2_table7.csv` = c(
    "juris_id,ecozone,canfi_species,genus,species,variety,vol_min,vol_max,p_sw_low,p_sb_low,p_br_low,p_fl_low,p_sw_high,p_sb_high,p_br_high,p_fl_high",
    "BC,9,105,PICE,GLA,,2.3185330682,762.4766198900,0.5272825216,0.0755908384,0.1998881617,0.1972384783,0.8018797636,0.0918761285,0.0714371289,0.0348069790",
    "BC,9,1201,POPU,TRE,,0.0982862974,689.2010250400,0.6464433154,0.2116564314,0.0903566987,0.0515435545,0.7746634641,0.1492730636,0.0635577223,0.0125057501"),
  `appendix2_table6_tb.csv` = c(
    "juris_id, ecozone,canfi_spec,genus,species,variety,a1,a2,a3,b1,b2,b3,c1,c2,c3,count",
    "BC,9,105,PICE,GLA,,-1.636758,-0.0001043,-0.0675085,2.238456,0.0014101,-0.8453446,2.78926,0.0012796,-1.057199,533",
    "BC,9,1201,POPU,TRE,,-0.749571,-0.0002299,-0.1281359,-1.340708,-0.000901,-0.1185534,-1.947569,-0.0018248,-0.2463548,536"),
  `appendix2_table7_tb.csv` = c(
    "juris_id, ecozone,canfi_spec,genus,species,variety,biom_min,biom_max,p_sw_low,p_sb_low,p_br_low,p_fl_low,p_sw_high,p_sb_high,p_br_high,p_fl_high",
    "BC,9,105,PICE,GLA,,8.6259389381,423.33988484,0.3080514612,0.0502132348,0.3214580694,0.3202772346,0.7865416507,0.0972842807,0.0798647943,0.0363092743",
    "BC,9,1201,POPU,TRE,,5.5989700221,386.39108322,0.6155855995,0.2146949332,0.1211398409,0.0485796264,0.7642666285,0.1537888556,0.0635577223,0.0125057501"),
  `merchantabilityParams.csv` = c(
    "id,juris_id,ecozone,canfi_species,genus,species,variety,a,b,k,cap,rmse",
    "267,BC,9,105,PICE,GLA,\"\",0.036572698297781,18.4040721505151,0.901750408881067,0.202781034758436,0.0201545380900991",
    "301,BC,9,1201,POPU,TRE,\"\",0.0235007160336878,33.4842741717263,1,0.176648265538287,0.00811410055120172"))

.toyCache <- new.env()
# The tables object merchVolume() takes, as biomassVolumeConversion::merchVolumeTables() returns it,
# built from the rows above without reproducible or the network. It uses the package's internal
# reader (.readTableSets), so a change to that function would show up here.
toyVolumeTables <- function() {
  if (is.null(.toyCache$tables)) {
    d <- tempfile("toyTables_")
    dir.create(d)
    for (f in names(toyTableCsv)) writeLines(toyTableCsv[[f]], file.path(d, f))
    src <- biomassVolumeConversion:::.tableSources[c("nfi_current", "tableMerch")]  # boudewynSplit's sets
    paths <- lapply(src, function(files) stats::setNames(file.path(d, files), names(files)))
    .toyCache$tables <- biomassVolumeConversion:::.readTableSets(paths)
  }
  .toyCache$tables
}

toyEcoregions <- function() data.table::data.table(yieldTableIndex = 1:2,
                                                    ecoregionGroup = c("3_210", "3_211"))
