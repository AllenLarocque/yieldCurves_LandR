# Fixture for the tests that run Biomass_core (growFromCohorts(), the fromCohorts event). They need
# Biomass_yieldTables' small Biomass_borealDataPrep output (a saved simList, read in place) and a
# folder holding Biomass_core; they skip unless both are named:
#   YCL_SMALLSIM      .../Biomass_yieldTables/tests/testthat/testdata/smallSimOut.rds
#   YCL_BIOMASS_CORE  a module folder containing Biomass_core/

skipWithoutFixture <- function() {
  testthat::skip_if(!nzchar(Sys.getenv("YCL_SMALLSIM")) || !nzchar(Sys.getenv("YCL_BIOMASS_CORE")),
                    "YCL_SMALLSIM and YCL_BIOMASS_CORE are not set")
}

.growFixture <- new.env()
# The run's objects that Biomass_core expects (as growFromCohorts' caller takes them from envir(sim)).
growFixture <- function() {
  if (is.null(.growFixture$objects)) {
    suppressPackageStartupMessages(library(SpaDES.core))
    s <- suppressMessages(suppressWarnings(
      SpaDES.core::loadSimList(Sys.getenv("YCL_SMALLSIM"), projectPath = tempfile("smallSim_"))))
    io <- SpaDES.core::inputObjects(module = "Biomass_core", path = Sys.getenv("YCL_BIOMASS_CORE"))
    nms <- intersect(io$Biomass_core$objectName, ls(SpaDES.core::envir(s)))
    .growFixture$objects <- mget(nms, envir = SpaDES.core::envir(s))
  }
  .growFixture$objects
}


# The Biomass_core parameter list a run started at 0 holds (params(sim)$Biomass_core after simInit():
# every default, growthInitialTime and .plotInitialTime = 0).
biomassCoreRunParams <- function() {
  if (is.null(.growFixture$runParams)) {
    d <- tempfile("runParams_")
    on.exit(unlink(d, recursive = TRUE), add = TRUE)
    objs <- lapply(growFixture(), function(x) if (is.data.frame(x)) data.table::copy(x) else x)
    s <- suppressMessages(SpaDES.core::simInit(
      times = list(start = 0, end = 10), modules = "Biomass_core",
      paths = list(modulePath = Sys.getenv("YCL_BIOMASS_CORE"), inputPath = file.path(d, "in"),
                   outputPath = file.path(d, "out"), cachePath = file.path(d, "cache"),
                   scratchPath = file.path(d, "scratch")),
      objects = objs))
    .growFixture$runParams <- SpaDES.core::params(s)$Biomass_core
  }
  .growFixture$runParams
}
