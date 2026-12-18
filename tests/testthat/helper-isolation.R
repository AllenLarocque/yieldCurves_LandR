# Test isolation (run before every test file): no test may read, link or write the container's
# shared input folder, or fetch a URL from outside.
# - reproducible's shared-folder options are cleared (reproducible.inputPaths is the old name of
#   reproducible.destinationPathShared and is consulted when the new one is unset);
# - reproducible's cache path and temporary path are temporary folders (the container points
#   reproducible.tempPath into the shared folder);
# - reproducible.urlRemap maps every http(s) URL to a closed loopback port, so nothing is
#   downloaded (the conversion tables are supplied as `volumeTables`, see toyVolumeTables()).
# The previous values are restored when the test run ends.
local({
  remap <- function(url, filename = NULL) {
    if (!is.character(url) || length(url) != 1L || !grepl("^https?://", url)) return(url)
    paste0("http://127.0.0.1:9/blocked/", basename(url))
  }
  old <- options(reproducible.inputPaths = NULL,
                 reproducible.destinationPathShared = NULL,
                 reproducible.cachePath = tempfile("yclTestCache_"),
                 reproducible.tempPath = tempfile("yclTestTmp_"),
                 reproducible.urlRemap = remap,
                 reproducible.useCache = FALSE,   # nothing is read from or written to a cache
                 spades.useRequire = FALSE, Require.install = FALSE)
  withr::defer(options(old), envir = testthat::teardown_env())
})
