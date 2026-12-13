## The module's metadata is its public contract: a project using this module binds
## to these object names and classes. Renaming or retyping one breaks every caller,
## which is exactly the class of change the raster -> terra migration makes, so it is
## worth asserting here rather than discovering downstream.
##
## When a change is deliberate, update this file in the same commit and bump the
## module version to match: removed, renamed or retyped is a MAJOR bump.

test_that("module metadata parses", {
  md <- SpaDES.core::moduleMetadata(module = moduleName, path = modulePath)
  expect_type(md, "list")
  expect_identical(md$name, moduleName)
})

test_that("inputs are the expected names and classes", {
  md <- SpaDES.core::moduleMetadata(module = moduleName, path = modulePath)
  inputs <- stats::setNames(md$inputObjects$objectClass, md$inputObjects$objectName)
  expected <- c(.ELFind            = "character",
      burnMap            = "SpatRaster",
      burnSummary        = "data.table",
      ELFs               = "list",
      firePolys          = "list",
      fireSense_IgAndEscapeProbRas = "SpatRaster",
      fireSense_annualSpreadFitCovariates = "list",
      fireSense_nonAnnualSpreadFitCovariates = "list",
      fireSense_IgnitionFittedList = "list",
      fireSense_SpreadParamSet = "integer",
      flammableRTM       = "SpatRaster",
      ignitionFirePoints = "SpatVector",
      ignitionsAndEscapes = "data.table",
      landcoverDT        = "data.table",
      outputsDF          = "data.table",
      rasterToMatch      = "SpatRaster",
      rasterToMatchELF   = "SpatRaster",
      rstAnnualBurnID    = "SpatRaster",
      spreadFitPreRun    = "data.frame",
      studyArea          = "sf",
      studyAreaWithSpreadParams = "data.frame")
  ## by name, not by sort order: that depends on the locale
  expect_setequal(names(inputs), names(expected))
  expect_identical(inputs[names(expected)], expected)
})

test_that("no outputs are declared", {
  md <- SpaDES.core::moduleMetadata(module = moduleName, path = modulePath)
  expect_true(all(is.na(md$outputObjects$objectName)))
})

test_that("parameters are the expected names", {
  md <- SpaDES.core::moduleMetadata(module = moduleName, path = modulePath)
  expect_identical(
    sort(md$parameters$paramName),
    sort(c(".neverCache", ".plots", ".runName", ".studyAreaName", "burnProbabilityMap", "climateScenario", "commonalityHindcastPaths", "commonalityLedgerFolder", "commonalityLedgers", "escapeSizeHa", "fireCauses", "hindcastInterval",
           "hindcastYear", "mode", "nrvComparisonPath", "nrvRegionFolders", "nrvRegionLayer", "nrvRegionUnits", "nrvWindow", "reportedELFs", "repMaps", "reps", "simOutputPath", "years"))
  )
})

test_that("loadOrder runs after the renamed burn module", {
  ## moduleMetadata() does not return `loadOrder`, so read it from the parsed defineModule() call
  parsed <- parse(file.path(moduleRoot, paste0(moduleName, ".R")), keep.source = TRUE)
  dm <- Filter(function(e) grepl("^defineModule", paste(deparse(e), collapse = "")), as.list(parsed))
  lo <- eval(dm[[1]][[3]]$loadOrder)
  expect_true("fireSense_burn" %in% lo$after)
  expect_false("fireSense" %in% lo$after)
})

test_that("parameter classes and defaults are as declared", {
  md <- SpaDES.core::moduleMetadata(module = moduleName, path = modulePath)
  p <- md$parameters[order(md$parameters$paramName), ]
  expect_identical(
    stats::setNames(unlist(p$paramClass), p$paramName),
    c(.neverCache = "character", .plots = "character", .runName = "character", .studyAreaName = "character", burnProbabilityMap = "logical", climateScenario = "character", commonalityHindcastPaths = "character", commonalityLedgerFolder = "character",
      commonalityLedgers = "character", escapeSizeHa = "numeric", fireCauses = "character", hindcastInterval = "numeric",
      hindcastYear = "integer", mode = "character", nrvComparisonPath = "character",
      nrvRegionFolders = "character", nrvRegionLayer = "character", nrvRegionUnits = "character", nrvWindow = "numeric", repMaps = "logical", reportedELFs = "character", reps = "integer",
      simOutputPath = "character", years = "integer")
  )
  dflt <- stats::setNames(p$default, p$paramName)
  expect_identical(dflt$.plots, "screen")
  expect_identical(dflt$mode, "single")
  expect_identical(dflt$reps, 1L:10L)
  ## all-NA on purpose: resolveSimYears() fills it from the sim clock, so the module
  ## cannot silently summarise a year range the simulation never ran.
  expect_identical(dflt$years, c(NA_integer_, NA_integer_))
  expect_true(is.na(dflt$climateScenario))
  ## no hindcast unless asked, and whole-year steps between rep-years if it is
  expect_true(is.na(dflt$hindcastYear))
  expect_identical(dflt$hindcastInterval, 1)
  expect_true(is.na(dflt$.studyAreaName))
  expect_true(dflt$repMaps)
  expect_true(is.na(dflt$.runName))
  expect_true(is.na(dflt$commonalityLedgers))       # no commonality partition unless asked
  expect_identical(dflt$nrvWindow, 0.3)             # as the ELF reports' (global.R)
})

test_that("the module declares the functions the tests reach for", {
  ## `InitMulti` and `doEvent` are what the behaviour tests call; if either is
  ## renamed those tests would silently stop covering anything.
  mods <- SpaDES.core::simInit(
    times = list(start = 1, end = 1),
    modules = moduleName,
    paths = list(modulePath = modulePath, outputPath = testPaths$outputPath,
                 cachePath = testPaths$cachePath, inputPath = testPaths$inputPath)
  )$.mods[[moduleName]]
  expect_true(all(c("InitMulti", "doEvent.fireSense_summary", ".inputObjects") %in%
                    ls(mods, all.names = TRUE)))
})

test_that(".inputObjects returns the simList unchanged", {
  ## It is empty by design -- both optional inputs are resolved in InitMulti() --
  ## so the contract is that it is a no-op, not that it does nothing at all.
  s <- SpaDES.core::simInit(
    times = list(start = 1, end = 1),
    modules = moduleName,
    paths = list(modulePath = modulePath, outputPath = testPaths$outputPath,
                 cachePath = testPaths$cachePath, inputPath = testPaths$inputPath)
  )
  before <- sort(ls(s@.xData, all.names = TRUE))
  ## as during simInit(), when .inputObjects() checks the escape definition against the other modules
  s@current <- data.table::data.table(eventTime = 1, moduleName = moduleName, eventType = "init", eventPriority = 5)
  s2 <- s$.mods[[moduleName]]$.inputObjects(s)
  expect_s4_class(s2, "simList")
  expect_identical(sort(ls(s2@.xData, all.names = TRUE)), before)
})

test_that("`simOutputPath` is not part of the module's cache keys", {
  ## single mode never reads it; it only names the folder multi mode writes its figures to
  p <- SpaDES.core::moduleMetadata(module = moduleName, path = modulePath)$parameters
  expect_false(p$cacheKey[p$paramName == "simOutputPath"])
  expect_true(all(p$cacheKey[p$paramName != "simOutputPath"]))
})

test_that("no figure of the module needs raster or rasterVis (burnSummaries makes the burn map)", {
  reqd <- unlist(SpaDES.core::moduleMetadata(module = moduleName, path = modulePath)$reqdPkgs)
  expect_false(any(c("raster", "rasterVis") %in% reqd))
})
