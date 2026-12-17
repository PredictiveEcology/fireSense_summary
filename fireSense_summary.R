defineModule(sim, list(
  name = "fireSense_summary",
  description = paste("Summarizes the results of multiple fireSense simulations,",
                      "across multiple study areas, climate scenarios, and replicates."),
  keywords = "fireSense",
  authors = c(
    person("Alex M", "Chubaty", email = "achubaty@for-cast.ca", role = c("aut", "cre")),
    person("Tati", "Micheletti", email = "tati.micheletti@gmail.com", role = "aut"),
    person("Ian MS", "Eddy", email = "ian.eddy@nrcan-rncan.gc.ca", role = "aut")
  ),
  childModules = character(0),
  version = list(fireSense_summary = "1.1.0.9020"),
  timeframe = as.POSIXlt(c(NA, NA)),
  timeunit = "year",
  citation = list("citation.bib"),
  documentation = list("README.md", "fireSense_summary.Rmd"), ## same file
  loadOrder = list(after = c("fireSense_burn")),
  reqdPkgs = list(
    "assertthat", "cowplot", "data.table", "fs", "ggplot2", "googledrive", "httr2",
    "FOR-CAST/fireregimetools@main (>= 0.1.0.9002)", ## fetch_nfdb_points(); load_nfdb_polys(fire_years = NULL)
    "qs2", "RColorBrewer", "reproducible", "sf", "terra", "tidyterra",
    "PredictiveEcology/fireSenseUtils@development (>= 0.2.3.9206)", ## hindcastObserved(burnablePixels) (9206, fireSenseUtils#223); readFitLedger() (9202, fireSenseUtils#273); spreadVariancePartition(), commonalityPartition(), hindcastAnnualAreas() (9197, after fireSenseUtils#266); plotHistoricFires(escapeSizeHa) (9193); mosaicELFs() (9187); plotELFs(metrics, metric, metricCol, metricRange, metricTitle) (9144); plotHistoricFires(sizeCol = "SIZE_HA"); fireSenseFireCauses; fireCauseCodes() via hindcastObserved(fireCauses); hindcast*(); hindcastObserved()$points, flammableRTM; ELFmetricsFilename(); escapes from burned-area polygons (#187)
    "PredictiveEcology/SpaDES.core@development (>= 3.2.1.9077)", ## dirnamesFromSet() named by replicate id, repFiles(), resolveSimYears(), padYears()
    "PredictiveEcology/SpaDES.tools@development (>= 2.1.1.9000)"
  ),
  parameters = rbind(
    defineParameter(".neverCache", "character", c("init", "save_single", "hindcastRecord", "hindcast", "variancePartition"), NA, NA,
                    paste("Events that are never cached, whatever `.useCache` says (read by SpaDES.core, 3.2.1.9037 or later):",
                          "every event reads the run's output files or writes files (maps, csv, figures), none of which is in the event's cache key, and a cache hit would write nothing.")),
    defineParameter("climateScenario", "character", NA, NA, NA,
                    desc = paste("Name of the CMIP6 climate scenario including SSP, formatted as in `ClimateNA`,",
                                 "e.g. 'CanESM5_SSP370'. Used in figure filenames (multi mode).")),
    defineParameter("mode", "character", "single", NA, NA,
                    paste("'single': run within a simulation, saving `burnMap` and `burnSummary` at `end(sim)`.",
                          "'multi': summarize the saved outputs of several replicates in figures.",
                          "'ELFmap': draw only the map of Canada's ELFs with `reportedELFs` filled, from `ELFs`",
                          "(e.g. the ELFs a multi-ELF report covers): green, or, with `nrvComparisonPath`, coloured by the",
                          "percentage of the ELF's NRV tests inside the natural range; written to `simOutputPath` as ELFmap.",
                          "'variancePartition': at `end(sim)`, how much of the fire signal each part of the spread model carries",
                          "(climate, fuel, young stands, non-forest), between years and within years, for the ELF of the run",
                          "(`variancePartitionSave()`); written to `variancePartition.csv` in `outputPath(sim)`, with a figure per",
                          "ELF and method.",
                          "'nrvRegion': one NRV per unit of the reporting layer `nrvRegionLayer`, and one for the whole layer,",
                          "combined across the ELF NRV reports `nrvRegionFolders` (`nrvRegion()`); written below `simOutputPath`.")),
    defineParameter("nrvComparisonPath", "character", NA_character_, NA, NA,
                    desc = paste("(mode = 'ELFmap') folder with one subfolder per reported ELF, each holding below it NRV_summary's",
                                 "comparison tables (`lm_nrvComparison.csv`, `st_nrvComparison.csv`; `nrvInsideTable()`). The ELFs are coloured by the percentage of their tests",
                                 "inside the NRV (red none, green all): `ELFmap` over all tests, `ELFmap_stand` over the",
                                 "stand-level tests only, and `ELFmap_st_<metric>` for each stand-level metric (below, inside or above the NRV range).",
                                 "The table is written to `simOutputPath` as",
                                 "`ELFmap_insideNRV.csv`. `NA`: the ELFs are filled green.")),
    defineParameter("nrvRegionLayer", "character", NA_character_, NA, NA,
                    desc = paste("(mode = 'nrvRegion') the reporting layer whose units are combined across ELFs, as the ELF",
                                 "reports name it (their csv/st/<layer>/<unit>/ folders).")),
    defineParameter("nrvRegionFolders", "character", NA_character_, NA, NA,
                    desc = paste("(mode = 'nrvRegion') the ELF NRV report folders to combine, each named by its ELF and holding",
                                 "NRV_summary's postprocess/ (made with `standGroupsCol`, so with units.csv) and the nrvreport's DONE.txt.")),
    defineParameter("nrvRegionUnits", "character", NA_character_, NA, NA,
                    desc = "(mode = 'nrvRegion') the units of `nrvRegionLayer` to combine. `NA`: all."),
    defineParameter("nrvWindow", "numeric", 0.3, 0, 1,
                    desc = paste("(mode = 'nrvRegion') the NRV years: the last `nrvWindow` of the run, `start(sim)` to `end(sim)`,",
                                 "as NRV_summary's `nrvWindow` of the ELF reports.")),
    defineParameter("burnProbabilityMap", "logical", TRUE, NA, NA,
                    desc = paste("(mode = 'ELFmap') also write the national maps of annual burn probability to `simOutputPath`:",
                                 "`NRVburnProbability.tif` (simulated) and `NRVburnProbabilityHistoric.tif` (observed), cloud-optimized",
                                 "GeoTIFFs in EPSG:3978, from each reported ELF's `meanAnnualCumulBurnMap.tif` and",
                                 "`meanAnnualCumulBurnMapHistoric.tif` (burnSummaries) found below `simOutputPath/<ELF>/`, blended across",
                                 "the ELFs' overlaps (`fireSenseUtils::mosaicELFs()`). `FALSE`: only the ELF map.")),
    defineParameter("reportedELFs", "character", NA_character_, NA, NA,
                    desc = "(mode = 'ELFmap') the ELFs filled (and labelled) on the map, e.g. c(\"6.4\", \"9.3\")."),
    defineParameter("commonalityLedgers", "character", NA_character_, NA, NA,
                    desc = paste("(mode = 'variancePartition') the spread ledger files of four fits of the ELF, named `none`,",
                                 "`climate`, `fuel` and `climateFuel` (no covariate, climate only, fuel only, both), e.g. the",
                                 "files of FireSenseTesting's trials; read from `commonalityLedgerFolder`, the rows within",
                                 "`studyArea`. `NA` (default): no commonality partition, only the model-based one.")),
    defineParameter("commonalityHindcastPaths", "character", NA_character_, NA, NA,
                    desc = paste("(mode = 'variancePartition') the hindcast output folders of the fits of `commonalityLedgers`,",
                                 "named as they are; each holds `<ELF>/<year>/<set>/` with `hindcast_reps.csv` and",
                                 "`hindcast_observed.csv`. When all four fits of an ELF have hindcasts, the commonality",
                                 "between-year score uses their annual areas, else the fits' in-sample ones (column `annualSource`).",
                                 "`NA` (default): the in-sample ones.")),
    defineParameter("commonalityLedgerFolder", "character", fireSenseUtils::spreadFitLedgerFolder(testing = TRUE), NA, NA,
                    desc = "(mode = 'variancePartition') the Google Drive folder of `commonalityLedgers`."),
    defineParameter("simOutputPath", "character", outputPath(sim), NA, NA,
                    desc = paste("Directory holding the replicate output directories, and where figures are written (multi mode).",
                                 "Not part of the event cache key: in multi mode, which reads the replicate folders under it,",
                                 "keep `.useCache` off, or a changed folder would give a stale cache hit."),
                    cacheKey = FALSE), ## single mode never reads it; a path differs between machines
    defineParameter(".plots", "character", "screen", NA, NA,
                    desc = paste("Passed to `types` in `Plots()`, e.g. \"screen\" (default), \"png\": the hindcast figures",
                                 "(multi mode) and the ELF map (mode = 'ELFmap'). `NA` or `NULL`: no plots.")),
    defineParameter(".runName", "character", NA_character_, NA, NA,
                    desc = paste("Name of this run, e.g. '13.1_NRV_370_1'; names its metrics file",
                                 "(`fireSenseUtils::ELFmetricsFilename()`). `NA`: the name of `outputPath(sim)`.")),
    defineParameter(".studyAreaName", "character", NA, NA, NA,
                    desc = paste("Human-readable name for the study area; used in figure paths and filenames (multi mode).",
                                 "If `NA`, a hash of `rasterToMatch` will be used.")),
    defineParameter("reps", "integer", 1L:10L, 1, NA,
                    desc = paste("Replicate numbers to summarize (multi mode). Files are read with `mclapply`;",
                                 "set `options(mc.cores = )` to run in parallel.")),
    defineParameter("escapeSizeHa", "numeric", fireSenseUtils::fireSenseEscapeSizeHa, 0, NA,
                    desc = paste("Size (ha) of the whole fire polygon at which a fire counts as an escape in the hindcast",
                                 "(`nFires50` columns); as in the fit, so it is checked against the other modules'",
                                 "`escapeSizeHa` (`paramCheckOtherMods`, error).")),
    defineParameter("fireCauses", "character", fireSenseUtils::fireSenseFireCauses, NA, NA,
                    desc = paste("The fire causes the hindcast counts (observed natural-cause fires, ignitions and escapes);",
                                 "as in the fit, so it is checked against the other modules' `fireCauses`",
                                 "(`paramCheckOtherMods`, error).")),
    defineParameter("hindcastInterval", "numeric", 1, 0, NA,
                    desc = paste("Hindcast: time between the simulated rep-years. A job for year Y runs times",
                                 "Y, Y + interval, ...; rep = round((time - hindcastYear) / interval) + 1.",
                                 "Set it to the predict modules' interval (e.g. 0.001).")),
    defineParameter("hindcastYear", "integer", NA_integer_, NA, NA,
                    desc = paste("Hindcast validation: the observed year the simulated rep-years are compared with.",
                                 "`NA` (default): no hindcast. Single mode records each rep-year and, at `end(sim)`,",
                                 "writes `hindcast_reps.csv`, `hindcast_sizes.csv`, `hindcast_observed.csv`,",
                                 "`hindcast_observedSizes.csv`, `hindcast_observedPolys.gpkg`, `hindcast_observedPoints.gpkg`,",
                                 "`hindcast_burnMap.tif` and, per rep when `repMaps` is TRUE, `hindcast_burnID_rep<rep>.tif`,",
                                 "`hindcast_ignitionProb_rep<rep>.tif` and `hindcast_escapeProb_rep<rep>.tif`. Multi mode pools the replicate folders",
                                 "(parameter sets) in hindcast figures instead of the usual multi-mode figures.")),
    defineParameter("repMaps", "logical", TRUE, NA, NA,
                    desc = paste("Hindcast (single mode): write the per-rep maps (`hindcast_burnID_rep<rep>.tif`,",
                                 "`hindcast_ignitionProb_rep<rep>.tif`, `hindcast_escapeProb_rep<rep>.tif`).",
                                 "`FALSE` skips them and does not need `fireSense_IgAndEscapeProbRas` (a replay job",
                                 "has no ignition module); all tables and observed files are unchanged.")),
    defineParameter("years", "integer", c(NA_integer_, NA_integer_), NA, NA,
                    desc = paste("Which two simulation years should be compared?",
                                 "Typically start and end years.",
                                 "Defaults to the simulation's own start and end times."))
  ),
  inputObjects = bindrows(
    expectsInput("burnMap", "SpatRaster",
                 desc = "Cumulative burn map from `fireSense_burn`. Required in single mode.",
                 sourceURL = NA),
    expectsInput("burnSummary", "data.table",
                 "Fire summary table from `fireSense_burn`. Required in single mode.",
                 sourceURL = NA),
    expectsInput("firePolys", "list", sourceURL = NA,
                 paste("Optional; multi mode. List of annual historical fire polygons.",
                       "If missing, the NFDB polygons are downloaded.")),
    expectsInput("ignitionFirePoints", "SpatVector", sourceURL = NA,
                 paste("Optional; multi mode. Historical fire ignition points.",
                       "If missing, the NFDB points are downloaded.")),
    expectsInput("ignitionsAndEscapes", "data.table", sourceURL = NA,
                 paste("Optional; hindcast (single mode). This year's ignitions (`pixelID`, `escaped`) from",
                       "`fireSense_ignitionPredict`.")),
    expectsInput("fireSense_IgAndEscapeProbRas", "SpatRaster", sourceURL = NA,
                 paste("Optional; hindcast (single mode). This year's layers `ignitionProb` and `escapeProb` from",
                       "`fireSense_ignitionPredict`, written for every rep.")),
    expectsInput("rasterToMatchELF", "SpatRaster", sourceURL = NA,
                 paste("Optional; hindcast (single mode). The ELF core. Only fires that start in it are counted,",
                       "each at its whole extent, core and buffer.")),
    expectsInput("flammableRTM", "SpatRaster", sourceURL = NA,
                 paste("Optional; hindcast (single mode). The burnable pixels of the core and the buffer (from",
                       "`fireSense_burn`): the area an observed fire polygon could have burned in the simulation.")),
    expectsInput("landcoverDT", "data.table", sourceURL = NA,
                 paste("Optional; hindcast (single mode). `pixelID` of the pixels the simulation can burn (from",
                       "`fireSense_dataPrepPredict`): an observed fire's area is counted on them, as the spread fit",
                       "counts it (`fireSenseUtils::burnableFireHa()`). `NULL`: the pixels of `flammableRTM` above 0.")),
    expectsInput("rstAnnualBurnID", "SpatRaster", sourceURL = NA,
                 "Optional; hindcast (single mode). This year's fire IDs from `fireSense_burn`."),
    expectsInput("fireSense_SpreadParamSet", "integer", sourceURL = NA,
                 paste("Optional; hindcast (single mode). The row of the fitted parameter sets this year's spread",
                       "prediction used, from `fireSense_spreadPredict`; written as the `paramSet` column of the",
                       "hindcast tables (`NA` if absent or, with several ELFs, not one number).")),
    expectsInput("outputsDF", "data.table",
                 desc = paste("Optional; multi mode. `outputs(sim)` of all replicates, row-bound. Its `file` column",
                              "locates the burn maps and summaries. If missing, `simOutputPath` is searched."),
                 sourceURL = NA),
    expectsInput("spreadFitPreRun", "data.frame", sourceURL = NA,
                 desc = paste("Optional; from `fireSense_ELFs`. Its attribute `spreadFitFiles` names the ledger file of each ELF's",
                              "spread fit, recorded in the run's metrics row.")),
    expectsInput("fireSense_IgnitionFittedList", "list", sourceURL = NA,
                 desc = paste("Optional; from `fireSense_ELFs`. Its attribute `ignitionFitFiles` names the ledger file of each ELF's",
                              "ignition fit, recorded in the run's metrics row.")),
    expectsInput(".ELFind", "character", sourceURL = NA,
                 paste("Optional; single mode. The ELF of this run, recorded in its metrics row.",
                       "Mode 'variancePartition': the ELFs (ledger rows) partitioned; `NULL`: every row.")),
    expectsInput("studyAreaWithSpreadParams", "data.frame", sourceURL = NA,
                 paste("Required in mode 'variancePartition'. The spread ledger rows of the study area, from",
                       "`fireSense_dataPrepFit`.")),
    expectsInput("fireSense_annualSpreadFitCovariates", "list", sourceURL = NA,
                 paste("Required in mode 'variancePartition'. The annual (climate) covariates of the spread fit, one",
                       "table per year, from `fireSense_dataPrepFit`.")),
    expectsInput("fireSense_nonAnnualSpreadFitCovariates", "list", sourceURL = NA,
                 paste("Required in mode 'variancePartition'. The non-annual (fuel) covariates of the spread fit, one",
                       "table per data year, from `fireSense_dataPrepFit`.")),
    expectsInput("studyArea", "sf", sourceURL = NA,
                 paste("Mode 'variancePartition' with `commonalityLedgers`: the study area, whose rows of the four",
                       "ledgers are read (an `sf` or a `SpatVector`).")),
    expectsInput("ELFs", "list", sourceURL = NA,
                 desc = paste("Required in mode 'ELFmap'. All ELFs as fireSense_ELFs leaves them (merges applied):",
                              "a list with `rasWhole`, `rasCentered` and, if present, `poly`.")),
    expectsInput("rasterToMatch", "SpatRaster",
                 "Template raster of the simulations. Required in multi mode.",
                 sourceURL = NA)
  ),
  outputObjects = bindrows(
    createsOutput(objectName = NA, objectClass = NA, desc = NA)
  )
))

#' Event dispatcher
#'
#' `init`: in single mode, schedules `save_single` at `end(sim)` (and, if `hindcastYear` is set,
#' `hindcastRecord` every `hindcastInterval` and `hindcast` at `end(sim)`); in multi mode,
#' runs `InitMulti()` and makes the simulated vs observed ignition, escape and area burned
#' figures (the burn map and the burn figures are `burnSummaries`'). `save_single` writes `burnMap` (`.tif`) and `burnSummary` (`.csv`)
#' to `outputPath(sim)`.
#'
#' @param sim A `simList`.
#' @param eventTime Time of the event.
#' @param eventType `"init"`, `"save_single"`, `"hindcastRecord"`, `"hindcast"` or `"variancePartition"`.
#'
#' @return The `simList`, invisibly.
doEvent.fireSense_summary <- function(sim, eventTime, eventType) {
  switch(
    eventType,
    init = {
      ## `studyAreaName` was renamed `.studyAreaName`; still honour the old name
      oldStudyAreaName <- P(sim)$studyAreaName # nolint: param_used_undeclared
      if (!is.null(oldStudyAreaName)) {
        warning("fireSense_summary: the `studyAreaName` parameter is now `.studyAreaName`; ",
                "please rename it.", call. = FALSE)
        if (is.na(P(sim)$.studyAreaName))
          P(sim)$.studyAreaName <- oldStudyAreaName
      }
      ## the metrics row names a run by the user's `.studyAreaName`, not the stand-in name below
      mod$studyAreaNamed <- !is.na(P(sim)$.studyAreaName)
      ## the module has no studyArea, so an unnamed study area is named after its template raster
      if (is.na(P(sim)$.studyAreaName) && !is.null(sim$rasterToMatch))
        P(sim)$.studyAreaName <- reproducible::.robustDigest(sim$rasterToMatch, algo = "xxhash64")
      if (P(sim)$mode == "ELFmap") {
        sim <- reportedELFsMap(sim)
      } else if (P(sim)$mode == "nrvRegion") {
        sim <- nrvRegion(sim)
      } else if (P(sim)$mode == "single") {
        sim <- scheduleEvent(sim, end(sim), "fireSense_summary", "save_single", .last())
        if (!is.na(P(sim)$hindcastYear)) {
          sim <- scheduleEvent(sim, start(sim), "fireSense_summary", "hindcastRecord", .last())
          ## after the last record, which is at the same time
          sim <- scheduleEvent(sim, end(sim), "fireSense_summary", "hindcast", .last() + 1)
        }
      } else if (P(sim)$mode == "variancePartition") {
        sim <- scheduleEvent(sim, end(sim), "fireSense_summary", "variancePartition", .last())
      } else if (P(sim)$mode == "multi" && !is.na(P(sim)$hindcastYear)) {
        sim <- hindcastFigures(sim)
      } else if (P(sim)$mode == "multi") {
        sim <- InitMulti(sim)

        f_historic_plot <- fireSenseUtils::plotHistoricFires(
          climateScenario = as.character(P(sim)$climateScenario),
          studyAreaName = P(sim)$.studyAreaName,
          outputDir = P(sim)$simOutputPath,
          pixelSize = unique(terra::res(sim$rasterToMatch)),
          firePolys = mod$firePolys,
          ignitionPoints = mod$ignitionFirePoints,
          simFiles = mod$simFiles,
          escapeSizeHa = P(sim)$escapeSizeHa
        )
        sim <- registerOutputs(f_historic_plot, sim)
      }
    },
    save_single = {
      padYear <- paddedFloatToChar(time(sim), padL = ceiling(log10(end(sim) + 1)))

      f_burnMap <- file.path(outputPath(sim), paste0("burnMap_year", padYear, ".tif"))
      terra::writeRaster(sim$burnMap, f_burnMap, datatype = "INT2U", overwrite = TRUE)
      sim <- registerOutputs(f_burnMap, sim)

      f_burnSummary <- file.path(outputPath(sim), "fireSense_burnSummary.csv")
      ## fireSense_burn leaves burnSummary NULL in a run without fire; the file is still written (empty),
      ## because the multi-mode summary expects one per run
      data.table::fwrite(sim$burnSummary %||% data.table::data.table(), file = f_burnSummary)
      sim <- registerOutputs(f_burnSummary, sim)
      ## a hindcast writes its metrics in hindcastSave(), after its last rep-year
      if (is.na(P(sim)$hindcastYear))
        sim <- writeRunMetrics(sim)
    },
    hindcastRecord = {
      sim <- hindcastRecord(sim)
      if (time(sim) + P(sim)$hindcastInterval <= end(sim) + 1e-9)
        sim <- scheduleEvent(sim, time(sim) + P(sim)$hindcastInterval, "fireSense_summary", "hindcastRecord", .last())
    },
    hindcast = {
      sim <- hindcastSave(sim)
    },
    variancePartition = {
      sim <- variancePartitionSave(sim)
    },
    warning(noEventWarning(sim))
  )
  return(invisible(sim))
}

#' The files the hindcast writes and reads
#'
#' One definition for the names used by `hindcastSave()` and `hindcastFigures()`.
hindcastFiles <- c(reps = "hindcast_reps.csv", sizes = "hindcast_sizes.csv", observed = "hindcast_observed.csv",
                   observedSizes = "hindcast_observedSizes.csv", observedPolys = "hindcast_observedPolys.gpkg",
                   observedPoints = "hindcast_observedPoints.gpkg", burnMap = "hindcast_burnMap.tif")

#' The per-rep maps the hindcast writes
#'
#' The layers of `fireSense_IgAndEscapeProbRas` that `hindcastRecord()` writes, one file per rep each.
hindcastRepMaps <- c("ignitionProb", "escapeProb")

#' Record one simulated rep-year (hindcast, single mode)
#'
#' Called each `hindcastInterval` after `fireSense_burn`. Counts this year's ignitions and the fires that start in
#' the ELF core, each at its whole extent, core and buffer (`fireSenseUtils::hindcastSimulated(coreStart = TRUE)`) and, when `repMaps` is TRUE, writes the year's fire-ID raster and the
#' ignition and escape probability maps used. Both tables carry `paramSet`, the parameter set
#' `fireSense_spreadPredict` used for the rep (`sim$fireSense_SpreadParamSet`; `NA` if absent).
#' Times need not be whole years: `rep = round((time - hindcastYear) / hindcastInterval) + 1`.
#'
#' @param sim A `simList`.
#'
#' @return The `simList`, invisibly, with `mod$hindcastReps` and `mod$hindcastSizes` extended.
hindcastRecord <- function(sim) {
  needObjects(sim, c("rasterToMatchELF", "rstAnnualBurnID", "ignitionsAndEscapes",
                     if (P(sim)$repMaps) "fireSense_IgAndEscapeProbRas", "ignitionFirePoints", "firePolys", "flammableRTM"),
              "hindcastYear is set")
  repNo <- as.integer(round((time(sim) - P(sim)$hindcastYear) / P(sim)$hindcastInterval)) + 1L
  paramSet <- if (length(sim$fireSense_SpreadParamSet) == 1L) as.integer(sim$fireSense_SpreadParamSet) else NA_integer_
  one <- fireSenseUtils::hindcastSimulated(sim$rstAnnualBurnID, sim$rasterToMatchELF,
                                           sim$ignitionsAndEscapes, P(sim)$escapeSizeHa, coreStart = TRUE)
  mod$hindcastReps <- data.table::rbindlist(list(
    mod$hindcastReps, cbind(data.table::data.table(rep = repNo, paramSet = paramSet,
                                                   year = as.integer(floor(time(sim) + 1e-9)),
                                                   time = time(sim)), one$counts)))
  mod$hindcastSizes <- data.table::rbindlist(list(
    mod$hindcastSizes, cbind(data.table::data.table(rep = repNo, paramSet = paramSet)[rep(1L, NROW(one$sizes))], one$sizes)))
  if (!P(sim)$repMaps) return(invisible(sim))
  f <- file.path(outputPath(sim), sprintf("hindcast_burnID_rep%02d.tif", repNo))
  terra::writeRaster(sim$rstAnnualBurnID, f, datatype = "INT4S", overwrite = TRUE)
  ## each rep draws its own climate, so the probability maps differ by rep
  maps <- file.path(outputPath(sim), sprintf("hindcast_%s_rep%02d.tif", hindcastRepMaps, repNo))
  Map(function(layer, file) terra::writeRaster(sim$fireSense_IgAndEscapeProbRas[[layer]], file, overwrite = TRUE),
      hindcastRepMaps, maps)
  registerOutputs(c(f, maps), sim)
}

#' Write the hindcast tables and the observed year (hindcast, single mode)
#'
#' At `end(sim)`: the per-rep rows and fire sizes recorded by `hindcastRecord()`, and the observed ignitions,
#' escapes, area burned (natural-cause and all-cause), fire sizes and natural ignition points of `hindcastYear`
#' in the ELF core from `fireSenseUtils::hindcastObserved(coreStart = TRUE)`: fires whose start is in the core,
#' each at its whole extent, core and buffer.
#'
#' @param sim A `simList`.
#'
#' @return The `simList`, invisibly.
hindcastSave <- function(sim) {
  obs <- fireSenseUtils::hindcastObserved(sim$rasterToMatchELF, sim$ignitionFirePoints, sim$firePolys,
                                          P(sim)$hindcastYear, escapeSizeHa = P(sim)$escapeSizeHa,
                                          flammableRTM = sim$flammableRTM, fireCauses = P(sim)$fireCauses,
                                          coreStart = TRUE, burnablePixels = sim$landcoverDT$pixelID)
  tables <- list(reps = mod$hindcastReps, sizes = mod$hindcastSizes, observed = obs$counts,
                 observedSizes = obs$sizes)
  files <- file.path(outputPath(sim), hindcastFiles[names(tables)])
  Map(function(x, f) data.table::fwrite(x, f), tables, files)
  if (!is.null(obs$polys) && NROW(obs$polys)) {
    files <- c(files, file.path(outputPath(sim), hindcastFiles[["observedPolys"]]))
    terra::writeVector(obs$polys, files[[length(files)]], overwrite = TRUE)
  }
  if (!is.null(obs$points) && NROW(obs$points)) {
    files <- c(files, file.path(outputPath(sim), hindcastFiles[["observedPoints"]]))
    terra::writeVector(obs$points, files[[length(files)]], overwrite = TRUE)
  }
  ## named for the hindcast, not time(sim), which is a decimal year here
  files <- c(files, file.path(outputPath(sim), hindcastFiles[["burnMap"]]))
  terra::writeRaster(sim$burnMap, files[[length(files)]], datatype = "INT2U", overwrite = TRUE)
  sim <- registerOutputs(files, sim)
  writeRunMetrics(sim, observed = obs$counts)
}

#' Write this run's metrics row (single mode)
#'
#' One row, written at `end(sim)` to `fireSenseUtils::ELFmetricsFilename(.runName)` in `outputPath(sim)`, for the
#' national map: `fireSenseUtils::readELFmetrics()` collects the runs' rows and `fireSenseUtils::plotELFs(metrics =)`
#' maps them. The row names the run (`runName`), the ELF (`sim$.ELFind`) and the spread and ignition ledger files
#' whose fits the run used, and when those fits were written (`fitWrittenAt()`), so the reader can drop runs made
#' with older fits; then the metrics. A hindcast gives
#' the mean of its rep-years (`sim_*`, from `hindcastRecord()`) and the observed year (`obs_*`); any other run its
#' fires and area burned (`burnSummary`, buffer included) per year `fireSense_burn` burned.
#'
#' @param sim A `simList`.
#' @param observed Hindcast only: `counts` of `fireSenseUtils::hindcastObserved()`.
#'
#' @return The `simList`, invisibly, with the file registered in `outputs(sim)`.
writeRunMetrics <- function(sim, observed = NULL) {
  runName <- P(sim)$.runName
  if (is.na(runName)) runName <- basename(outputPath(sim))
  ledgers <- fitLedgerFiles(sim)
  ## one row, named by `.studyAreaName`; without one, a run over several ELFs (a studyArea_fireSense, whose `.ELFind`
  ## fireSense_ELFs makes all of them) names them all in one, which is not an ELF name (merged ELFs are joined by "_")
  ELF <- if (isTRUE(mod$studyAreaNamed)) P(sim)$.studyAreaName else
    if (is.null(sim$.ELFind)) NA_character_ else paste(sim$.ELFind, collapse = ", ")
  written <- fitWrittenAt(sim)
  row <- data.table::data.table(runName = runName, ELF = ELF,
                                spreadFitFile = ledgers[["spread"]], ignitionFitFile = ledgers[["ignition"]],
                                spreadFitWrittenAt = written[["spread"]], ignitionFitWrittenAt = written[["ignition"]])
  if (is.null(observed)) {
    burn <- params(sim)$fireSense_burn
    burnYears <- if (is.null(burn)) NA_integer_ else
      length(seq(burn$.runInitialTime, end(sim), by = burn$.runInterval))
    row[, `:=`(burnYears = burnYears, firesPerYear = NROW(sim$burnSummary) / burnYears,
               areaBurnedHaPerYear = sum(sim$burnSummary$areaBurnedHa) / burnYears)]
  } else {
    cols <- c("ignitions", "escapes", "areaBurnedHa", "nFires50")
    simulated <- mod$hindcastReps[, lapply(.SD, mean), .SDcols = cols]
    obsCols <- setdiff(names(observed), "year")
    row[, `:=`(hindcastYear = P(sim)$hindcastYear, reps = NROW(mod$hindcastReps))]
    row[, paste0("sim_", cols) := simulated]
    row[, paste0("obs_", obsCols) := observed[, obsCols, with = FALSE]]
  }
  f <- file.path(outputPath(sim), fireSenseUtils::ELFmetricsFilename(runName))
  data.table::fwrite(row, f)
  registerOutputs(f, sim)
}

#' The spread and ignition ledger files whose fits this run used
#'
#' The fit modules' `spreadFitFilename` and `ignitionFitFilename`. With `"latest"`, each ELF's fit comes from the
#' newest ledger file that has it, whatever its suffix: the files are those `fireSenseUtils::latestSpreadFits()`
#' and `latestIgnitionFits()` named (attribute `spreadFitFiles` of `spreadFitPreRun`, `ignitionFitFiles` of
#' `fireSense_IgnitionFittedList`), for the run's ELFs, joined by ", " when they differ. This module has none of
#' the parameters, so they are read from the other modules, which check that they agree.
#'
#' @param sim A `simList`.
#'
#' @return A named character vector, `spread` and `ignition`; `NA` where no module has the parameter, or
#'   where `"latest"` was read but the files are not known.
fitLedgerFiles <- function(sim) {
  fromOthers <- function(name) {
    v <- unique(Filter(Negate(is.null), lapply(params(sim), `[[`, name)))
    if (length(v)) v[[1]]
  }
  ELFinds <- as.character(sim$.ELFind)
  resolve <- function(file, used) {
    if (is.null(file)) return(NA_character_)
    if (!identical(file, "latest")) return(file)
    ## a single-ELF run reads every ELF's rows; only the run's own ELFs' files count
    used <- used[names(used) %in% ELFinds]
    if (length(used)) paste(sort(unique(used)), collapse = ", ") else NA_character_
  }
  c(spread = resolve(fromOthers("spreadFitFilename"), attr(sim$spreadFitPreRun, "spreadFitFiles")),
    ignition = resolve(fromOthers("ignitionFitFilename"), attr(sim$fireSense_IgnitionFittedList, "ignitionFitFiles")))
}

#' When this run's fits were written
#'
#' The `writtenAt` stamp of the run's ELFs' ledger rows (`reproducible::CacheGeoWrite()`): the spread rows'
#' (`spreadFitPreRun`), the ignition fits' (attribute `ignitionFitWrittenAt` of `fireSense_IgnitionFittedList`,
#' from fireSense_ELFs). A run over several ELFs is as old as its oldest fit. `fireSenseUtils::readELFmetrics()`
#' keeps each ELF's runs with the newest fits by it: the ledger file names are labels and need not be dated.
#'
#' @param sim A `simList`.
#'
#' @return A named character vector, `spread` and `ignition` (`"yyyy-mm-dd HH:MM:SS"`, UTC), `NA` where not known.
fitWrittenAt <- function(sim) {
  ELFinds <- as.character(sim$.ELFind)
  oldest <- function(w) {
    w <- w[!is.na(w)]
    if (length(w)) format(min(as.POSIXct(w, tz = "UTC")), "%Y-%m-%d %H:%M:%S", tz = "UTC") else NA_character_
  }
  rows <- sim$spreadFitPreRun
  spread <- if (NROW(rows) && "writtenAt" %in% names(rows))
    rows$writtenAt[as.character(rows[[fireSenseUtils::polygonIDTxt]]) %in% ELFinds]
  ign <- attr(sim$fireSense_IgnitionFittedList, "ignitionFitWrittenAt")
  c(spread = oldest(spread), ignition = oldest(ign[names(ign) %in% ELFinds]))
}

## The hindcast table `name` (of hindcastFiles) of each folder of `dirs`, row-bound, with `set`, the folder's position
readHindcastTable <- function(dirs, name) data.table::rbindlist(lapply(seq_along(dirs), function(i)
  cbind(set = i, data.table::fread(file.path(dirs[i], hindcastFiles[[name]])))), fill = TRUE)

#' Hindcast figures, pooling the replicate folders (multi mode)
#'
#' Reads the files `hindcastSave()` wrote in each replicate folder (a parameter set each) and draws, through
#' `Plots()`, the distributions of the pooled rep-years against the observed year, the fire-size ECDF, and the
#' burn-frequency map with the observed polygons (`fireSenseUtils::plotHindcast*()`).
#'
#' @param sim A `simList`.
#'
#' @return The `simList`, invisibly.
hindcastFigures <- function(sim) {
  dirs <- file.path(P(sim)$simOutputPath, dirnamesFromSet(sim$outputsDF$file, P(sim)$reps))
  dirs <- dirs[dir.exists(dirs)]
  if (!length(dirs)) stop("no replicate folders found in ", P(sim)$simOutputPath)
  reps <- readHindcastTable(dirs, "reps")
  sizes <- readHindcastTable(dirs, "sizes")
  obs <- list(counts = data.table::fread(file.path(dirs[1], hindcastFiles[["observed"]])),
              sizes = data.table::fread(file.path(dirs[1], hindcastFiles[["observedSizes"]])))
  polyFile <- file.path(dirs[1], hindcastFiles[["observedPolys"]])
  polys <- if (file.exists(polyFile)) terra::vect(polyFile)
  ## the burn maps count the rep-years in which a pixel burned; sum them over the parameter sets
  burn <- Reduce(`+`, lapply(dirs, function(d) terra::rast(file.path(d, hindcastFiles[["burnMap"]]))))
  title <- paste(P(sim)$.studyAreaName, P(sim)$hindcastYear)
  checkPath(figurePath(sim), create = TRUE)
  Plots(reps, fn = fireSenseUtils::plotHindcastDistributions, observed = obs, title = title,
        types = P(sim)$.plots, filename = "hindcast_distributions", path = figurePath(sim))
  Plots(sizes$ha, fn = fireSenseUtils::plotHindcastSizes, observed = obs, title = title,
        types = P(sim)$.plots, filename = "hindcast_sizes", path = figurePath(sim))
  Plots(burn, fn = fireSenseUtils::plotHindcastMap, nReps = NROW(reps), firePolys = polys, title = title,
        types = P(sim)$.plots, filename = "hindcast_map", path = figurePath(sim))
  invisible(sim)
}

#' How much of the fire signal each part of the spread model carries (mode 'variancePartition')
#'
#' At `end(sim)`, for each ELF of the run (`sim$.ELFind`; every row of `studyAreaWithSpreadParams` without it), writes
#' `variancePartition.csv` to `outputPath(sim)`, one row per ELF, method, signal and part, and draws one figure per ELF and
#' method through `Plots()` (`fireSenseUtils::plotSignalPartition()`):
#'
#' * method `"model"`: `fireSenseUtils::spreadVariancePartition()` of the ELF's ledger row, over the fit's own pixel-years
#'   (`fireSenseUtils::spreadDesignByYear()`), signals `"between"` and `"within"` years;
#' * method `"commonality"`, with `commonalityLedgers`: `fireSenseUtils::commonalityPartition()` of the ELF's rows of the four
#'   ledgers (`fireSenseUtils::commonalityScores()`).
#'
#' @param sim A `simList`.
#'
#' @return The `simList`, invisibly, with the file registered in `outputs(sim)`.
variancePartitionSave <- function(sim) {
  needObjects(sim, c("studyAreaWithSpreadParams", "fireSense_annualSpreadFitCovariates",
                     "fireSense_nonAnnualSpreadFitCovariates"), "mode is 'variancePartition' (they come from fireSense_dataPrepFit)")
  rows <- ledgerRowsOf(sim$studyAreaWithSpreadParams, sim$.ELFind)
  ELFs <- as.character(rows[[fireSenseUtils::polygonIDTxt]])
  out <- lapply(ELFs, function(elf) {
    row <- ledgerRowsOf(rows, elf)
    design <- fireSenseUtils::spreadDesignByYear(row, sim$fireSense_annualSpreadFitCovariates,
                                                 sim$fireSense_nonAnnualSpreadFitCovariates)
    cbind(ELF = elf, method = "model", fireSenseUtils::spreadVariancePartition(row, design))
  })
  if (!all(is.na(P(sim)$commonalityLedgers))) {
    fits <- commonalityRows(sim)
    out <- c(out, lapply(ELFs, function(elf) {
      byFit <- lapply(fits, function(r) ledgerRowsOf(r, elf))
      areas <- lapply(P(sim)$commonalityHindcastPaths, hindcastAnnualAreasOf, elf = elf)
      scores <- fireSenseUtils::commonalityScores(byFit, annualAreas = areas)
      cbind(ELF = elf, method = "commonality", fireSenseUtils::commonalityPartition(scores))
    }))
  }
  tab <- as.data.frame(data.table::rbindlist(out, fill = TRUE))
  f <- file.path(outputPath(sim), "variancePartition.csv")
  data.table::fwrite(tab, f)
  for (key in unique(paste(tab$ELF, tab$method))) {
    one <- tab[paste(tab$ELF, tab$method) == key, , drop = FALSE]
    Plots(one, fn = fireSenseUtils::plotSignalPartition, title = paste(one$ELF[1], one$method[1]),
          types = P(sim)$.plots, filename = paste0("variancePartition_", one$ELF[1], "_", one$method[1]),
          path = figurePath(sim))
  }
  registerOutputs(f, sim)
}

## Stop, naming them, when any of the objects `needed` is not in `sim`; `why` says why they are needed
needObjects <- function(sim, needed, why) {
  missing <- needed[vapply(needed, function(o) is.null(sim[[o]]), logical(1))]
  if (length(missing))
    stop(why, ", so fireSense_summary needs: ", paste(missing, collapse = ", "))
}

## The rows of ledger rows `rows` (already selected spatially) of the ELFs `ELFs`; every row when `ELFs` is NULL. Stops when an
## ELF has no row, or more than one.
ledgerRowsOf <- function(rows, ELFs) {
  rows <- as.data.frame(rows)
  if (!length(ELFs)) return(rows)
  ids <- as.character(rows[[fireSenseUtils::polygonIDTxt]])
  n <- vapply(as.character(ELFs), function(e) sum(ids == e), integer(1))
  if (any(n != 1L))
    stop("mode 'variancePartition': each ELF needs one ledger row; ",
         paste0(names(n), " has ", n, collapse = ", "))
  rows[match(as.character(ELFs), ids), , drop = FALSE]
}

## The annual areas of the hindcasts of ELF `elf` below `path` (`<path>/<elf>/<year>/<set>/`), every year and set pooled
## (fireSenseUtils::hindcastAnnualAreas()); NULL when `path` is NA or holds none
hindcastAnnualAreasOf <- function(path, elf) {
  if (is.na(path)) return(NULL)
  dirs <- dirname(Sys.glob(file.path(path, elf, "*", "*", hindcastFiles[["reps"]])))
  dirs <- dirs[file.exists(file.path(dirs, hindcastFiles[["observed"]]))]
  if (!length(dirs)) return(NULL)
  fireSenseUtils::hindcastAnnualAreas(readHindcastTable(dirs, "reps"), readHindcastTable(dirs, "observed"))
}

## The rows within `studyArea` of each of the four `commonalityLedgers`, a list named as they are (commonalityScores() checks
## the names)
commonalityRows <- function(sim) {
  sa <- sim$studyArea
  if (is.null(sa)) stop("mode 'variancePartition' with commonalityLedgers needs sim$studyArea")
  if (inherits(sa, "SpatVector")) sa <- sf::st_as_sf(sa)
  lapply(P(sim)$commonalityLedgers, function(f)
    fireSenseUtils::readFitLedger("spread", f, P(sim)$commonalityLedgerFolder, domain = sa, destinationPath = inputPath(sim),
                                  doFit = NA)) # a named fit: that file only, no fallback
}

## The National Fire Database polygon shapefiles, downloaded (once) and unzipped into `dst` by
## prepInputs(), so the access is cached and appears in the download ledger (urlLog(sim)).
## The zip holds two shapefiles (1972-2020 and 2021-2024), so `fun = NA`: prepInputs() returns
## the unzipped paths and each shapefile is read by the caller.
nfdbShapefiles <- function(dst) {
  nfdb_url <- "https://cwfis.cfs.nrcan.gc.ca/downloads/nfdb/fire_poly/current_version/NFDB_poly.zip"
  files <- reproducible::prepInputs(url = nfdb_url, destinationPath = dst, fun = NA)
  grep("NFDB_poly_(1972to2020|2021to2024).*[.]shp$", files, value = TRUE)
}

## The files matching `pattern` anywhere below `<path>/<ELF>/`
filesBelow <- function(path, ELF, pattern) list.files(file.path(path, ELF), pattern, recursive = TRUE, full.names = TRUE)

## ---- NRV report tables (NRV_summary's outputs) ---------------------------------------------------------------
## NRV_summary writes, per reporting layer, lm_nrvComparison.csv (landscape metrics) and, per unit, st_nrvComparison.csv
## (stand-level measures): for each metric the NRV range (lo, hi, mid) over the NRV years, the current condition and its
## position (below, inside, above). What FireSense derives from them is computed here, where it is read.

## The national reporting layers of LandWebUtils::nationalReportingLayers() (NAME_SHORT): their landscape metrics are
## not counted among an ELF's NRV tests, as the ELF's own reporting layers are
nationalReportingLayerNames <- c("Province", "Ecozone", "Protected", "BorealCaribou", "Intact", "Intact2000")

#' Whether each NRV comparison row is a test of the current condition
#'
#' A cover type that leads nowhere, or a species with no biomass, that is 0 in the current condition and in the NRV
#' is not a test. The one definition of the rule, for the ELF map and the regional NRV.
#'
#' @param cmp Rows of an NRV comparison table (`metric`, `current`, `hi`).
#'
#' @return Logical, one per row.
nrvTested <- function(cmp) {
  !((grepl("^lead_", cmp$metric) | startsWith(cmp$metric, "biomass_")) & cmp$current == 0 & cmp$hi == 0)
}

#' The NRV tests of one ELF's report
#'
#' The tested rows (`nrvTested()`) of the landscape-metric comparisons of the ELF's own reporting layers
#' (`csv/lm/<layer>/lm_nrvComparison.csv`, not the national layers) and of the stand-level comparison of the ELF's
#' reporting area (`csv/st/<ELF>/st_nrvComparison.csv`; not its units', nor the weighted table of an ELF layer's unit
#' `csv/st/<layer>/<ELF>/`), found anywhere below `<path>/<ELF>/`.
#'
#' @param path Folder with one subfolder per ELF.
#' @param elf The ELF.
#'
#' @return A `data.table` with `group` ("landscape" or "stand"), `poly`, `metric`, `label` and `position`; `NULL`
#'   when the ELF has no comparison table.
nrvTests <- function(path, elf) {
  lmFiles <- filesBelow(path, elf, "^lm_nrvComparison[.]csv$")
  lmFiles <- lmFiles[basename(dirname(dirname(lmFiles))) == "lm" &
                       !basename(dirname(lmFiles)) %in% nationalReportingLayerNames]
  stFiles <- filesBelow(path, elf, "^st_nrvComparison[.]csv$")
  stFiles <- stFiles[basename(dirname(stFiles)) == elf & basename(dirname(dirname(stFiles))) == "st"]
  read <- function(f, group) {
    ## character even in a table with a header and no rows (fread would read those columns as logical)
    d <- data.table::fread(f, colClasses = list(character = intersect(c("poly", "metric", "label", "position"),
                                                                      names(data.table::fread(f, nrows = 0)))))
    if (!"label" %in% names(d)) d$label <- d$metric
    d <- d[nrvTested(d), ]
    data.table::data.table(group = rep(group, nrow(d)), poly = as.character(d$poly), metric = d$metric,
                           label = d$label, position = d$position)
  }
  tests <- c(lapply(lmFiles, read, "landscape"), lapply(stFiles, read, "stand"))
  if (!length(tests)) NULL else data.table::rbindlist(tests)
}

#' Percentage of each ELF's NRV tests inside the natural range (mode = 'ELFmap')
#'
#' From the comparison tables NRV_summary writes below `<path>/<ELF>/` (`nrvTests()`): the number of tests and of
#' those inside the NRV range, of all groups, and the stand-level tests alone give `pctInsideStand` (`NA` without
#' them). An ELF without the tables is warned about and left out.
#'
#' @param ELFs Character, the ELFs to read.
#' @param path Folder with one subfolder per ELF.
#'
#' @return A `data.table` (no rows if no ELF has the tables) with `ELF`, `nTests`, `nInside`, `pctInside`
#'   (`100 * nInside / nTests`, all groups) and `pctInsideStand` (the same over the stand-level tests).
nrvInsideTable <- function(ELFs, path) {
  one <- function(elf) {
    tests <- nrvTests(path, elf)
    if (is.null(tests)) {
      warning("ELF ", elf, ": no NRV comparison table below ", file.path(path, elf),
              "; it is left out of the NRV map", call. = FALSE)
      return(NULL)
    }
    stand <- tests[tests$group %in% "stand", ]
    data.table::data.table(ELF = elf, nTests = nrow(tests), nInside = sum(tests$position == "inside"),
                           pctInsideStand = if (nrow(stand)) 100 * mean(stand$position == "inside") else NA_real_)
  }
  ## the empty template keeps the columns when no ELF has the tables
  tab <- data.table::rbindlist(c(list(data.table::data.table(ELF = character(), nTests = integer(), nInside = integer(),
                                                              pctInsideStand = numeric())), lapply(ELFs, one)))
  tab$pctInside <- 100 * tab$nInside / tab$nTests
  data.table::setcolorder(tab, c("ELF", "nTests", "nInside", "pctInside", "pctInsideStand"))
  tab
}

## The colours of the NRV page's positions (NRV_summary's `.positionColour`: colour-blind safe) in the order of the
## position codes below (-1), inside (0), above (+1)
positionColours <- c("#2166ac", "#1b9e77", "#7b3294")

#' Position of each ELF's stand-level tests relative to the NRV (mode = 'ELFmap')
#'
#' The stand-level tests of the ELF's reporting area (`nrvTests()`). An ELF without its stand table is warned about
#' and left out.
#'
#' @param ELFs Character, the ELFs to read.
#' @param path Folder with one subfolder per ELF.
#'
#' @return A `data.table` with `ELF`, `metric`, `label` and `code` (-1 below, 0 inside, 1 above the NRV range).
nrvStandPositions <- function(ELFs, path) {
  one <- function(elf) {
    tests <- nrvTests(path, elf)
    cmp <- if (!is.null(tests)) tests[tests$group %in% "stand", ]
    if (is.null(cmp) || !nrow(cmp)) {
      warning("ELF ", elf, ": no st_nrvComparison.csv of its reporting area below ", file.path(path, elf),
              "; it is left out of the stand-level maps", call. = FALSE)
      return(NULL)
    }
    data.table::data.table(ELF = rep(elf, nrow(cmp)), metric = cmp$metric, label = cmp$label,
                           code = c(below = -1, inside = 0, above = 1)[cmp$position])
  }
  data.table::rbindlist(c(list(data.table::data.table(ELF = character(), metric = character(), label = character(),
                                                       code = numeric())), lapply(ELFs, one)))
}

#' Map of Canada's ELFs with `reportedELFs` filled (mode = 'ELFmap')
#'
#' Through `Plots()` with `fireSenseUtils::plotELFs()`, labelled by code, to `simOutputPath` as `ELFmap`.
#' `sim$ELFs` already has fireSense_ELFs' merges applied, so no merge plan is applied again, and no ELF
#' is shaded as few-fire or not fitted: only the reported ones are filled, green, or, with
#' `nrvComparisonPath`, red to green by `nrvInsideTable()` (also written to `simOutputPath` as
#' `ELFmap_insideNRV.csv`) over all tests (`ELFmap`) and, in a second map with the same scale, over the
#' stand-level tests only (`ELFmap_stand`), and one map per stand-level metric, `ELFmap_st_<metric>`, each ELF
#' coloured by its position (below, inside, above the NRV range; `nrvStandPositions()`) and unfilled where the metric
#' is not a test. `plotELFs()` takes a numeric value and cannot label its legend breaks, so the position goes in as a code (-1, 0, 1) with three colours, and the title says what the codes mean.
#'
#' @param sim A `simList`.
#'
#' @return The `simList`, invisibly.
reportedELFsMap <- function(sim) {
  if (is.null(sim$ELFs)) stop("fireSense_summary mode = 'ELFmap' needs `ELFs` (fireSense_ELFs' output)")
  drawMap <- function(colouring, filename) {
    do.call(Plots, c(list(fn = fireSenseUtils::plotELFs, ELFs = sim$ELFs, which = P(sim)$reportedELFs),
                     colouring,
                     list(plan = data.frame(ELF = character(0), action = character(0)),
                          fewFires = character(0), fewFiresFill = NA, arcticFill = NA,
                          labels = "code", labelWhich = "highlighted", buffers = FALSE, axes = "none",
                          filename = filename, path = P(sim)$simOutputPath, types = P(sim)$.plots,
                          deviceArgs = list(width = 10, height = 7.5, units = "in", res = 100))))
  }
  if (is.na(P(sim)$nrvComparisonPath)) {
    drawMap(list(fill = "green"), "ELFmap")
  } else {
    inside <- nrvInsideTable(P(sim)$reportedELFs, P(sim)$nrvComparisonPath)
    if (!nrow(inside)) {
      warning("no ELF has an NRV comparison table below ", P(sim)$nrvComparisonPath, "; the NRV maps are not made",
              call. = FALSE)
    } else {
      data.table::fwrite(inside, file.path(P(sim)$simOutputPath, "ELFmap_insideNRV.csv"))
      nrvColours <- function(metric, title)
        list(metrics = inside, metric = metric, metricCol = grDevices::hcl.colors(100, "RdYlGn"),
             metricRange = c(0, 100), metricTitle = title)
      drawMap(nrvColours("pctInside", "% of tests\ninside the NRV"), "ELFmap")
      drawMap(nrvColours("pctInsideStand", "% of stand tests\ninside the NRV"), "ELFmap_stand")
      positions <- nrvStandPositions(P(sim)$reportedELFs, P(sim)$nrvComparisonPath)
      for (m in unique(positions$metric)) {
        pm <- positions[positions$metric == m, ]
        drawMap(list(fill = NA, metrics = pm, metric = "code", metricCol = positionColours, metricRange = c(-1, 1),
                     metricTitle = paste0(pm$label[1], "\n-1 below \u00b7 0 inside \u00b7 1 above")),
                paste0("ELFmap_st_", gsub("[^A-Za-z0-9_.-]", "_", m)))
      }
    }
  }
  if (isTRUE(P(sim)$burnProbabilityMap)) burnProbabilityMaps(sim)
  invisible(sim)
}

#' National maps of annual burn probability from the reported ELFs (mode = 'ELFmap')
#'
#' `fireSenseUtils::mosaicELFs()` over the `meanAnnualCumulBurnMap.tif` (simulated) and
#' `meanAnnualCumulBurnMapHistoric.tif` (observed) that burnSummaries left below `simOutputPath/<ELF>/` for
#' each of `reportedELFs`: `NRVburnProbability.tif` and `NRVburnProbabilityHistoric.tif` in `simOutputPath`. An ELF
#' with neither file is warned about and left out; with no file at all nothing is written.
#'
#' @param sim A `simList`.
#'
#' @return The two file names, invisibly.
burnProbabilityMaps <- function(sim) {
  stems <- c(NRVburnProbability = "meanAnnualCumulBurnMap", NRVburnProbabilityHistoric = "meanAnnualCumulBurnMapHistoric")
  files <- lapply(stems, function(stem) {
    f <- vapply(P(sim)$reportedELFs, function(elf)
      c(filesBelow(P(sim)$simOutputPath, elf, paste0("^", stem, "[.]tif$")), NA_character_)[1], character(1))
    f[!is.na(f)]
  })
  none <- setdiff(P(sim)$reportedELFs, unlist(lapply(files, names)))
  if (length(none))
    warning("ELF ", paste(none, collapse = ", "), ": no mean annual burn map below ", P(sim)$simOutputPath,
            "; it is left out of the burn probability maps", call. = FALSE)
  files <- files[lengths(files) > 0]
  if (!length(files)) return(invisible(character()))
  filename <- file.path(P(sim)$simOutputPath, paste0(names(files), ".tif"))
  names(filename) <- names(files)
  invisible(fireSenseUtils::mosaicELFs(files, sim$ELFs, filename))
}

#' Observed fires of the study area only, with a date
#'
#' The National Fire Database covers Canada and marks an undated fire `YEAR = -9999`. Keeps the fires
#' (polygons or points) that have a `YEAR` above 0 and touch the extent of `rasterToMatch`.
#'
#' @param x A `SpatVector` with a `YEAR` column.
#' @param rasterToMatch The template `SpatRaster`.
#'
#' @return `x` without the undated fires and the fires outside `rasterToMatch`.
observedInStudyArea <- function(x, rasterToMatch) {
  if (!terra::same.crs(x, rasterToMatch)) x <- terra::project(x, rasterToMatch)
  year <- as.integer(x$YEAR)
  inside <- terra::relate(x, terra::as.polygons(terra::ext(rasterToMatch), crs = terra::crs(rasterToMatch)),
                          "intersects")[, 1]
  x[which(!is.na(year) & year > 0L & inside), ]
}

#' Find the replicate output files and the historical fires (multi mode)
#'
#' Stops if expected burn maps or burn summaries are missing from `simOutputPath`.
#'
#' @param sim A `simList`.
#'
#' @return The `simList`, invisibly, with `mod$simFiles` (the replicate files used),
#'   `mod$firePolys` and `mod$ignitionFirePoints` set, and `P(sim)$years` resolved.
InitMulti <- function(sim) {
  ## check for necessary output files -----------------------------------------------
  ## NOTE: don't load simLists -- slow and unreliable
  mod$useOutputs <- NROW(sim$outputsDF) > 0
  ## without outputsDF, the files on disk say how the rep folders are padded (rep1 or rep01)
  bmbPattern <- "burnMap|burnSummary"
  filesOnDisk <- if (mod$useOutputs) {
    sim$outputsDF$file
  } else {
    fs::dir_ls(
      P(sim)$simOutputPath,
      regexp = bmbPattern,
      recurse = 1,
      type = "file"
    )
  }
  mod$allReps <- dirnamesFromSet(filesOnDisk, P(sim)$reps)
  ## each replicate's folder, named by replicate id; with no files at all, where the folders are expected
  repDirs <- if (length(filesOnDisk)) {
    dirnamesFromSet(filesOnDisk, P(sim)$reps, leafOnly = FALSE)
  } else {
    stats::setNames(file.path(P(sim)$simOutputPath, mod$allReps), names(mod$allReps))
  }
  missingReps <- setdiff(P(sim)$reps, as.integer(names(repDirs)))
  if (length(missingReps)) {
    stop("no ", if (mod$useOutputs) "outputs in outputsDF" else paste("replicate folder under", P(sim)$simOutputPath),
         " for replicate ", paste(missingReps, collapse = ", "))
  }
  ## a file belongs to a replicate only if it is under that replicate's folder, so rep1 is not rep10
  inReps <- vapply(filesOnDisk, function(f) any(startsWith(f, paste0(repDirs, "/"))), logical(1),
                   USE.NAMES = FALSE)
  ## assigned back: P(sim)$years is read downstream, not just for padding
  P(sim)$years <- resolveSimYears(P(sim)$years, sim)
  pad <- padYears(P(sim)$years)

  checkPath(file.path(P(sim)$simOutputPath, "figures", currentModule(sim)), create = TRUE)

  if (mod$useOutputs) {
    mod$bmbs <- filesOnDisk[inReps & grepl(bmbPattern, filesOnDisk) & !grepl("gri|png|txt|xml", filesOnDisk)]

  } else {
    ## the year is in the burn map names only; the burn summary csv has none
    inYears <- !grepl("burnMap", filesOnDisk) |
      grepl(paste0("_year(", paste0(P(sim)$years, collapse = "|"), ")"), filesOnDisk)
    mod$bmbs <- filesOnDisk[inReps & inYears]

    filesUserHas <- c(mod$bmbs)

    filesExpected <- as.vector(rbind(
      repFiles(repDirs, sprintf("burnMap_year%04d.tif", P(sim)$years[2])),
      repFiles(repDirs, "fireSense_burnSummary.csv")
    ))

    filesNeeded <- data.frame(file = filesExpected, exists = filesExpected %in% filesUserHas)

    if (!all(filesNeeded$exists)) {
      missing <- filesNeeded[filesNeeded$exists == FALSE, ]$file
      stop(
        sum(!filesNeeded$exists),
        " simulation files appear to be missing:\n",
        paste(missing, collapse = "\n")
      )
    }
  }
  ## the per-rep outputs are not necessarily under `simOutputPath`/repNN (e.g. runs
  ## restored from another machine), so let the plotting functions use these paths. Without
  ## outputsDF this was left NULL, and the plotting functions stop on a NULL `simFiles`.
  mod$simFiles <- mod$bmbs

  ## get historical fire points and polys -------------------------------------------

  ## TODO: use an updated/working prepInputs version (fireSenseUtils::getFirePolygons?)
  if (exists("firePolys", envir(sim))) {
    mod$firePolys <- sim$firePolys |>
      tidyterra::bind_spat_rows() |>
      tidyterra::mutate(
        YEAR = as.integer(YEAR)
      )
  } else {
    ## clipped to the template raster, as the points below are: read whole, the observed area burned
    ## and escapes were Canada's. min_size_ha = 0 keeps every fire, as before.
    mod$firePolys <- fireregimetools::load_nfdb_polys(nfdbShapefiles(inputPath(sim)),
                                                      study_area = sim$rasterToMatch, min_size_ha = 0) |>
      tidyterra::mutate(MONTH = as.integer(MONTH), DAY = as.integer(DAY))
  }

  ## NFDB points, harmonised and clipped to the template raster by fireregimetools (the URL this
  ## module used to hard-code, .../NFDB_point.zip, returns 404 now)
  mod$ignitionFirePoints <- if (exists("ignitionFirePoints", envir(sim))) {
    sim$ignitionFirePoints
  } else {
    fireregimetools::fetch_nfdb_points(sim$rasterToMatch, dest = inputPath(sim))
  }

  ## the simulations cover the study area and every year; the observed record must too
  mod$firePolys <- observedInStudyArea(mod$firePolys, sim$rasterToMatch)
  mod$ignitionFirePoints <- observedInStudyArea(mod$ignitionFirePoints, sim$rasterToMatch)

  return(invisible(sim))
}

## ---- mode = "nrvRegion": one NRV per unit of a reporting layer across several ELFs ------------------------------
## A region is a reporting layer's units seen across several ELFs, e.g. the Ontario boreal ecoregions, which several
## ELFs share. Each ELF's NRV report (NRV_summary with the FireSense stand measures, `standGroupsCol`) has the stand
## tables of its piece of each unit, csv/st/<layer>/<unit>/, with units.csv (the piece's area and forested area). The
## pieces are combined here, replicate i with replicate i (every ELF's replicate i used the same climate years), into
## one table per unit and one for the whole layer. The ELFs' reporting areas overlap (each includes a buffer shared
## with its neighbours); each ELF's report weighs its units' pixels (`reportingWeights`, weights that add to 1 over
## the ELFs that cover a pixel), so the pieces add up to the unit. Reports without weights count the overlap twice.

#' The regional NRV (mode = 'nrvRegion')
#'
#' The units of `nrvRegionLayer` in the ELF reports `nrvRegionFolders`, each combined across ELFs
#' (`nrvCombineStandParts()`), with the tables and figures of a unit of one ELF under
#' `<simOutputPath>/postprocess/{csv,figures}/st/<layer>/<unit>/`, and the whole layer in `<layer>/<layer>/`. Forest
#' edge density, a landscape metric per hectare, is combined by unit area into
#' `csv/lm/<layer>/lm_nrvComparison.csv`. The NRV years are the last `nrvWindow` of the run (`start(sim)` to
#' `end(sim)`), as in the ELF reports.
#'
#' @param sim A `simList`.
#'
#' @return The `simList`, invisibly.
nrvRegion <- function(sim) {
  layer <- P(sim)$nrvRegionLayer
  folders <- P(sim)$nrvRegionFolders
  if (anyNA(layer) || anyNA(folders)) stop("mode = 'nrvRegion' needs `nrvRegionLayer` and `nrvRegionFolders`", call. = FALSE)
  run <- c(start(sim), end(sim))
  period <- c(run[2] - P(sim)$nrvWindow * diff(run), run[2])
  root <- file.path(P(sim)$simOutputPath, "postprocess")
  sameCutOffs <- nrvRegionCheckCutOffs(folders)
  parts <- nrvRegionParts(folders, layer, P(sim)$nrvRegionUnits)
  if (!length(parts)) stop("No stand tables of layer '", layer, "' in the report folders", call. = FALSE)
  unitOf <- vapply(parts, `[[`, "", "unit")
  groups <- c(split(parts, factor(unitOf, unique(unitOf))), stats::setNames(list(parts), layer))
  lm <- list()
  for (u in names(groups)) {
    ps <- groups[[u]]
    message("fireSense_summary nrvRegion: ", layer, " ", u, " from ", length(ps), " piece(s) of ",
            paste(unique(vapply(ps, `[[`, "", "elf")), collapse = ", "))
    stand <- lapply(ps, function(p) nrvReadStandPart(p$dir))
    if (!sameCutOffs) {
      stand <- lapply(stand, function(p) {
        p$series <- p$series[!nrvCutoffMetric(p$series$metric), ]
        p$cc <- p$cc[!nrvCutoffMetric(p$cc$metric), ]
        p
      })
    }
    comb <- nrvCombineStandParts(stand)
    ## the labels, order and SoF indicator of each metric, as the ELF reports gave them
    info <- unique(data.table::rbindlist(lapply(stand, `[[`, "info"), fill = TRUE), by = "metric")
    nrvRegionOutputs(root, layer, u, comb, info, period)
    lm[[u]] <- nrvCombineLandscapeParts(
      Map(function(p, s) list(lm = if (!is.na(p$lm)) {
        d <- utils::read.csv(p$lm)
        d[nrvSafeName(d$poly) == p$unit, ]
      }, unitHa = s$unitHa), ps, stand), u)
  }
  lm <- do.call(rbind, lm)
  if (!is.null(lm)) lm <- lm[is.finite(lm$current), ] ## as NRV_summary's .nrvComparison()
  if (!is.null(lm) && nrow(lm)) {
    lm$position <- nrvPosition(lm$current, lm$lo, lm$hi)
    d <- reproducible::checkPath(file.path(root, "csv", "lm", layer), create = TRUE)
    utils::write.csv(lm, file.path(d, "lm_nrvComparison.csv"), row.names = FALSE)
  }
  invisible(sim)
}

## A unit name as a file or folder name, as NRV_summary names them
nrvSafeName <- function(x) gsub("[/\\]", "-", x)

## The position of the current condition against the NRV range: "below", "inside" or "above" (an end is inside)
nrvPosition <- function(current, lo, hi) {
  tol <- 1e-9 * pmax(1, abs(lo), abs(hi))
  ifelse(current < lo - tol, "below", ifelse(current > hi + tol, "above", "inside"))
}

## What a stand-level metric is a share or total of, hence what weights it when pieces combine: a total is summed;
## the share of the unit area (forested, youngRecent, burnedRecent) is weighted by the piece's area; a species' share
## of the biomass by the piece's biomass (biomassTg); every other (age_, lead_, bigOld) is a share of the forested area.
nrvStandWeightKind <- function(metric) {
  ifelse(metric == "biomassTg", "sum",
  ifelse(metric %in% c("forested", "youngRecent", "burnedRecent"), "unitHa",
  ifelse(startsWith(metric, "biomass_"), "biomassTg", "forestedHa")))
}

## One piece of a unit: its stand tables in `dir` (csv/st/<layer>/<unit>/ of one ELF's report). As a list: `series`
## (rep, time, metric, value), `cc` (metric, value), `weights` (units.csv), `unitHa`, and `info` (metric, label,
## order, sofIndicator, as the table has them).
nrvReadStandPart <- function(dir) {
  f <- function(x) file.path(dir, x)
  if (!file.exists(f("units.csv"))) {
    stop("No units.csv in ", dir, ": this report was made before the stand tables stored their areas. ",
         "Rerun its nrvreport before combining it.", call. = FALSE)
  }
  w <- utils::read.csv(f("units.csv"), colClasses = c(rep = "character"))
  cmp <- utils::read.csv(f("st_nrvComparison.csv"))
  list(series = utils::read.csv(f("st.csv"))[c("rep", "time", "metric", "value")],
       cc = utils::read.csv(f("st_CC.csv"))[c("metric", "value")], weights = w, unitHa = w$unitHa[w$rep == "CC"],
       info = cmp[intersect(c("metric", "label", "order", "sofIndicator"), names(cmp))])
}

## The pieces of the units of `layer` in the ELF report folders `folders`: a list of `unit`, `elf`, `dir` (its stand
## tables) and `lm` (its landscape-metric comparison file, or NA). A unit that fills a whole ELF has no folder of its
## own: its stand tables are the ELF's, csv/st/<ELF>/, and the layer's lm_nrvComparison.csv names it. `units` (NA:
## all) are the units wanted.
nrvRegionParts <- function(folders, layer, units = NA_character_) {
  parts <- list()
  for (f in folders) {
    csv <- file.path(f, "postprocess", "csv")
    lmFile <- file.path(csv, "lm", layer, "lm_nrvComparison.csv")
    lmFile <- if (file.exists(lmFile)) lmFile else NA_character_
    own <- basename(list.dirs(file.path(csv, "st", layer), recursive = FALSE))
    whole <- if (!is.na(lmFile)) setdiff(nrvSafeName(utils::read.csv(lmFile)$poly), own) else character(0)
    dirs <- c(stats::setNames(file.path(csv, "st", layer, own), own),
              stats::setNames(rep(file.path(csv, "st", basename(f)), length(whole)), whole))
    for (u in names(dirs)) {
      if (is.na(units[1L]) || u %in% units) {
        parts[[length(parts) + 1L]] <- list(unit = u, elf = basename(f), dir = dirs[[u]], lm = lmFile)
      }
    }
  }
  parts
}

## Whether the reports used one set of age-class cutoffs (the ageClassCutOffs line of each DONE.txt of the
## nrvreport; a report without one is not counted). When they differ (northern ELFs use 80% of the default), the age
## classes are not the same classes: say so, naming each report's cutoffs and the metrics left out.
nrvRegionCheckCutOffs <- function(folders) {
  cut <- vapply(file.path(folders, "DONE.txt"), function(f) {
    l <- if (file.exists(f)) grep("^ageClassCutOffs", readLines(f), value = TRUE) else character(0)
    if (length(l)) sub("^ageClassCutOffs\\s*", "", l[1L]) else NA_character_
  }, character(1))
  same <- length(unique(stats::na.omit(cut))) <= 1L
  if (!same) {
    message("fireSense_summary nrvRegion: the ELF reports use different age-class cutoffs (",
            paste0(basename(folders), ": ", cut, collapse = "; "), "); the metrics that depend on them are left out: ",
            "age_<class> and bigOld. Everything else is combined.")
  }
  same
}

## The metrics that depend on the age-class cutoffs: the age classes, and bigOld (the oldest class's lower cutoff)
nrvCutoffMetric <- function(metric) grepl("^age_", metric) | metric == "bigOld"

## Combine the pieces `parts` (nrvReadStandPart()) of one unit, or of several units as the whole layer, into one: for
## each rep and time (and the current condition), each metric by its nrvStandWeightKind(). Only the reps and times all
## pieces have are combined. A type that leads nowhere in a piece is absent there and counts 0; a species' share of
## the biomass is kept only when every piece has it (each ELF keeps its own top species, so a missing one is unknown).
## Returns the combined `series`, `cc` and `weights`, as a piece.
nrvCombineStandParts <- function(parts) {
  long <- do.call(rbind, lapply(seq_along(parts), function(i) {
    p <- parts[[i]]
    d <- rbind(data.frame(p$series, isCC = FALSE),
               data.frame(rep = "CC", time = NA_real_, metric = p$cc$metric, value = p$cc$value, isCC = TRUE))
    d$part <- i
    d$key <- paste(d$rep, d$time)
    w <- p$weights[match(d$key, paste(p$weights$rep, p$weights$time)), ]
    d$unitHa <- w$unitHa
    d$forestedHa <- w$forestedHa
    bio <- d[d$metric == "biomassTg", ]
    d$biomassTg <- bio$value[match(d$key, bio$key)]
    d
  }))
  n <- length(parts)
  common <- function(x, by) names(which(rowSums(table(x, by) > 0) == n))
  keys <- common(long$key, long$part)
  if (!length(keys)) stop("The pieces have no rep and time in common", call. = FALSE)
  isBio <- startsWith(long$metric, "biomass_")
  bio <- unique(long$metric[isBio])
  keepBio <- intersect(bio, common(long$metric[isBio], long$part[isBio]))
  if (length(setdiff(bio, keepBio))) {
    message("fireSense_summary nrvRegion: species shares not in every piece are left out: ",
            paste(setdiff(bio, keepBio), collapse = ", "))
  }
  long <- long[long$key %in% keys & (!startsWith(long$metric, "biomass_") | long$metric %in% keepBio), ]

  pieces <- unique(long[c("part", "key", "unitHa", "forestedHa", "biomassTg")])
  den <- rowsum(pieces[c("unitHa", "forestedHa", "biomassTg")], pieces$key, na.rm = TRUE)
  kind <- nrvStandWeightKind(long$metric)
  wt <- ifelse(kind == "sum", 1, ifelse(kind == "unitHa", long$unitHa,
               ifelse(kind == "forestedHa", long$forestedHa, long$biomassTg)))
  id <- paste(long$key, long$metric, sep = "\r")
  out <- long[!duplicated(id), c("rep", "time", "metric", "isCC", "key")]
  out$value <- rowsum(long$value * wt, id)[paste(out$key, out$metric, sep = "\r"), 1L]
  k <- nrvStandWeightKind(out$metric)
  d <- ifelse(k == "sum", 1, den[cbind(out$key, ifelse(k == "sum", "unitHa", k))])
  out$value <- ifelse(d > 0, out$value / d, 0)

  series <- out[!out$isCC, ]
  series$rep <- as.integer(series$rep)
  series <- series[order(series$rep, series$time, series$metric), c("rep", "time", "metric", "value")]
  w <- out[!duplicated(out$key), c("rep", "time", "key")]
  list(series = series, cc = out[out$isCC, c("metric", "value")],
       weights = data.frame(w[c("rep", "time")], unitHa = den[w$key, "unitHa"], forestedHa = den[w$key, "forestedHa"],
                            row.names = NULL))
}

## The forest edge density and interior forest (the landscape metrics per hectare or per cent of the unit) of one unit
## from its pieces, each a list of `lm` (its rows of lm_nrvComparison.csv: poly, metric, lo, hi, mid, current) and
## `unitHa`: the mean of each of lo, hi, mid and current weighted by the pieces' areas. Only the current condition and the median are exact: the lo and
## hi of the pieces' replicates do not add, so they are approximate, and wider than the combined replicates'. Edges
## along ELF borders are in neither piece. Returns rows of poly, metric, lo, hi, mid, current, or NULL.
nrvCombineLandscapeParts <- function(parts, unit) {
  ## a piece without the metric (no lm table, or no row for the unit) leaves the unit without it: the others are not
  ## the whole unit
  m <- intersect(Reduce(intersect, lapply(parts, function(p) p$lm$metric)), c("forest_ed", "forest_cpland"))
  if (!length(m)) return(NULL)
  w <- vapply(parts, function(p) p$unitHa, numeric(1))
  mean_ <- function(col) vapply(m, function(x) {
    stats::weighted.mean(vapply(parts, function(p) p$lm[[col]][p$lm$metric == x][1L], numeric(1)), w)
  }, numeric(1))
  data.frame(poly = unit, metric = m, lo = mean_("lo"), hi = mean_("hi"), mid = mean_("mid"), current = mean_("current"),
             row.names = NULL)
}

## The tables and figures of one combined unit `comb` (nrvCombineStandParts()) of `layer`, under
## `<root>/{csv,figures}/st/<layer>/<unit>/`: st.csv, st_CC.csv, st_nrvComparison.csv (the NRV range over the NRV years
## `period`, as NRV_summary computes it), units.csv; a figure per group of metrics and the overview of the current
## condition against the NRV. `info` gives each metric's label, order and SoF indicator.
nrvRegionOutputs <- function(root, layer, unit, comb, info, period) {
  sub <- nrvSafeName(unit)
  lab <- function(m) { l <- info$label[match(m, info$metric)]; ifelse(is.na(l), m, l) }
  ## a metric absent at a rep and time, or in the current condition (a type that leads nowhere there), is 0, as
  ## NRV_summary's .fillAbsentMetrics() does
  metrics <- union(comb$series$metric, comb$cc$metric)
  series <- merge(expand.grid(rep = unique(comb$series$rep), time = unique(comb$series$time), metric = metrics,
                              stringsAsFactors = FALSE), comb$series, all.x = TRUE)
  series$value[is.na(series$value)] <- 0
  series <- series[order(series$rep, series$time, series$metric), ]
  series$label <- lab(series$metric)
  cc <- data.frame(metric = metrics, label = lab(metrics), value = comb$cc$value[match(metrics, comb$cc$metric)])
  cc$value[is.na(cc$value)] <- 0
  ## the NRV: the smallest and largest replicate value and the median of the replicate means over the NRV years
  inNrv <- series[series$time >= min(period) - 1e-8 & series$time <= max(period) + 1e-8, ]
  if (!nrow(inNrv)) {
    stop("nrvRegion: no time of the ELF reports' tables (", paste(range(series$time), collapse = " to "),
         ") is in the NRV years ", paste(round(period), collapse = " to "), ": set the times of this run to those of ",
         "the ELF runs", call. = FALSE)
  }
  byTime <- stats::aggregate(value ~ metric + time, inNrv, mean)
  cmp <- data.frame(poly = unit, metric = sort(unique(inNrv$metric)))
  cmp$lo <- as.numeric(tapply(inNrv$value, inNrv$metric, min)[cmp$metric])
  cmp$hi <- as.numeric(tapply(inNrv$value, inNrv$metric, max)[cmp$metric])
  cmp$mid <- as.numeric(tapply(byTime$value, byTime$metric, stats::median)[cmp$metric])
  cmp$current <- cc$value[match(cmp$metric, cc$metric)]
  cmp <- cmp[is.finite(cmp$current), ]
  cmp$position <- nrvPosition(cmp$current, cmp$lo, cmp$hi)
  cmp$label <- lab(cmp$metric)
  for (col in intersect(c("order", "sofIndicator"), names(info))) cmp[[col]] <- info[[col]][match(cmp$metric, info$metric)]

  d <- reproducible::checkPath(file.path(root, "csv", "st", layer, sub), create = TRUE)
  utils::write.csv(series, file.path(d, "st.csv"), row.names = FALSE)
  utils::write.csv(cc, file.path(d, "st_CC.csv"), row.names = FALSE)
  utils::write.csv(cmp, file.path(d, "st_nrvComparison.csv"), row.names = FALSE)
  utils::write.csv(comb$weights, file.path(d, "units.csv"), row.names = FALSE)

  figDir <- reproducible::checkPath(file.path(root, "figures", "st", layer, sub), create = TRUE)
  title <- paste(layer, unit, sep = ": ")
  groups <- list(age = grepl("^age_", series$metric) | series$metric == "bigOld",
                 disturbance = series$metric %in% c("burnedRecent", "youngRecent"),
                 leading = grepl("^lead_", series$metric), speciesBiomass = startsWith(series$metric, "biomass_"),
                 biomass = series$metric == "biomassTg")
  for (g in names(groups)) {
    s <- series[groups[[g]], ]
    if (!nrow(s)) next
    ggplot2::ggsave(file.path(figDir, paste0("stand_", g, ".png")), nrvSeriesFigure(s, cc, period, title),
                    width = 9, height = 5, units = "in")
  }
  if (nrow(cmp)) {
    ncol <- min(4L, nrow(cmp))
    ggplot2::ggsave(file.path(figDir, "current_condition_overview_p1.png"), nrvOverviewFigure(cmp, title, ncol),
                    width = max(8, 4 * ncol), height = 2 + 1.1 * ceiling(nrow(cmp) / ncol), limitsize = FALSE)
  }
  invisible()
}

## A stand-level figure of a combined unit: each replicate a thin line, the median over replicates bold, the current
## condition a circle at the first time, the NRV years shaded; one colour per metric (by its label)
nrvSeriesFigure <- function(series, cc, period, title) {
  med <- stats::aggregate(value ~ label + time, series, stats::median)
  ccPts <- data.frame(label = cc$label[match(unique(series$label), cc$label)], time = min(series$time))
  ccPts$value <- cc$value[match(ccPts$label, cc$label)]
  ggplot2::ggplot(series, ggplot2::aes(time, value, colour = label)) +
    ggplot2::annotate("rect", xmin = min(period), xmax = max(period), ymin = -Inf, ymax = Inf, alpha = 0.15, fill = "orange") +
    ggplot2::geom_line(ggplot2::aes(group = interaction(label, rep)), alpha = 0.35, linewidth = 0.3) +
    ggplot2::geom_line(data = med, linewidth = 1) +
    ggplot2::geom_point(data = ccPts, shape = 1, size = 2.5, stroke = 1) +
    ggplot2::labs(x = "Simulation year", y = NULL, colour = NULL, title = title,
                  caption = "thin lines: replicates; bold: median; circle: current condition; shaded: NRV years") +
    ggplot2::theme_bw(base_size = 12)
}

## The current condition of each metric against its NRV range: a grey bar the range, a tick the median, a dot the
## current condition coloured by its position
nrvOverviewFigure <- function(cmp, title, ncol) {
  cmp$label <- factor(cmp$label, unique(cmp$label[order(if (is.null(cmp$order)) seq_len(nrow(cmp)) else cmp$order)]))
  ggplot2::ggplot(cmp) +
    ggplot2::geom_segment(ggplot2::aes(x = lo, xend = hi, y = 0, yend = 0), colour = "grey75", linewidth = 4) +
    ggplot2::geom_point(ggplot2::aes(x = mid, y = 0), shape = 124, size = 3) +
    ggplot2::geom_point(ggplot2::aes(x = current, y = 0, colour = position), size = 3) +
    ggplot2::scale_colour_manual(values = stats::setNames(positionColours, c("below", "inside", "above")),
                                 drop = FALSE, name = "current condition") +
    ggplot2::facet_wrap(~label, scales = "free_x", ncol = ncol, labeller = ggplot2::label_wrap_gen(30)) +
    ggplot2::labs(x = "metric value (grey bar: NRV range over the NRV years)", y = NULL,
                  title = paste("Current condition relative to the NRV:", title)) +
    ggplot2::theme_bw(base_size = 9) +
    ggplot2::theme(legend.position = "bottom", axis.text.y = ggplot2::element_blank(),
                   axis.ticks.y = ggplot2::element_blank())
}

#' No default inputs
#'
#' Checks that `escapeSizeHa` and `fireCauses`, the escape definition, are the same in every module that sets them
#' (`fireSenseUtils::escapeDefinitionOf()`, an error otherwise), as the fit and the prediction must agree on it.
#'
#' @param sim A `simList`.
#'
#' @return The `simList`, invisibly.
.inputObjects <- function(sim) {
  fireSenseUtils::escapeDefinitionOf(sim)
  return(invisible(sim))
}
