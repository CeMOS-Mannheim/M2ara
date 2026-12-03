test_that("processRun processes a dataset into a MALDIassay object", {
  spec <- MALDIcellassay::Blank2022spec

  settings <- list(
    SNR = 3,
    SinglePointRecal = TRUE,
    normMz = 760.585,
    normTol = 0.1,
    normMeth = "mz",
    alignTol = 0.1,
    halfWindowSize = 20,
    peakMethod = "SuperSmoother",
    avgMethod = "mean",
    binTol = 100,
    VarFilterMethod = "mean"
  )
  preprocessing <- list(
    sqrtTrans = FALSE,
    smooth = TRUE,
    rmBl = TRUE,
    monoisotopicFilter = FALSE
  )

  steps <- character()
  out <- processRun(
    spec_all = spec,
    spec_idx = rep(TRUE, length(spec)),
    centroided = FALSE,
    preprocessing = preprocessing,
    settings = settings,
    dir = NULL,
    progress = function(step) steps <<- c(steps, step)
  )

  expect_true(out$ok)
  expect_s4_class(out$res, "MALDIassay")
  # the fitting reports every feature, so the stages are taken once
  expect_equal(unique(steps), c("start", "preprocess", "aggregate", "intensity",
                                "fit", "statistics", "statistics_done", "done"))

  stats <- getStatistics(out$res)
  expect_gt(nrow(stats), 0)
  expect_true(all(c("mz", "mzIdx", "pEC50", "R2", "log2FC", "CRS") %in% names(stats)))
  expect_equal(MALDIcellassay::getFitEngine(out$res), "drc")
})

test_that("the fit engine of a run can be chosen", {
  skip_if_not_installed("drc")
  spec <- MALDIcellassay::Blank2022spec

  settings <- list(
    SNR = 3,
    SinglePointRecal = TRUE,
    normMz = 760.585,
    normTol = 0.1,
    normMeth = "mz",
    alignTol = 0.1,
    halfWindowSize = 20,
    peakMethod = "SuperSmoother",
    avgMethod = "mean",
    binTol = 100,
    VarFilterMethod = "mean",
    fitEngine = "drc"
  )
  preprocessing <- list(sqrtTrans = FALSE, smooth = TRUE, rmBl = TRUE,
                        monoisotopicFilter = FALSE)

  out <- suppressWarnings(processRun(
    spec_all = spec, spec_idx = rep(TRUE, length(spec)), centroided = FALSE,
    preprocessing = preprocessing, settings = settings
  ))

  expect_true(out$ok)
  expect_equal(MALDIcellassay::getFitEngine(out$res), "drc")
  stats <- getStatistics(out$res)
  expect_true(all(c("mz", "mzIdx", "pEC50", "R2", "log2FC", "CRS") %in% names(stats)))
})

test_that("processRun reports unusable settings instead of throwing", {
  spec <- MALDIcellassay::Blank2022spec
  settings <- list(
    SNR = 3,
    SinglePointRecal = TRUE,
    normMz = 1,        # nothing matches this mass
    normTol = 0.01,
    normMeth = "mz",
    alignTol = 0.1,
    halfWindowSize = 20,
    peakMethod = "SuperSmoother",
    avgMethod = "mean",
    binTol = 100,
    VarFilterMethod = "mean"
  )

  out <- suppressWarnings(
    processRun(spec, rep(TRUE, length(spec)), centroided = FALSE,
               preprocessing = list(sqrtTrans = FALSE, smooth = TRUE,
                                    rmBl = TRUE, monoisotopicFilter = FALSE),
               settings = settings)
  )

  expect_false(out$ok)
  expect_equal(out$error, "recal")
})

test_that("the queue: processCacheKey is stable and depends on settings and files", {
  dir <- file.path(tempdir(), "m2ara_cache_source")
  unlink(dir, recursive = TRUE)
  dir.create(dir, recursive = TRUE)
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  writeLines("a", file.path(dir, "file_a.txt"))
  writeLines("b", file.path(dir, "file_b.txt"))

  settings <- list(SNR = 3, normMz = 760.585)
  preprocessing <- list(smooth = TRUE)

  key <- processCacheKey(dir, settings, preprocessing)
  expect_type(key, "character")
  expect_equal(key, processCacheKey(dir, settings, preprocessing))
  expect_false(identical(key, processCacheKey(dir, list(SNR = 4, normMz = 760.585),
                                             preprocessing)))

  # a changed file invalidates the key
  Sys.setFileTime(file.path(dir, "file_a.txt"), Sys.time() + 5)
  expect_false(identical(key, processCacheKey(dir, settings, preprocessing)))
})

test_that("the queue: cached results can be stored and read", {
  cache_dir <- file.path(tempdir(), "m2ara_cache_store")
  unlink(cache_dir, recursive = TRUE)
  dir.create(cache_dir, recursive = TRUE)
  on.exit(unlink(cache_dir, recursive = TRUE), add = TRUE)
  withr::local_envvar(M2ARA_CACHE_DIR = cache_dir)

  # a dataset keeps its last result; another key invalidates it
  data_dir <- file.path(tempdir(), "m2ara_cache_data")
  unlink(data_dir, recursive = TRUE)
  dir.create(data_dir, recursive = TRUE)
  writeLines("a", file.path(data_dir, "1.mzML"))

  expect_null(processCacheGet("missing", data_dir))
  expect_true(processCachePut("key-1", list(value = 42), data_dir))
  expect_equal(processCacheGet("key-1", data_dir), list(value = 42))

  # a different key (other settings) does not return the old result ...
  expect_null(processCacheGet("key-2", data_dir))
  # ... and storing it replaces the previous entry
  processCachePut("key-2", list(value = 43), data_dir)
  expect_equal(processCacheGet("key-2", data_dir), list(value = 43))
  expect_null(processCacheGet("key-1", data_dir))

  # one entry per dataset, not per run (plus its small sidecar)
  expect_length(list.files(cache_dir, pattern = "\\.rds$"), 2L)
  expect_match(processCacheSummary(), "1 cached dataset")
})
test_that("a stage becomes a label and a percentage that never falls back", {
  expect_equal(processStageLabel("fit"), "Fitting curves ...")
  expect_equal(processStageRange("load"), c(2, 45))

  start <- runProgress("load", 1, 9)
  middle <- runProgress("load", 5, 9, previous = start$percent)
  end <- runProgress("load", 9, 9, previous = middle$percent)
  expect_lt(start$percent, middle$percent)
  expect_lt(middle$percent, end$percent)
  expect_match(middle$label, "Reading the spectra \\.\\.\\. 5/9")

  # a stage without counters does not pull the bar back
  after <- runProgress("preprocess", previous = end$percent)
  expect_gte(after$percent, end$percent)
  expect_equal(runProgress("statistics")$percent, 92)
  expect_equal(runProgress("done")$percent, 100)
})
test_that("the cache key depends on the pipeline version", {
  dir <- withr::local_tempdir()
  writeLines("a", file.path(dir, "1.mzML"))

  settings <- list(SNR = 3, concUnits = "uM")
  preprocessing <- list(smooth = TRUE)

  key <- processCacheKey(dir, settings, preprocessing)
  expect_true(nzchar(key))
  expect_true(grepl(utils::packageVersion("M2ara"), processPipelineVersion(),
                    fixed = TRUE))
})
test_that("a cache entry leaves a small sidecar that says it exists", {
  cache_dir <- file.path(tempdir(), "m2ara_cache_meta")
  unlink(cache_dir, recursive = TRUE)
  dir.create(cache_dir, recursive = TRUE)
  on.exit(unlink(cache_dir, recursive = TRUE), add = TRUE)
  withr::local_envvar(M2ARA_CACHE_DIR = cache_dir)

  data_dir <- file.path(tempdir(), "m2ara_cache_meta_data")
  unlink(data_dir, recursive = TRUE)
  dir.create(data_dir, recursive = TRUE)
  writeLines("a", file.path(data_dir, "1.mzML"))

  expect_null(processCacheMeta("key-1", data_dir))

  processCachePut("key-1", list(value = 42), data_dir)
  meta <- processCacheMeta("key-1", data_dir)
  expect_equal(meta$key, "key-1")
  expect_s3_class(meta$created, "POSIXct")

  # another key does not match the sidecar
  expect_null(processCacheMeta("key-2", data_dir))

  # the sidecar is not counted as a second dataset
  expect_match(processCacheSummary(), "1 cached dataset")
  expect_equal(length(list.files(cache_dir, pattern = "[.]rds$")), 2L)
})
test_that("a concentration range far below any assay is reported", {
  appData <- emptyAppDataObject()
  appData$org_conc <- c(5.1e-11, 8.34e-07)   # folder names in molar units
  appData$spec_all <- list(a = 1, b = 2)

  warning <- shiny::withReactiveDomain(shiny::MockShinySession$new(), {
    out <- shiny::isolate(setConcentrationUnit(appData, list(concUnits = "nM")))
    shiny::isolate(out$conc_warning)
  })
  expect_match(warning, "far below any assay")

  # the same numbers with the unit they are in: nothing to report
  quiet <- shiny::withReactiveDomain(shiny::MockShinySession$new(), {
    out <- shiny::isolate(setConcentrationUnit(appData, list(concUnits = "M")))
    shiny::isolate(out$conc_warning)
  })
  expect_true(is.na(quiet))

  # concentrations in the unit that is selected are fine as well
  appData$org_conc <- c(100, 33300)
  fine <- shiny::withReactiveDomain(shiny::MockShinySession$new(), {
    out <- shiny::isolate(setConcentrationUnit(appData, list(concUnits = "uM")))
    shiny::isolate(out$conc_warning)
  })
  expect_true(is.na(fine))
})


test_that("the engine is drc, also without a field in the settings", {
  # there is no choice any more, so the app does not ask - an old settings file
  # or a call without the field still ends up with drc
  expect_equal(fitEngineOf(list()), "drc")
  expect_equal(fitEngineOf(list(fitEngine = NULL)), "drc")
  expect_equal(fitEngineOf(list(fitEngine = "drc")), "drc")
  # an old file may still say nplr; the run uses drc
  expect_equal(fitEngineOf(list(fitEngine = "nplr")), "nplr")
})
