# Processing pipeline ----------------------------------------------------------
#
# Everything that turns the loaded spectra into a MALDIassay object, without
# shiny input or appData. The server runs this (optionally in a background
# process, see processRunAsync) and the tests use it directly.

# which error state the app shows when the preprocessing fails
processingErrorKind <- function(settings) {
  if (isTRUE(settings$SinglePointRecal)) {
    "recal"
  } else if (identical(settings$normMeth, "mz")) {
    "norm"
  } else {
    "other"
  }
}

# settings the pipeline needs; a plain list so it can be passed to a child
# process or hashed for the cache
processingSettings <- function(input) {
  list(
    SNR = input$SNR,
    SinglePointRecal = isTRUE(input$SinglePointRecal),
    normMz = input$normMz,
    normTol = input$normTol,
    normMeth = input$normMeth,
    alignTol = input$alignTol,
    halfWindowSize = input$halfWindowSize,
    peakMethod = input$peakMethod,
    avgMethod = input$avgMethod,
    binTol = input$binTol,
    VarFilterMethod = input$VarFilterMethod,
    # the unit rescales the concentrations, so it changes the fitted values
    concUnits = input$concUnits,
    # the engine of the dose-response curves, see MALDIcellassay::fitCurve()
    fitEngine = fitEngineOf(input),
    # how the curve family is chosen: 4PL whenever it fits, or the best by AIC
    fitModel = fitModelOf(input)
  )
}

# the model choice of a run; settings without the field use the 4PL
fitModelOf <- function(input) {
  model <- input$fitModel
  if (is.null(model) || length(model) == 0L || is.na(model) || !nzchar(model)) {
    return("prefer4PL")
  }
  as.character(model[[1L]])
}

# the engine of a run; settings without the field (old files, tests) use the default
fitEngineOf <- function(input) {
  engine <- input$fitEngine
  if (is.null(engine) || length(engine) == 0L || is.na(engine) || !nzchar(engine)) {
    return("drc")
  }
  as.character(engine[[1L]])
}

# @param spec_all      loaded spectra, names are the concentrations
# @param spec_idx      logical/numeric index of the spectra to use
# @param centroided    TRUE for centroided data
# @param preprocessing list(sqrtTrans, smooth, rmBl, monoisotopicFilter)
# @param settings      see processingSettings()
# @param progress      function(step) called between the stages
#
# @return list(ok = TRUE, res = <MALDIassay>) or
#         list(ok = FALSE, error = "recal"|"norm"|"other")
processRun <- function(spec_all, spec_idx, centroided, preprocessing, settings,
                       dir = NULL, progress = function(step) NULL) {
  # the caller may want only the stage, or the counter as well
  progress <- adaptProgress(progress)
  progress("start")

  spec_all <- MALDIcellassay:::.repairMetaData(spec_all)

  progress("preprocess")
  prc <- preprocess(
    spectra = spec_all[spec_idx],
    sqrtTransform = preprocessing$sqrtTrans,
    smooth = preprocessing$smooth,
    rmBaseline = preprocessing$rmBl,
    SNR = settings$SNR,
    singlePointRecal = settings$SinglePointRecal,
    normMz = settings$normMz,
    normTol = settings$normTol,
    normMeth = settings$normMeth,
    smoothHalfWindowSize = 3,
    alignTol = settings$alignTol * 1e-3,
    halfWindowSize = settings$halfWindowSize,
    peakMethod = settings$peakMethod,
    centroided = centroided
  )

  if (is.null(prc)) {
    return(list(ok = FALSE, error = processingErrorKind(settings)))
  }

  progress("aggregate")
  avg <- MALDIcellassay:::.aggregateSpectra(
    spec = prc$spec,
    averageMethod = settings$avgMethod,
    SNR = settings$SNR,
    monoisotopicFilter = isTruthy(preprocessing$monoisotopicFilter),
    binTol = settings$binTol * 1e-6,
    normMz = settings$normMz,
    normTol = settings$normTol,
    halfWindowSize = settings$halfWindowSize,
    peakMethod = settings$peakMethod
  )

  # single spectra intensities on the signals of the average spectra: this gives
  # a higher sensitivity for the signal detection while statistics are still
  # calculated on the single spectra
  progress("intensity")
  mz_peaks <- as.numeric(colnames(avg$intmat))
  logInfo("intensity matrix with ", length(mz_peaks), " peaks")
  if (length(mz_peaks) == 0L || is.null(mz_peaks)) {
    logError("no peaks to extract: dim(intmat) = ",
             paste(dim(avg$intmat), collapse = " x "),
             ", classes = ", paste(class(avg$intmat), collapse = "/"))
    stop("The intensity matrix carries no peaks, so no curve can be fitted.")
  }
  singlePeaks <- tryCatch(
    extractIntensity(
      mz = mz_peaks,
      peaks = prc$singlePeaks,
      spec = prc$spec,
      tol = settings$normTol
    ),
    error = function(cond) {
      logError("extractIntensity failed: ", conditionMessage(cond),
               " (mz: ", length(mz_peaks), ", peaks: ", length(prc$singlePeaks),
               ", spec: ", length(prc$spec), ")")
      logTrace()
      stop(cond)
    }
  )

  progress("fit")
  # the variance per feature decides which curves are fitted; keeping it allows a
  # refit with another engine or model without reading the spectra again
  featureVariance <- apply(avg$intmat, 2, var)
  fitIdx <- filterVariance(featureVariance,
                           method = settings$VarFilterMethod)
  logInfo(length(fitIdx), " of ", length(featureVariance),
          " features pass the variance filter")
  engine <- if (is.null(settings$fitEngine)) "drc" else settings$fitEngine
  # the fitting reports how far it is through the progress channel, so nobody has
  # to read the console of the child while it writes it
  fitProgress <- function(done, total) progress("fit", done, total)
  # every single spectrum is fitted, so the covariance of the fit describes the
  # precision of a measurement instead of the one of a concentration mean
  singleMat <- MALDIcellassay::singleSpectraMatrix(singlePeaks)
  fits <- calculateCurveFit(
    intmat = singleMat,
    idx = fitIdx,
    fitEngine = engine,
    fitModel = if (is.null(settings$fitModel)) "prefer4PL" else settings$fitModel,
    conc = attr(singleMat, "conc"),
    progress = fitProgress,
    # one DEBUG line per fitted feature and a WARN line for every feature that
    # could not be fitted: into the log of the session instead of a console that
    # nobody sees
    onLog = function(level, message) logEvent(level, message)
  )

  progress("statistics")
  stat_df <- MALDIcellassay::calculatePeakStatistics(
    curveFits = fits,
    singlePeaks = singlePeaks,
    spec = prc$spec
  )
  progress("statistics_done")

  res <- new(
    "MALDIassay",
    avgSpectra = avg$avgSpec,
    avgPeaks = avg$avgPeaksBinned,
    singlePeaks = singlePeaks,
    singleSpecSpots = extractSpots(prc$spec),
    normFactors = prc$normFac,
    mzShifts = prc$mzShift,
    fits = fits,
    stats = stat_df,
    included_specIdx = prc$idx,
    settings = list(
      Conc = as.numeric(names(singlePeaks)),
      normMz = settings$normMz,
      normTol = settings$normTol,
      varFilterMethod = settings$VarFilterMethod,
      monoisotopicFilter = isTruthy(preprocessing$monoisotopicFilter),
      alignTol = settings$alignTol * 1e-3,
      SNR = settings$SNR,
      normMeth = settings$normMeth,
      binTol = settings$binTol * 1e-6,
      SinglePointRecal = settings$SinglePointRecal,
      fitEngine = if (is.null(settings$fitEngine)) "drc" else settings$fitEngine,
      featureVariance = featureVariance,
      dir = dir
    )
  )

  progress("done")
  list(ok = TRUE, res = res)
}
