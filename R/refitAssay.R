#' Fit an existing result again, with other fit settings
#'
#' @param res     Object of class `MALDIassay`.
#' @param settings List, the processing settings (see `processingSettings()`).
#'
#' @details
#' Only the settings that are used *after* the averaged intensity matrix can be
#' changed here: the engine, the model choice and the variance filter. Everything
#' before that - smoothing, baseline, peak detection, recalibration, alignment,
#' binning, averaging - is baked into the averaged spectra and the intensities a
#' result carries, so those settings need the raw spectra again.
#'
#' The data is not read again: the single spectra intensities are part of the
#' result (`getSinglePeaks()`), the concentration means come from them, and the
#' variance filter only selects features of the averaged matrix
#' (`getIntensityMatrix(res, avg = TRUE)`).
#'
#' @return
#' A `MALDIassay` with new fits and statistics, for the same data.
#' @noRd
refitAssay <- function(res, settings) {
  MALDIcellassay::stopIfNotIsMALDIassay(res)

  # the matrix the pipeline fits: every single spectrum at the m/z of the
  # averaged spectra, which is more m/z than the result reports - the variance
  # filter picks from these
  singleMat <- MALDIcellassay::singleSpectraMatrix(getSinglePeaks(res))
  conc <- attr(singleMat, "conc")

  # the variance the run filtered on. It is part of the result; recomputing it
  # from the averaged spectra gives other values, because that matrix is
  # recalculated from the stored spectra and does not reproduce the one the run
  # used.
  variances <- res@settings$featureVariance
  if (is.null(variances) || length(variances) != ncol(singleMat)) {
    variances <- apply(getIntensityMatrix(res, avg = TRUE), 2, var)
  }
  variances <- variances[colnames(singleMat)]
  fitIdx <- filterVariance(variances, method = settings$VarFilterMethod)

  fits <- calculateCurveFit(
    intmat = singleMat,
    idx = fitIdx,
    # the counters of the fit loop go to the log of the job, where the progress
    # bar reads them
    verbose = TRUE,
    fitEngine = if (is.null(settings$fitEngine)) "drc" else settings$fitEngine,
    fitModel = if (is.null(settings$fitModel)) "prefer4PL" else settings$fitModel,
    conc = conc,
    onLog = function(level, message) logEvent(level, message)
  )

  # the statistics per concentration do not depend on the fit: only the columns
  # that come from it are replaced
  old <- getPeakStatistics(res, summarise = FALSE)
  oldNames <- names(old)
  fromFit <- do.call(rbind, lapply(seq_along(fits), function(i) {
    model <- fits[[i]]$model
    data.frame(mzKey = round(as.numeric(names(fits)[i]), 4),
               R2 = MALDIcellassay:::.fitGoodness(model)$gof,
               fc = MALDIcellassay:::calculateFC(model),
               pIC50 = MALDIcellassay:::.getEstimates(model, 0.5),
               stringsAsFactors = FALSE)
  }))
  old$mzKey <- round(as.numeric(old$mz), 4)
  keep <- c(setdiff(names(old), c("R2", "fc", "pIC50")), "mzKey")
  stat_df <- merge(old[, unique(keep), drop = FALSE], fromFit, by = "mzKey")
  stat_df <- stat_df[!is.na(stat_df$R2), , drop = FALSE]
  stat_df$mzIdx <- as.numeric(as.factor(as.numeric(stat_df$mz)))
  stat_df$mzKey <- NULL
  stat_df <- stat_df[order(as.numeric(stat_df$mz)), , drop = FALSE]
  # the columns keep the order the rest of the app expects
  stat_df <- stat_df[, oldNames, drop = FALSE]

  new(
    "MALDIassay",
    avgSpectra = getAvgSpectra(res),
    avgPeaks = getAvgPeaks(res),
    singlePeaks = res@singlePeaks,
    singleSpecSpots = res@singleSpecSpots,
    normFactors = res@normFactors,
    mzShifts = res@mzShifts,
    fits = fits,
    stats = stat_df,
    included_specIdx = res@included_specIdx,
    settings = c(res@settings[c("Conc", "dir")], list(
      normMz = settings$normMz,
      normTol = settings$normTol,
      varFilterMethod = settings$VarFilterMethod,
      monoisotopicFilter = isTruthy(settings$monoisotopicFilter),
      alignTol = settings$alignTol * 1e-3,
      SNR = settings$SNR,
      normMeth = settings$normMeth,
      binTol = settings$binTol * 1e-6,
      SinglePointRecal = isTRUE(settings$SinglePointRecal),
      fitEngine = if (is.null(settings$fitEngine)) "drc" else settings$fitEngine,
      fitModel = if (is.null(settings$fitModel)) "prefer4PL" else settings$fitModel
    ))
  )
}



