preprocess <- function(spectra,
                       smooth,
                       rmBaseline,
                       sqrtTransform = FALSE,
                       smoothHalfWindowSize = 10,
                       smoothMethod = "SavitzkyGolay",
                       rmBlMethod = "TopHat",
                       SNR,
                       singlePointRecal,
                       normMz,
                       normTol,
                       normMeth,
                       alignTol,
                       halfWindowSize,
                       peakMethod,
                       centroided = centroided
) {
  nm <- names(spectra)

  if(isTruthy(sqrtTransform)) {
    logInfo("applying variance stabilization by sqrt-transform")
    spectra <- suppressWarnings(
      transformIntensity(spectra,
                         method = "sqrt"))
  }



  if(isTruthy(smooth)) {
    if(centroided) {
      logInfo("skipping smoothing because spectra are centroided")
    } else {
      logInfo("smoothing")
      spectra <- suppressWarnings(
        smoothIntensity(spectra,
                        method = smoothMethod,
                        halfWindowSize = smoothHalfWindowSize)
      )
    }
  }

  if(isTruthy(rmBaseline)) {
    if(centroided) {
      logInfo("skipping baseline removal because spectra are centroided")
    } else {
      logInfo("removing baseline")
      spectra <- suppressWarnings(
        removeBaseline(spectra,
                       method = rmBlMethod)
      )
    }

  }

  names(spectra) <- nm
  if(centroided) {
    logInfo("skipping peak detection because spectra are centroided")
    peaks <- spectra
  } else {
    logInfo("detecting peaks")
    peaks <- MALDIcellassay:::.detectPeaks(spectra,
                                           SNR = SNR,
                                           method = peakMethod,
                                           halfWindowSize = halfWindowSize)
  }

  prc <- tryCatch({
    prc <- MALDIcellassay:::.preprocess(peaks_single = peaks,
                                        spec = spectra,
                                        SinglePointRecal = singlePointRecal,
                                        normMz = normMz,
                                        normTol = normTol,
                                        normMeth = normMeth,
                                        alignTol = alignTol,
                                        allowNoMatches = TRUE)

    logInfo("preprocessing done")
    return(prc)
  },
  error = function(cond) {
    prc <- NULL

    # the caller only sees that preprocessing failed, the line says why
    logCondition(cond, prefix = "preprocessing failed: ")
    return(prc)
  })


  return(prc)
}
