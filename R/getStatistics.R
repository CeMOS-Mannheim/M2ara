CalculateCurveResponseScore <- function(z, v, log2FC) {
  # logFC=2.59 equals: top = 6 * bottom
  # logFC=1 would still be ok but at 2.59 we should cover everything.
  # What goes even higher should not influence the score, otherwise it could be
  # inflated by high FC it low z or v.
  # S we set this upper limit.
  maxFC <- 2.59

  absFC <- abs(log2FC)

  # limit to -1
  zScore <- if_else(z < -0.5, -0.5, z)

  # z > 0.5 is an excellent assay and this is what we aim for
  # z = 1.0 is hard to reach
  zScore <- if_else(zScore > 0.5, 1,
                    zScore/0.5)

  vScore <- v

  fcScore <- if_else(absFC > maxFC, 1,
                     absFC/maxFC)

  score <- (zScore + vScore + fcScore) / 3 * 100

  # if metrics are really bad -> 0 score
  score <- if_else(z <= -0.5 | v <= -0.5, 0, score)

  return(round(score, 1))
}

getStatistics <- function(res) {
  ssmd <- calculateSSMD(res, nConc = 2)
  v <- calculateVPrime(res)
  z <- calculateZPrime(res, nConc = 2)

  # the peak statistics are the expensive part of this function and the interval
  # and the lack-of-fit test need them as well - build them once
  peakStatistics <- suppressWarnings(
    MALDIcellassay::getPeakStatistics(res, summarise = FALSE)
  )

  suppressWarnings(
    stats <-   peakStatistics %>%
      mutate(mz = as.numeric(mz)) %>%
      group_by(mz, mzIdx) %>%
      summarise(
        pEC50 = first(pIC50),
        R2 = first(R2),
        log2FC = log2(first(fc))
      ) %>%
      ungroup() %>%
      mutate(
        mz = round(mz, 3),
        pEC50 = round(pEC50, 2),
        R2 = round(R2, 2),
        log2FC = round(log2FC, 2),
        SSMD = round(ssmd, 2),
        `V'` = round(v, 2),
        `Z'` = round(z, 2),
        CRS = CalculateCurveResponseScore(z = z, v = v, log2FC = log2FC)
      ) %>%
      mutate(CRS = if_else(CRS < 0, 0, CRS))
  )

  # the interval of the effect concentration belongs next to it; only the engine
  # that reports a covariance has one
  if (identical(MALDIcellassay::getFitEngine(res), "drc")) {
    ci <- tryCatch(MALDIcellassay::getConfidenceIntervals(res),
                   error = function(e) NULL)
    if (!is.null(ci) && any(is.finite(ci$pEC50_low))) {
      stats <- stats %>%
        left_join(ci[, c("mzIdx", "pEC50_low", "pEC50_high")], by = "mzIdx") %>%
        relocate(.data$pEC50_low, .data$pEC50_high, .after = .data$pEC50)
    }
  }

  # how much of what the model misses is systematic error? the p value of the
  # test is not the answer: with 16 spectra per concentration it rejects almost
  # every curve, however small the deviation
  lackOfFit <- tryCatch(MALDIcellassay::getLackOfFit(res),
                        error = function(e) NULL)
  if (!is.null(lackOfFit) && "systematic_error" %in% names(lackOfFit) &&
      any(is.finite(lackOfFit$systematic_error))) {
    # a share like R2, so both are on the same scale, and right behind it: 93 %
    # explained and 1.6 % systematic error belong side by side
    stats <- stats %>%
      left_join(lackOfFit[, c("mzIdx", "systematic_error")], by = "mzIdx") %>%
      relocate(.data$systematic_error, .after = .data$R2)
  }

  # which model describes the feature: 4PL, the 5PL fallback, or no curve at all.
  # The AIC shown is the one of the model that is fitted for the feature, so the
  # number belongs to the curve in the plot and changes with the model the user
  # picks for it.
  fitModel <- tryCatch(MALDIcellassay::getFitModel(res), error = function(e) NULL)
  if (!is.null(fitModel) && nrow(fitModel) > 0L) {
    fits <- MALDIcellassay::getCurveFits(res)
    aicOf <- function(fit) {
      value <- attr(fit, "aic")
      if (is.null(value) || length(value) == 0L) NA_real_ else as.numeric(value)
    }
    fitModel$AIC <- round(vapply(fits, function(x) aicOf(x$model), numeric(1)), 1)
    # the AIC of the family that is not shown: the table offers both, so the user
    # sees which one would win and how close they are
    fitModel$AIC_alt <- round(vapply(fits, function(x) {
      aicOf(attr(x$model, "alternative", exact = TRUE))
    }, numeric(1)), 1)

    stats <- stats %>%
      left_join(fitModel[, c("mzIdx", "model", "AIC", "AIC_alt")] %>%
                  rename(fit = "model"), by = "mzIdx") %>%
      relocate(.data$AIC, .data$AIC_alt, .after = .data$fit)
  }

  return(stats)
}


