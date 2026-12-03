# Feature comparison -----------------------------------------------------------
#
# Several features side by side: the concentration-response curves as one overlay
# (colour = m/z, the concentration is the x axis) and the peak profiles as a
# 2 x 2 grid that keeps the concentration colours.

# colours for the compared features: deliberately not the viridis palette that
# is used for the concentrations (Okabe-Ito, colour blind friendly)
featureColours <- function(n) {
  palette <- c("#D55E00", "#009E73", "#CC79A7", "#0072B2")
  rep(palette, length.out = n)
}

# intensities of one m/z in the single spectra, per concentration
singlePeakStats <- function(res, mz) {
  int <- vapply(getSinglePeaks(res), function(x) {
    idx <- match.closest(mz, mass(x), tolerance = 0.01)
    intensity(x)[idx]
  }, numeric(1))

  tibble::tibble(x = getConc(res), int = int) %>%
    dplyr::group_by(.data$x) %>%
    dplyr::summarise(
      sd = stats::sd(.data$int),
      sem = .data$sd / sqrt(dplyr::n()),
      .groups = "drop"
    )
}

#' Overlay of the curves of several features
#'
#' @param res       MALDIassay object
#' @param mzIdxs    indices of the features (max 4)
#' @param errorbars "none", "sd" or "sem"
#' @param normalize scale every curve to its own min/max
#'
#' @return ggplot object
plotCurvesOverlay <- function(res, mzIdxs, errorbars = "none", normalize = FALSE,
                               colour = NULL) {
  errorbars <- match.arg(errorbars, c("none", "sd", "sem"))
  mzIdxs <- mzIdxs[!is.na(mzIdxs)]
  if (length(mzIdxs) == 0L) {
    stop("no feature selected", call. = FALSE)
  }

  fits <- getCurveFits(res)[mzIdxs]
  mz_vals <- as.numeric(names(fits))

  curve_rows <- vector("list", length(fits))
  band_rows <- vector("list", length(fits))
  point_rows <- vector("list", length(fits))

  for (i in seq_along(fits)) {
    mz <- mz_vals[i]

    # the curve and the data points of a fit, for both fit engines
    curve <- MALDIcellassay::getFittedCurve(res, mzIdxs[i])
    curve_rows[[i]] <- tibble::tibble(
      mz = mz,
      x = curve$conc,
      y = curve$intensity
    )

    # how well the curve itself is determined (only drc reports a covariance)
    band <- tryCatch(MALDIcellassay::getFittedCurveInterval(res, mzIdxs[i]),
                     error = function(e) NULL)
    if (!is.null(band) && any(is.finite(band$lower))) {
      band_rows[[i]] <- tibble::tibble(
        mz = mz,
        x = band$conc,
        lower = band$lower,
        upper = band$upper
      )
    }

    stats <- singlePeakStats(res, mz)
    observed <- MALDIcellassay::getCurveData(res, mzIdxs[i])
    points <- tibble::tibble(
      mz = mz,
      x = observed$conc,
      y = observed$intensity
    )
    points$sd <- stats$sd[seq_len(nrow(points))]
    points$sem <- stats$sem[seq_len(nrow(points))]

    point_rows[[i]] <- points
  }

  curves <- dplyr::bind_rows(curve_rows)
  bands <- dplyr::bind_rows(band_rows)
  points <- dplyr::bind_rows(point_rows)

  if (isTRUE(normalize)) {
    # curve and points are scaled to their own range, as before; the band
    # belongs to its curve and is scaled with it
    curveRanges <- curves %>%
      dplyr::group_by(.data$mz) %>%
      dplyr::summarise(lo = min(.data$y, na.rm = TRUE),
                       hi = max(.data$y, na.rm = TRUE), .groups = "drop")
    scale01 <- function(d) {
      rng <- range(d$y, na.rm = TRUE)
      if (!is.finite(diff(rng)) || diff(rng) == 0) {
        d$y <- 0
      } else {
        d$y <- (d$y - rng[1]) / diff(rng)
      }
      d
    }
    curves <- dplyr::group_by(curves, .data$mz) %>%
      dplyr::group_modify(~ scale01(.x)) %>%
      dplyr::ungroup()
    points <- dplyr::group_by(points, .data$mz) %>%
      dplyr::group_modify(~ scale01(.x)) %>%
      dplyr::ungroup()
    if (nrow(bands) > 0L) {
      bands <- dplyr::group_by(bands, .data$mz) %>%
        dplyr::group_modify(function(d, key) {
          r <- curveRanges[curveRanges$mz == key$mz, ]
          span <- r$hi - r$lo
          if (!is.finite(span) || span == 0) {
            d$lower <- 0
            d$upper <- 0
          } else {
            d$lower <- (d$lower - r$lo) / span
            d$upper <- (d$upper - r$lo) / span
          }
          d
        }) %>%
        dplyr::ungroup()
    }
  }

  mz_labels <- sprintf("%.2f", mz_vals)
  points$mz <- factor(sprintf("%.2f", points$mz), levels = mz_labels)
  curves$mz <- factor(sprintf("%.2f", curves$mz), levels = mz_labels)
  if (nrow(bands) > 0L) {
    bands$mz <- factor(sprintf("%.2f", bands$mz), levels = mz_labels)
  }

  # the band takes the colour of its curve, so a single curve stays black
  bandColours <- if (is.null(colour)) {
    featureColours(length(mz_vals))
  } else {
    rep(colour, length(mz_vals))
  }

  # the band of the fitted curve goes first, so the curve is drawn on top of it.
  # One layer per feature with a fixed fill: a fill aesthetic would add a second
  # legend next to the colour legend, and plotly shows it as "(m/z, 1)".
  p <- ggplot2::ggplot()
  if (nrow(bands) > 0L) {
    for (i in seq_along(mz_labels)) {
      part <- bands[bands$mz == mz_labels[i], , drop = FALSE]
      if (nrow(part) == 0L) {
        next
      }
      p <- p +
        ggplot2::geom_ribbon(
          data = part,
          ggplot2::aes(x = .data$x, ymin = .data$lower, ymax = .data$upper),
          fill = bandColours[i],
          # a band that is readable, not a hint
          alpha = 0.3, colour = NA,
          show.legend = FALSE
        )
    }
  }

  p <- p +
    ggplot2::geom_line(
      data = curves,
      ggplot2::aes(x = .data$x, y = .data$y, col = .data$mz),
      linewidth = 1, alpha = 0.8
    ) +
    ggplot2::geom_point(
      data = points,
      ggplot2::aes(x = .data$x, y = .data$y, col = .data$mz),
      size = 2, shape = 1, stroke = 0.8
    ) +
    ggplot2::scale_colour_manual(values = if (is.null(colour)) {
    featureColours(length(mz_vals))
  } else {
    rep(colour, length(mz_vals))
  }) +
    ggplot2::scale_x_continuous(labels = function(b) scales::label_scientific()(10^b),
                                breaks = unique(points$x)) +
    ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 45, hjust = 1)) +
    ggplot2::labs(
      x = "Conc.",
      y = if (isTRUE(normalize)) "Intensity (normalized)" else "Intensity",
      col = "m/z",
      title = paste0(length(mzIdxs), " features: ",
                     paste(round(mz_vals, 2), collapse = ", "))
    )

  # ggplotly() drops geom_ribbon, so the band data travels with the plot and
  # `addCurveBand()` draws it in the interactive plot
  attr(p, "m2araBand") <- if (nrow(bands) > 0L) bands else NULL

  # a biphasic curve turns: mark where, so a hook is visible as one. Only the
  # features that are fitted with that family have an entry.
  hooks <- tryCatch(MALDIcellassay::getHook(res, mzIdxs), error = function(e) NULL)
  if (!is.null(hooks) && any(hooks$hooked)) {
    hooks <- hooks[hooks$hooked & is.finite(hooks$hook_dose), , drop = FALSE]
    if (nrow(hooks) > 0L) {
      hook_rows <- lapply(seq_len(nrow(hooks)), function(i) {
        part <- curves[abs(curves$x - log10(hooks$hook_dose[i])) ==
                         min(abs(curves$x - log10(hooks$hook_dose[i]))), , drop = FALSE]
        if (nrow(part) == 0L) {
          return(NULL)
        }
        data.frame(x = part$x[1], y = part$y[1],
                   label = sprintf("max +%.0f %% @ %s",
                                   hooks$hook_max[i],
                                   format(signif(hooks$hook_dose[i], 2))),
                   mz = factor(sprintf("%.2f", hooks$mz[i]), levels = mz_labels))
      })
      hook_points <- dplyr::bind_rows(hook_rows)
      if (nrow(hook_points) > 0L) {
        p <- p +
          ggplot2::geom_point(data = hook_points,
                              ggplot2::aes(x = .data$x, y = .data$y, col = .data$mz),
                              shape = 17, size = 3, show.legend = FALSE) +
          ggplot2::geom_text(data = hook_points,
                             ggplot2::aes(x = .data$x, y = .data$y, label = .data$label),
                             vjust = -1, size = 3, show.legend = FALSE)
      }
    }
  }

  if (errorbars == "sd") {
    p <- p + ggplot2::geom_errorbar(
      data = points,
      ggplot2::aes(x = .data$x, ymin = .data$y - .data$sd, ymax = .data$y + .data$sd,
                   col = .data$mz),
      width = 0.1, alpha = 0.5
    )
  }
  if (errorbars == "sem") {
    p <- p + ggplot2::geom_errorbar(
      data = points,
      ggplot2::aes(x = .data$x, ymin = .data$y - .data$sem, ymax = .data$y + .data$sem,
                   col = .data$mz),
      width = 0.1, alpha = 0.5
    )
  }

  p
}

#' Add the confidence band of the fits to an interactive plot
#'
#' @details
#' `ggplotly()` does not convert `geom_ribbon`, so the band is drawn as a plotly
#' ribbon instead, behind the curves. The data comes from the ggplot object
#' (\code{attr(p, "m2araBand")}), already scaled like its curve.
#'
#' @param pl Plotly object of the curve plot.
#' @param p  The ggplot object it was made from.
#'
#' @return
#' The plotly object with the band.
#' @noRd
addCurveBand <- function(pl, p) {
  band <- attr(p, "m2araBand", exact = TRUE)
  if (is.null(band) || nrow(band) == 0L) {
    return(pl)
  }

  # newer versions of plotly do convert the ribbon of the ggplot object, older
  # ones drop it; add the band only when it is missing
  filled <- vapply(pl$x$data, function(trace) {
    !is.null(trace$fill) && !identical(as.character(trace$fill), "none")
  }, logical(1))
  if (any(filled)) {
    return(pl)
  }

  traces <- list()
  for (feature in unique(band$mz)) {
    part <- band[as.character(band$mz) == as.character(feature), , drop = FALSE]
    if (!any(is.finite(part$lower)) || !any(is.finite(part$upper))) {
      next
    }
    # a ribbon in plotly is one filled polygon: up along the upper bound and
    # back along the lower one
    traces[[length(traces) + 1L]] <- list(
      type = "scatter",
      mode = "lines",
      x = c(part$x, rev(part$x)),
      y = c(part$upper, rev(part$lower)),
      fill = "toself",
      fillcolor = "rgba(90, 90, 90, 0.22)",
      line = list(width = 0),
      hoverinfo = "skip",
      showlegend = FALSE
    )
  }
  if (length(traces) == 0L) {
    return(pl)
  }

  # the band belongs behind the curves
  pl$x$data <- c(traces, pl$x$data)
  pl
}
# peak profiles of several features as a grid (2 columns by default); every
# panel keeps its own axes, which a plotly subplot does not
peakGrid <- function(res, mzIdxs, tol, centroided, showPeaks, ncol = 2) {
  mzIdxs <- mzIdxs[!is.na(mzIdxs)]
  if (length(mzIdxs) == 0L) {
    stop("no feature selected", call. = FALSE)
  }

  plots <- lapply(mzIdxs, function(idx) {
    mz <- getMzFromMzIdx(res, idx)
    plotPeak(res, mzIdx = idx, tol = tol, centroided = centroided,
             showPeaks = showPeaks) +
      ggplot2::labs(title = paste0("m/z ", sprintf("%.2f", mz))) +
      # keep the target m/z in the middle, even when the window reaches past
      # the measured range
      ggplot2::coord_cartesian(xlim = c(mz - tol, mz + tol))
  })

  # the app theme (set in .onLoad) applies to all panels
  patchwork::wrap_plots(plots, ncol = ncol, guides = "collect")
}