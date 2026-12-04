downloadHandlerPlots <- function(res, mzIdx, errorbars, zoom, centroided = FALSE,
                                  showPeaks = TRUE, plot_ready) {
  downloadHandler(
    filename = function()  {
      if (plot_ready) {
        paste0(basename(getDirectory(res)),
               "_mz", round(getMzFromMzIdx(res,
                                           mzIdx), 2),
               ".png")
      }
    },
    content = function(file) {
      if (length(mzIdx) == 0L || is.na(mzIdx)) {
        logError("download of the plot without a selected feature")
        warning("Select a feature first.")
        return(invisible(NULL))
      }
      if (plot_ready) {
        # generate plots at download time (avoids out-of-scope variable issues)
        p_curve <- plotCurves(res,
                              mzIdx = mzIdx,
                              errorbars = errorbars) +
          labs(title = paste0("m/z = ",
                              round(getMzFromMzIdx(res, mzIdx), 2)))

        p_peak <- plotPeak(res,
                           mzIdx = mzIdx,
                           tol = zoom,
                           centroided = centroided,
                           showPeaks = showPeaks) +
          labs(title = NULL)

        p_main <- p_curve + p_peak

        ggsave(file,
               plot = p_main,
               device = "png",
               scale = 1.8,
               bg = "white",
               dpi = 600,
               width = 183,
               height = 122,
               units = "mm")
      } else {
        logError("download of the plot without a processed result")
        warning("Nothing to download. Load and process data.")
      }
    })
}
