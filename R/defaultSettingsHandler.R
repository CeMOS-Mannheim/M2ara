generateDefaults <- function() {
  defaults <- tibble(concUnits = "M",
                     smooth = TRUE,
                     rmBl = TRUE,
                     sqrtTrans = FALSE,
                     monoisotopicFilter = FALSE,
                     avgMethod = "mean",
                     SNR = 3,
                     normMeth = "mz",
                     VarFilterMethod = "none",
                     SinglePointRecal = TRUE,
                     normTol = 0.1,
                     normMz = 354.1,
                     alignTol = 0,
                     binTol = 100,
                     errorbars = "none",
                     metric = "CRS",
                     showPeaks = TRUE,
                     zoom = 4,
                     plateStat = "Recal-shift",
                     plateScale = FALSE,
                     pcaAlpha = -2,
                     pcaBeta = -3,
                     pcaX = "PC1",
                     pcaY = "PC2",
                     pcaEllipse = 0.67,
                     simpleLoadings = TRUE,
                     num_cluster = 4,
                     centroid_method = "mean",
                     fileFormat = "bruker",
                     halfWindowSize = 20,
                     checkEmpty = TRUE,
                     dir = NULL,
                     peakMethod = "SuperSmoother",
                     fitEngine = "drc",
                     fitModel = "prefer4PL")
  return(defaults)
}

defaultsSettingsHandler <- function(userSavedSettings = "settings.csv") {
  stopifnot(is.character(userSavedSettings))

  #### check for defaults ####
  if(file.exists(userSavedSettings)) {
    # if user saved settings exist use them
    defaults <- read.csv(userSavedSettings) %>%
      tibble()
    logInfo("settings loaded from ", userSavedSettings)
    # fill in any columns that are missing from the saved settings
    default_template <- generateDefaults()
    missing_cols <- setdiff(names(default_template), names(defaults))
    for (col in missing_cols) {
      defaults[[col]] <- default_template[[col]]
    }
  } else {
    defaults <- generateDefaults()
    logInfo("no settings file, defaults loaded")
  }
  # a settings file from before the removal may still say nplr; the engine is
  # gone, so the app starts with drc instead of an empty choice
  if (!"fitEngine" %in% names(defaults) ||
      is.na(defaults$fitEngine[[1L]]) ||
      !identical(as.character(defaults$fitEngine[[1L]]), "drc")) {
    defaults$fitEngine <- "drc"
  }

  defaults$preproc_settings <-  handleDefaultPreprocSetting(
    smooth_lgl = defaults$smooth,
    rmBl_lgl = defaults$rmBl,
    sqrtTrans_lgl = defaults$sqrtTrans,
    monoisotopicFilter_lgl = defaults$monoisotopicFilter)

  return(defaults)
}



