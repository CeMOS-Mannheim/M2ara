# Path of the sources when M2ara is loaded from a checkout (development), NULL
# for an installed package: a background process then uses the installed one.
processDevelopmentPath <- function() {
  ns <- tryCatch(asNamespace("M2ara"), error = function(e) NULL)
  if (is.null(ns)) {
    return(NULL)
  }
  path <- tryCatch(getNamespaceInfo(ns, "path"), error = function(e) NULL)
  if (is.null(path) || !dir.exists(path)) {
    return(NULL)
  }
  # an installed package has R/M2ara.rdb, a checkout has R/*.R sources
  r_dir <- file.path(path, "R")
  is_source <- dir.exists(r_dir) && length(list.files(r_dir, pattern = "\\.R$")) > 0L
  if (!is_source) {
    return(NULL)
  }
  path
}

# One button: as soon as a folder is selected, "Process spectra" loads the
# spectra (if necessary) and processes them.
handleButtonStatus <- function(appData) {
  disable("process")

  observeEvent(appData$info_state, {
    if (appData$info_state %in% c("dir_set", "loaded", "processed")) {
      enable("process")
    } else {
      disable("process")
    }
  }, ignoreNULL = FALSE)
}

setConcentrationUnit <- function(appData, input) {
  # always present, so a caller can read it without a NULL check
  appData$conc_warning <- NA_character_

  if(!input$concUnits == "M") {
    message("Changing concentrations to ", input$concUnits, ".\n")
  }

  unitFactor <- switch (input$concUnits,
                        "M" = 1,
                        "mM" = 1e-3,
                        "uM" = 1e-6,
                        "nM" = 1e-9,
                        "pM" = 1e-12,
                        "fM" = 1e-15,
                        1)

  # change concentrations according to unit
  org <- tryCatch(appData$org_conc, error = function(e) NULL)
  if (is.null(org) || length(org) == 0L) {
    return(appData)
  }
  concentrations <- org * unitFactor
  names(appData$spec_all) <- concentrations

  # a range that small is not a concentration range of an assay, it is a folder
  # name that is already in molar units while another unit was selected. The curve
  # fit cannot start from such numbers, and every feature would end as a flat line
  # without a word about why.
  finite <- concentrations[is.finite(concentrations) & concentrations > 0]
  if (length(finite) > 0L && max(finite) < 1e-12) {
    appData$conc_warning <- sprintf(
      paste("The highest concentration is %s M. That is far below any assay and",
            "the curves will not be fittable - check whether the folder names are",
            "already in molar units while another unit is selected."),
      format(max(finite), scientific = TRUE, digits = 2))
  }

  return(appData)
}

checkSpecNamesNumeric <- function(dir, fileFormat) {
  # check if all spectra names/folders have a numeric as name
  # we assume that this numeric is the corresponding concentration
  switch(fileFormat,
         "bruker" = {
           dirs <- basename(list.dirs(dir, recursive = FALSE))

           # convert folder names to numeric.
           # this will return NA if the folder name could not be converted.
           num <- suppressWarnings(as.numeric(dirs))
         },
         "mzml" = {
           files <- basename(list.files(dir, recursive = FALSE))
           files <- tools::file_path_sans_ext(files)
           # convert folder names to numeric.
           # this will return NA if the folder name could not be converted.
           num <- suppressWarnings(as.numeric(files))
         })

  hasNumericNames <- !any(is.na(num))

  return(hasNumericNames)
}

checkSpecNamesFormat <- function(dir, fileFormat) {
  # check if all spectra names/folders have the correct file extension
  # for bruker files we just assume that if we have folders and we find a fid
  # we are good to go
  switch(fileFormat,
         "bruker" = {
           dirs <- basename(list.dirs(dir, recursive = FALSE))

           fidFiles <- list.files(dir, pattern = "fid", recursive = TRUE)

           if(length(dirs) < 1 | length(fidFiles) < 1) {
             return(FALSE)
           }

           return(length(fidFiles)>=length(dirs))
         },
         "mzml" = {
           files <- basename(list.files(dir, pattern = ".mzml|.mzML|.MZML",  recursive = FALSE))

           if(length(files) > 0) {
             return(TRUE)
           }

           return(FALSE)
         })
}

# Merge the meta data lists of several spectra: union of the keys, unique
# values per key. MALDIquant keeps an equivalent helper internal, the app only
# needs the merged values for the measurement summary.
mergeMetaData <- function(metaData) {
  if (length(metaData) == 0L) {
    return(list())
  }

  keys <- unique(unlist(lapply(metaData, names)))
  merged <- lapply(keys, function(key) {
    unique(unlist(lapply(metaData, function(x) x[[key]])))
  })
  names(merged) <- keys
  merged
}

checkMetaData <- function(object) {
  # check if meta data is coming from bruker device
  metaData <- mergeMetaData(
    lapply(getAvgSpectra(object),
           function(x) {
             x@metaData
           })
  )

  terms <- c(metaData$instrument, metaData$spectrometerType,
             metaData$tofMode, metaData$acquisitionMethod,
             metaData$laserAttenuation, metaData$laserShots,
             metaData$laserShots, metaData$path)

  if(any(is.null(terms))) {
    return(FALSE)
  }

 return(TRUE)
}

#' Extract directory path
#'
#' @param object Object of class MALDIassay
#'
#' @return
#' List, containing the data used to do the fits as well as the nlpr curve fit .
getDirectory <- function(object) {
  if (!methods::is(object, "MALDIassay")) {
    stop("object must be of class 'MALDIassay'", call. = FALSE)
  }
  return(object@settings$dir)
}
# current time for console messages (kept local instead of using an internal of
# MALDIcellassay)
m2araTimeNow <- function() {
  format(Sys.time(), "%H:%M")
}
# label for the sidebar while the spectra are read synchronously
spectraLoadingLabel <- function(dir, fileFormat = "mzml") {
  if (is.null(dir) || length(dir) == 0L) {
    return("Reading spectra ...")
  }

  pattern <- if (identical(fileFormat, "bruker")) "fid" else "mzML"
  files <- list.files(dir, pattern = pattern, ignore.case = TRUE, recursive = FALSE)
  n <- length(files)

  if (n == 0L) {
    return("Reading spectra ...")
  }

  sprintf("Reading %d %s file%s ...", n, pattern, if (n == 1L) "" else "s")
}
# entries of a dataset folder whose name is not a number (used for the message
# when no concentration can be derived)
nonNumericNames <- function(dir, fileFormat = "mzml") {
  if (is.null(dir) || length(dir) == 0L || !dir.exists(dir)) {
    return(character(0))
  }

  names <- if (identical(fileFormat, "bruker")) {
    basename(list.dirs(dir, recursive = FALSE, full.names = TRUE))
  } else {
    # only files of the selected format are spectra, the rest is skipped anyway
    stripDataExtension(list.files(dir, pattern = "\\.mzml$", ignore.case = TRUE))
  }

  names[is.na(suppressWarnings(as.numeric(names)))]
}
# The spinner of shinybusy needs a real session; these wrappers keep it harmless
# when the server is driven without a browser (shiny::testServer).
showM2araSpinner <- function() {
  try(shinybusy::show_spinner(), silent = TRUE)
  invisible(NULL)
}

hideM2araSpinner <- function() {
  try(shinybusy::hide_spinner(), silent = TRUE)
  invisible(NULL)
}
# which spectra belong to a file the user left out (names carry the file name
# without its extension, Bruker uses the dataset folder)
excludedSpectrum <- function(spectra, excluded) {
  if (length(excluded) == 0L) {
    return(rep(FALSE, length(spectra)))
  }

  # without names nothing can be matched (the loader filters by file list instead)
  if (is.null(names(spectra)) || length(names(spectra)) != length(spectra)) {
    return(rep(FALSE, length(spectra)))
  }

  key <- function(x) tolower(stripDataExtension(basename(x)))
  keys <- key(names(spectra))
  wanted <- key(unique(excluded))

  keys %in% wanted
}