loadSpectraData <- function(input, appData, mapping, progress = NULL) {
  if (appData$info_state %in% c("dir_set",
                                "loadErrorNum",
                                "loadErrorFormat")) {
    showM2araSpinner()

    checkEmpty <- input$checkEmpty

    # a sample sheet in the data folder counts like an uploaded one, so it has to
    # be found before the file names are checked
    if (is.null(mapping) || length(mapping) == 0L) {
      auto <- findSampleSheet(appData$selected_dir)
      mapping <- auto$mapping
      if (!is.null(auto$error)) {
        logWarn("ignoring ", auto$file, " in the data folder: ", auto$error)
      }
    }

    # check if all spectra names are numeric/concentrations
    # for later: if pos and neg ctrls are included
    # checkSpecNames needs to return indices of the numeric folders
    if(!length(mapping)>0) {
      if (!checkSpecNamesNumeric(appData$selected_dir, input$fileFormat)) {
        badNames <- nonNumericNames(appData$selected_dir, input$fileFormat)
        appData$load_problem <- paste0(
          "These names are not numeric concentrations: ",
          paste(badNames, collapse = ", "),
          ". Load a sample sheet, or use \"Set concentrations ...\".")
        # the info panel tells the user, the line explains it later
        logError("no numeric concentrations in the folder: ",
                 paste(badNames, collapse = ", "))
        setInfoState(appData, "loadErrorNum")
        hideM2araSpinner()
        return()
      }
    }

    if (!checkSpecNamesFormat(appData$selected_dir, input$fileFormat)) {
      appData$load_problem <- paste0(
        "Wrong file format: the folder holds no '", input$fileFormat,
        "' data. Check the format or pick another folder.")
      logError("no ", input$fileFormat, " data in the folder")
      setInfoState(appData, "loadErrorFormat")
      hideM2araSpinner()
      return()
    }

    switch(input$fileFormat,
           "bruker" = {
             # only sub folders that contain a fid file are datasets, every
             # other folder or file in the directory is ignored
             dirs <- list.dirs(appData$selected_dir, recursive = FALSE, full.names = TRUE)
             isDataset <- vapply(dirs, function(d) {
               # a Bruker dataset has a fid somewhere inside: "<conc>/fid" as well
               # as the usual "<conc>/<spot>/1/1SRef/fid" of a measurement series
               any(tolower(basename(list.files(d, recursive = TRUE, all.files = TRUE))) == "fid")
             }, logical(1))
             skipped <- basename(dirs)[!isDataset]
             appData$skipped <- skipped
             spec_raw <- loadSpectra(appData$selected_dir,
                                     filter = c(skipped, appData$excluded_files),
                                     progress = progress)
             # at the moment we assume Bruker flex data to always be continuous
             appData$centroided <- FALSE
           },
           "mzml" = {
             files <- list.files(appData$selected_dir, recursive = FALSE)
             isMzml <- grepl("\\.mzml$", files, ignore.case = TRUE)
             skipped <- files[!isMzml]
             appData$skipped <- skipped

             # check if data is centroided for first file
             # assume rest is also centroided
             f <- file.path(appData$selected_dir, files[isMzml])
             centroided <- any(stringr::str_detect(readLines(f[1],
                                                             n = -1L),
                                                   pattern = "centroid spectrum"))

             if(centroided) {
               logInfo("found centroided data, empty spectra are not checked")
             }

             # the mzML files may contain chromatograms, the parser warns for
             # every one of them - that is noise and not actionable
             spec_raw <- withCallingHandlers(
               loadSpectraMzML(appData$selected_dir,
                               filter = c(skipped, appData$excluded_files),
                               centroided = centroided,
                               progress = progress),
               warning = function(w) {
                 if (grepl("tag is not supported", conditionMessage(w), fixed = TRUE)) {
                   invokeRestart("muffleWarning")
                 }
               }
             )
             # spot coordinates from the mzML ids, used by the plate map
             spec_raw <- addMzmlSpots(spec_raw)
             appData$centroided <- centroided
             checkEmpty <- FALSE
           })

    if (length(appData$skipped) > 0L) {
      logInfo("skipped ", length(appData$skipped), " entry(ies) that are no ",
              input$fileFormat, " dataset: ",
              paste(utils::head(appData$skipped, 5), collapse = ", "),
              if (length(appData$skipped) > 5L) " ..." else "")
    }
    
    # safety net: the files are already left out while loading, but if a name
    # carries the file name anyway, drop it here as well
    if (length(appData$excluded_files) > 0L) {
      keep <- !excludedSpectrum(spec_raw, appData$excluded_files)
      if (length(keep) == length(spec_raw) && any(!keep)) {
        logInfo("left out ", sum(!keep), " file(s): ",
                paste(utils::head(unique(names(spec_raw)[!keep]), 5), collapse = ", "))
        spec_raw <- spec_raw[keep]
      }
    }
    unique_mz <- purrr::map_lgl(spec_raw, function(x) {
      mz <- mass(x)
      umz <- unique(mz)
      
      # first level check, if length dont match we are done
      if(length(mz) != length(umz)) {
        return(FALSE)
      }

      # detailed check: if all elements match all mz must be unique
      if(all(mz == umz)) {
        return(TRUE)
      }

      return(FALSE)
    })

    if(any(!unique_mz)) {
      # the state is what the app shows, the line is what explains it later
      logError("not all m/z are unique - tims resolved data is not supported")
        setInfoState(appData, "loadErrorUniqueMz")
        hideM2araSpinner()
        return()
    }
    
    
    # concentrations: from the mapping (per file) or from the file names
    files <- names(spec_raw)
    spots <- vapply(spec_raw, function(x) {
      patch <- metaData(x)[["patch"]]
      if (is.null(patch) || length(patch) == 0L) "" else paste(patch, collapse = " ")
    }, character(1))

    concentrations <- NULL
    if (!is.null(mapping) && length(mapping) > 0L) {
      concentrations <- resolveMapping(mapping, files)
      problem <- attr(concentrations, "problem")
      if (is.null(concentrations) || !is.null(problem)) {
        appData$load_problem <- problem
        logError("the sample sheet does not fit the folder: ", problem)
        setInfoState(appData, "loadErrorMapping")
        hideM2araSpinner()
        return()
      }

      unknown <- attr(concentrations, "unknown")
      if (!is.null(unknown) && length(unknown) > 0L) {
        logWarn("sample sheet lists files that are not in the folder: ",
                paste(unknown, collapse = ", "))
      }
      logInfo("changed spectra names using the sample sheet")
    } else {
      concentrations <- suppressWarnings(as.numeric(files))
      if (anyNA(concentrations)) {
        appData$load_problem <- paste0(
          "These names are not numeric concentrations: ",
          paste(unique(files[is.na(concentrations)]), collapse = ", "),
          ". Provide a sample sheet with file names and concentrations.")
        logError("these names are not numeric concentrations: ",
                 paste(unique(files[is.na(concentrations)]), collapse = ", "))
        setInfoState(appData, "loadErrorNum")
        hideM2araSpinner()
        return()
      }
    }

    names(spec_raw) <- concentrations

    # the optional group column (e.g. biological vs technical replicate) is kept
    # in the exported sample sheet
    groups <- NULL
    if (!is.null(mapping) && identical(mapping$kind, "sheet") &&
        "group" %in% names(mapping$sheet)) {
      sheetGroups <- stats::setNames(mapping$sheet$group,
                                     tolower(stripDataExtension(mapping$sheet$file)))
      groups <- unname(sheetGroups[tolower(stripDataExtension(files))])
    }

    appData$samples <- sampleSheet(sheetFiles(files, appData$selected_dir, input$fileFormat),
                                   concentrations, spots, groups)
    appData$mapping_source <- if (is.null(mapping)) {
      "file names"
    } else if (identical(mapping$kind, "list")) {
      "concentration list"
    } else {
      "sample sheet"
    }


    setInfoState(appData, "loaded")

    # make sure that the concentrations are in acending order
    spec_raw <- spec_raw[order(as.numeric(names(spec_raw)))]

    appData$org_conc <- as.numeric(names(spec_raw))

    appData$spec_all <- spec_raw
    if(checkEmpty) {
      logInfo("checking for empty spectra")

      # MAD would be faster but may fail in some circumstances...
      peaks <- detectPeaks(appData$spec_all,
                           SNR = input$SNR,
                           method = "SuperSmoother")
      appData$spec_idx <- vapply(peaks,
                                 function(x) {
                                   ifelse(length(mz(x)) > 0, TRUE, FALSE)
                                 },
                                 FUN.VALUE = TRUE)
      logInfo(sum(appData$spec_idx), "/", length(appData$spec_all),
              " spectra retained")
    } else {
      appData$spec_idx <- rep(TRUE, length(appData$spec_all))
    }

    # the spinner is not hidden here: loading is only the first part of a run, and
    # the caller hides it when everything is done (an error path below hides it
    # itself)
  }
  return(appData)
}
