#' Load a folder and process it without a Shiny session
#'
#' @param input      Named list, the values the app reads from its widgets.
#' @param folder     Character, the folder with the spectra.
#' @param mapping    Data frame or `NULL`, the sample sheet.
#' @param settings   List, the processing settings (`processingSettings(input)`).
#' @param progress   Function called with `(stage, done, total)`.
#' @param on_loaded  Function called with the loaded spectra before processing,
#'                   used by the caller to keep them (`NULL` keeps nothing).
#'
#' @details
#' The same two steps the app used to run in its own process, in the order the
#' app runs them: `loadSpectraData()` and `processRun()`. It exists so the whole
#' run can happen in a child process, where reading the spectra - by far the
#' longest step - can report progress and does not freeze the app. The spectra
#' then never have to be sent there.
#'
#' @return
#' List with `ok`, `res` (a `MALDIassay`), `error` and `summary` (the number of
#' spectra, the m/z range and the skipped entries).
#' @noRd
loadAndProcess <- function(input, folder, mapping, settings,
                           progress = function(stage, done, total) NULL,
                           on_loaded = NULL) {
  appData <- emptyAppDataObject()
  appData$selected_dir <- folder
  setInfoState(appData, "dir_set")
  appData$preprocessing <- list(
    smooth = isTRUE(input$smooth),
    rmBl = isTRUE(input$rmBl),
    sqrtTrans = isTRUE(input$sqrtTrans),
    monoisotopicFilter = isTRUE(input$monoisotopicFilter)
  )

  # the callers of processRun() report a stage without counters
  progress <- adaptProgress(progress)
  report <- function(stage, done = NA_integer_, total = NA_integer_) {
    # the stage belongs to every line the pipeline writes until the next one
    logSetStage(stage)
    progress(stage, done, total)
  }

  # the session-free reader reports every spectrum it has read. On a failure it
  # returns nothing and only the state of `appData` says why.
  loaded <- isolate(loadSpectraData(
    input, appData, mapping,
    progress = function(done, total) report("load", done, total)
  ))
  if (!is.null(loaded)) {
    appData <- loaded
  }

  if (!identical(isolate(appData$info_state), "loaded")) {
    return(list(ok = FALSE, error = isolate(appData$info_state),
                problem = isolate(appData$load_problem)))
  }

  appData <- isolate(setConcentrationUnit(appData, input))
  spectra <- isolate(appData$spec_all)
  if (!is.null(on_loaded)) {
    on_loaded(spectra)
  }

  result <- isolate(processRun(
    spectra, isolate(appData$spec_idx), isolate(appData$centroided),
    isolate(appData$preprocessing), settings, dir = folder, progress = report
  ))
  if (!isTRUE(result$ok)) {
    return(list(ok = FALSE, error = result$error))
  }

  list(
    ok = TRUE,
    res = result$res,
    summary = list(
      spectra = length(spectra),
      mzRange = spectraMassRange(spectra),
      skipped = isolate(appData$skipped),
      centroided = isolate(appData$centroided),
      # a concentration range that cannot be fitted is reported with the result,
      # not only in the console
      concWarning = isolate(appData$conc_warning)
    )
  )
}

