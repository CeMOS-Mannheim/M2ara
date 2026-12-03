# the settings as a data frame (one row); pure function so it can also run in
# a download handler or a background process
settingsDataFrame <- function(input, selected_dir = NULL) {
  inputList <- shiny::reactiveValuesToList(input)

  # filter inputs
  classes <- vapply(inputList, function(x) class(x)[1], character(1))
  sel_class <- "mzTable|shiny"
  sel_name <-  "mzTable|shiny|plotly|dir|preproc_settings|mapping|m2ara"

  fil_inputList <- inputList[!grepl(sel_class, classes)]
  fil_inputList <- fil_inputList[!grepl(sel_name, names(fil_inputList))]

  fil_inputList$smooth <-
    handlePreprocSettings(input$preproc_settings,
                          "smooth")

  fil_inputList$rmBl <-
    handlePreprocSettings(input$preproc_settings,
                          "rmBl")

  fil_inputList$sqrtTrans <-
    handlePreprocSettings(input$preproc_settings,
                          "sqrtTrans")

  fil_inputList$monoisotopicFilter <-
    handlePreprocSettings(input$preproc_settings,
                          "monoisotopicFilter")

  # the engine is no longer a choice: drc is the only one. It stays in the file
  # so that an export names what the curves were fitted with
  fil_inputList$fitEngine <- "drc"

  # add dir value
  if (!is.null(input$dir)) {
    dir_path <- as.character(parseDirPath(getVolumes(), input$dir))
    if(length(dir_path) > 0) {
      fil_inputList$dir <- dir_path
    }
  }

  # the folder may come from the settings file itself instead of the chooser; then
  # input$dir is empty and the folder would be lost on the next start
  if (is.null(fil_inputList$dir) && !is.null(selected_dir) &&
      length(selected_dir) == 1L && nzchar(selected_dir)) {
    fil_inputList$dir <- selected_dir
  }

  fil_inputList
}

saveSettings <- function(input, filename = "settings.csv", info_state = NULL,
                         selected_dir = NULL) {
  settings <- settingsDataFrame(input, selected_dir = selected_dir)

  tryCatch({
    utils::write.csv(settings, file = filename, row.names = FALSE)
    logInfo("settings written to ", filename)
  }, error = function(e) {
    logWarn("could not save the settings: ", conditionMessage(e))
    warning("Failed to save settings: ", conditionMessage(e))
  })

  invisible(filename)
}
