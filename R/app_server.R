# Server ####
appServer <- function(input, output, session, defaults = NULL) {
  # one log file per process; the app may be open in more than one tab
  logStart()
  session_id <- substr(session$token, 1L, 8L)
  logInfo("browser session ", session_id, " opened")
  session$onSessionEnded(function() {
    logInfo("browser session ", session_id, " closed")
  })

  ## variables ####
  observe_helpers(withMathJax = TRUE,
                  help_dir = system.file("helpfiles", package = "M2ara"))

  ## main ####
  appData <- emptyAppDataObject()
  # settings and features of a share link (if the app was opened with one)
  url_state <- appDefaultsFromUrl(defaults, shiny::isolate(session$clientData$url_search))
  appData$pending_selection <- url_state$features
  if (isTRUE(url_state$active)) {
    # the merged defaults also provide the folder of the link
    defaults <- url_state$defaults
    showNotification("Settings restored from the link.", duration = 8, type = "message")
  }

  # the run itself and the cache key
  loading <- reactiveVal(FALSE)
  process_cache_key <- reactiveVal(NULL)

  appData <- selectDir(appData, input, output, defaults = defaults, session = session)

  observeEvent(input$preproc_settings, {
    appData <- setPreprocessSettings(input, appData)
  })

  ### assign concentrations by hand #####
  output$hasFolder <- reactive({ !is.null(appData$selected_dir) && nzchar(appData$selected_dir) })
  outputOptions(output, "hasFolder", suspendWhenHidden = FALSE)

  conc_data <- reactiveVal(NULL)

  observeEvent(input$setConcentrations, {
    req(appData$selected_dir)
    table <- concentrationTable(appData$selected_dir,
                                detectDataFormat(appData$selected_dir),
                                mapping = appData$mapping,
                                excluded = appData$excluded_files)
    if (nrow(table) == 0L) {
      showNotification("No spectra in this folder.", type = "error", duration = 10)
      return()
    }
    conc_data(table)
    showModal(concentrationDialog(table))
  })

  observeEvent(input$applyConcentrations, {
    table <- concentrationDialogTable(conc_data(), input)
    problem <- concentrationTableProblem(table)
    if (!is.null(problem)) {
      showNotification(problem, type = "error", duration = 15)
      return()
    }

    sheet <- includedSheet(table)
    appData$mapping <- list(kind = "sheet", sheet = sheet)
    appData$mapping_source <- "sample sheet"
    appData$excluded_files <- excludedFiles(table)

    if (isTRUE(input$concWriteSheet)) {
      path <- file.path(appData$selected_dir, "samples.csv")
      ok <- tryCatch({
        utils::write.csv(sheet, path, row.names = FALSE)
        TRUE
      }, error = function(e) FALSE)
      if (!ok) {
        showNotification("Could not write samples.csv.", type = "error", duration = 10)
      }
    }

    removeModal()

    # the assignment is what the last load was missing, so the app is ready to
    # process again (the card must not keep saying "last load failed")
    state <- appData$info_state
    if (startsWith(state, "loadError") || identical(state, "errorMapping")) {
      setInfoState(appData, "dir_set")
    }

    # the concentrations are part of the loaded spectra, so they have to be read
    # again with the new assignment on the next run
    hadSpectra <- !is.null(appData$spec_all)
    appData$spec_all <- NULL
    appData$spec_idx <- NULL
    if (hadSpectra) {
      logInfo("concentrations changed; the spectra will be read again")
    }

    # the spectra have to be read again when they were already loaded
    if (isTRUE(hadSpectra)) {
      updateActionButton(inputId = "process", label = "Re-process")
    }

    showNotification(
      sprintf(paste("Concentrations for %d file(s) taken over%s - press Process",
                    "spectra to use them%s."),
              nrow(sheet),
              if (length(appData$excluded_files) > 0L)
                sprintf(", %d file(s) left out", length(appData$excluded_files)) else "",
              if (isTRUE(hadSpectra)) ", the spectra are read again" else ""),
      type = "message", duration = 8)
  })
  ### enable/disable buttons #####
  # a button that cannot do anything should not look clickable
  observe({
    # pressing Process is also how a failed load is retried, so a usable folder
    # is enough - the error states must not lock the button
    ready <- hasUsableDir(appData$selected_dir)
    busy <- isTRUE(loading())
    shinyjs::toggleState("process", condition = ready && !busy)
  })

  observe({
    hasData <- isTRUE(appData$show_plot)
    shinyjs::toggleState("doClust",
                         condition = hasData && is.null(clust_job()))
    shinyjs::toggleState("clust2peaksTable",
                         condition = hasData && !is.null(appData$clust))
  })
  ### dataset card in the sidebar #####
  output$datasetCard <- renderUI({
    datasetCardUi(appData, input,
                    running = isTRUE(loading()),
                    loading = isTRUE(loading()))
  })

  ### Text massage logic ####
  observeEvent(list(appData$info_state, appData$selected_dir, appData$load_problem), {
    output <- infoStateMassageHandler(info_state = appData$info_state,
                                       problem = appData$load_problem,
                                      output = output,
                                      selected_dir = appData$selected_dir)
  })

  ### load spectra ####
  handleButtonStatus(appData)

  ### download buttons (disabled until data is ready) ####
  shinyjs::disable("downloadPlot")
  shinyjs::disable("exportRun")
  
  

  observeEvent(appData$show_plot, {
    if (appData$show_plot) {
      shinyjs::enable("downloadPlot")
      shinyjs::enable("exportRun")
      
      
    } else {
      shinyjs::disable("downloadPlot")
      shinyjs::disable("exportRun")
      
      
    }
  })

  # settings that are applied while the spectra are read: changing them means
  # the spectra have to be read again on the next run
  observeEvent(list(input$fileFormat, input$checkEmpty), {
    if (!is.null(appData$spec_all)) {
      appData$spec_all <- NULL
      appData$spec_idx <- NULL
      setInfoState(appData, if (is.null(appData$selected_dir)) "initial" else "dir_set")
    }
  }, ignoreInit = TRUE)

  ### progress of the run ####
  # The bar is fed by a custom message (see app.js and the process observer):
  # messages go over the websocket immediately, while a rendered output is only
  # sent when the running observer returns - which is after the run.

  ### process spectra: loads the spectra if necessary and processes them ####
  observeEvent(input$process, {
    # the run blocks this process, so a second one cannot start anyway - but a
    # click while it runs must not queue up
    if (isTRUE(loading())) {
      showNotification("Processing is already running.", type = "warning", duration = 4)
      return()
    }

    # guard against missing/empty numeric inputs
    req(input$SNR, input$normMz, input$normTol, input$alignTol, input$binTol, input$halfWindowSize,
        cancelOutput = FALSE)


    if (appData$info_state %in% c("dir_set", "loaded", "processed")) {
      # settings as shown in the UI, used by the export (no shiny input
      # access in the download handler, that could block the server)
      appData$settings_snapshot <- settingsDataFrame(input)

      settings <- processingSettings(input)
      # what the shown result was computed with, before it is replaced by the
      # settings of this run - the refit decision needs both
      previous_signature <- appData$run_signature
      # remembered, so the sidebar can tell whether the shown result still
      # belongs to the settings in the form (the run time is only set when a run
      # actually produced a result)
      appData$run_signature <- list(settings = settings,
                                    preprocessing = appData$preprocessing,
                                    concUnits = input$concUnits,
                                    mapping = mappingHash(appData$mapping),
                                    excluded = sort(as.character(appData$excluded_files)))

      # a value the widgets accept can still break the pipeline
      problems <- validateProcessingSettings(settings)
      if (length(problems) > 0L) {
        showNotification(paste(problems, collapse = " "), type = "error",
                         duration = 20)
        return()
      }
      cache_key <- processCacheKey(appData$selected_dir, settings,
                                   appData$preprocessing,
                                   mapping = appData$mapping)
      process_cache_key(cache_key)

      # 1) unchanged data and settings: the cached result is used (unless a
      # forced run was requested)
      #
      # Reading the cache blocks the server, and everything the app renders is
      # only sent when that is over. Notifications are sent right away, so they
      # say what is going on in the meantime.
      forced <- isTRUE(appData$force_reprocess)
      showNotification("Reading the cached result ...", id = "m2araCache",
                       duration = NULL, type = "message", closeButton = FALSE)
      cached <- if (forced) NULL else processCacheGet(cache_key, appData$selected_dir)
      appData$force_reprocess <- FALSE
      removeNotification("m2araCache")
      if (!is.null(cached)) {
        # keep the sidecar of the entry up to date, so the sidebar can tell that
        # a cached result exists
        created <- file.mtime(processCachePath(appData$selected_dir))
        processCacheWriteMeta(cache_key, appData$selected_dir, created = created)
        appData$res <- cached$res
        appData$centroided <- cached$centroided
        # the effective concentration sheet belongs to the result
        appData$samples <- cached$samples
        appData$mapping_source <- cached$mapping_source
        logInfo("results loaded from the cache", stage = "cache")
        showNotification("Results loaded from the cache.", duration = 5, type = "message")
        appData <- storeResults(appData, res = cached$res, input,
                                stats = getStatistics(cached$res))
        # "Last run" is when the result was computed, not when it was loaded
        appData$run_time <- created
        session$sendCustomMessage("m2ara_reset_selection", list())
        applyPendingSelection()
        updateActionButton(inputId = "process", label = "Re-process")
        return()
      }

      # 2) the run happens in a background process, including reading the
      # spectra: that is the longest step, it reports progress per spectrum and
      # the app stays responsive while it runs
      showM2araSpinner()

      # only the engine, the model and the variance filter changed? Everything
      # before them is in the result, so the curves can be fitted again without
      # reading the spectra - a second instead of a minute.
      #
      # The comparison is against the signature of the result that is shown, not
      # against the one just stored for this run, and it covers the preprocessing
      # as well: a change there is baked into the averaged matrix and needs the
      # spectra again.
      refit <- !forced && !is.null(appData$res) && !is.null(previous_signature) &&
        refitOnly(previous_signature$settings, settings) &&
        identical(previous_signature$preprocessing, appData$preprocessing) &&
        identical(previous_signature$concUnits, input$concUnits) &&
        identical(previous_signature$mapping, mappingHash(appData$mapping)) &&
        identical(previous_signature$excluded,
                  sort(as.character(appData$excluded_files)))

      if (refit) {
        showNotification("Fitting the curves again with the new settings ...",
                         duration = 5, type = "message")
      } else {
        showNotification("Processing started. Please wait.",
                         duration = 5,
                         type = "message")
      }

      # every line of this run carries its id and its stage
      logSetRun(newRunId())
      logSetStage(if (refit) "fit" else "queued")
      logInfo(if (refit) "refit only, the spectra stay as they are"
              else "start processing",
              ": ", logPath(appData$selected_dir))

      # the run happens in this process. The bar is fed by a custom message: it
      # goes over the websocket immediately, while a rendered output would only be
      # sent when this observer returns - after the run.
      showM2araSpinner()
      loading(TRUE)
      run_percent <- 0

      tryCatch(
        {
          report <- function(stage, done = NA, total = NA) {
            p <- runProgress(stage, done, total, previous = run_percent)
            run_percent <<- p$percent
            session$sendCustomMessage("m2ara_progress",
                                      list(percent = p$percent, label = p$label))
            invisible(NULL)
          }

          out <- if (refit) {
            report("fit")
            list(ok = TRUE, res = refitAssay(appData$res, settings), summary = NULL)
          } else {
            loadAndProcess(
              input = input,
              folder = appData$selected_dir,
              mapping = appData$mapping,
              settings = settings,
              progress = report
            )
          }
        },
        error = function(e) {
          # a failing run is reported in the app; the log is what explains it.
          # No call stack here: the frames of the pipeline are already unwound
          # when the handler runs, so it would only show shiny internals.
          logEvent("ERROR", "the run failed: ", conditionMessage(e))
          # what it ran with, so the file alone is enough to reproduce it
          logDump("settings", settings, level = "INFO")
          logDump("preprocessing", appData$preprocessing, level = "INFO")
          out <<- list(ok = FALSE, error = "fitErrorOther",
                       problem = conditionMessage(e))
        },
        finally = {
          session$sendCustomMessage("m2ara_progress", list(done = TRUE))
          hideM2araSpinner()
          loading(FALSE)
          # the run is over: what follows (export, PCA, clustering) is a
          # different action and must not carry its id
          logSetRun(NULL)
          logSetStage(NULL)
        }
      )

      if (!isTRUE(out$ok)) {
        reason <- if (is.null(out$error) || length(out$error) == 0L) {
          "fitErrorOther"
        } else {
          as.character(out$error)[[1L]]
        }
        setInfoState(appData, switch(reason,
                                     loadErrorNum = "loadErrorNum",
                                     loadErrorFormat = "loadErrorFormat",
                                     loadErrorUniqueMz = "loadErrorUniqueMz",
                                     loadErrorMapping = "loadErrorMapping",
                                     recal = "fitErrorRecal",
                                     norm = "fitErrorNorm",
                                     "fitErrorOther"))
        if (!is.null(out$problem) && nzchar(out$problem)) {
          appData$load_problem <- out$problem
          showNotification(out$problem, type = "error", duration = 20)
        }
        return()
      }

      # what the spectra said
      if (!is.null(out$summary)) {
        appData$n_spectra <- out$summary$spectra
        appData$mz_range <- out$summary$mzRange
        appData$centroided <- isTRUE(out$summary$centroided)
        appData$skipped <- out$summary$skipped
      }

      # a concentration range that far below an assay is almost always a folder
      # naming that is already in molar units: say it instead of showing hundreds
      # of flat lines
      if (!is.null(out$summary$concWarning) && !is.na(out$summary$concWarning) &&
          nzchar(out$summary$concWarning)) {
        showNotification(out$summary$concWarning, type = "warning", duration = 20)
        logWarn("concentration range: ", out$summary$concWarning)
      }

      # the normalization m/z has to be inside the measured range
      mzRange <- appData$mz_range
      normMz <- tryCatch(settings$normMz, error = function(e) NULL)
      if (!is.null(normMz) && !is.null(mzRange) &&
          (normMz < mzRange[1L] || normMz > mzRange[2L])) {
        showNotification(
          sprintf(paste("The normalization m/z (%.2f) is outside the measured range",
                        "(%.1f - %.1f Da). The run continues, but check the setting."),
                  normMz, mzRange[1L], mzRange[2L]),
          type = "warning", duration = 15)
      }

      tryCatch(
        {
          processCachePut(process_cache_key(),
                          value = list(res = out$res,
                                       centroided = isTRUE(appData$centroided)),
                          dir = appData$selected_dir)
          cache_refresh(cache_refresh() + 1L)
          appData <- storeResults(appData, res = out$res, input,
                                  stats = getStatistics(out$res))
        },
        finally = {
          hideM2araSpinner()
          loading(FALSE)
        }
      )
      session$sendCustomMessage("m2ara_reset_selection", list())
      applyPendingSelection()
      updateActionButton(inputId = "process", label = "Re-process")
      logInfo(if (refit) "refit done" else "processing done", stage = "done")
      showNotification("Processing finished.", type = "message", duration = 3)
    }
  })

  ### Peak table ####

  # where the settings live and when they were saved last
  settings_saved <- reactiveVal(NULL)
  output$settingsInfo <- renderText({
    path <- file.path(getwd(), "settings.csv")
    saved <- settings_saved()
    if (is.null(saved) || !file.exists(path)) {
      return("settings.csv (saved when you press the button)")
    }
    sprintf("settings.csv - saved %s", format(saved, "%Y-%m-%d %H:%M"))
  })
  # what is in the result cache
  cache_refresh <- reactiveVal(0L)
  output$cacheInfo <- renderText({
    cache_refresh()
    processCacheSummary()
  })

  # read the files again and ignore the cache, e.g. after an update of M2ara
  observeEvent(input$forceProcess, {
    if (is.null(appData$selected_dir) || length(appData$selected_dir) == 0L) {
      showNotification("Select a folder first.", type = "warning", duration = 5)
      return()
    }

    appData$spec_all <- NULL
    appData$spec_idx <- NULL
    appData$force_reprocess <- TRUE
    # the loader only reads when the state says that nothing is loaded; without
    # this the run would start with no spectra at all
    setInfoState(appData, "dir_set")

    showNotification("Cache bypassed - the spectra are read and processed again.",
                     type = "message", duration = 6)
    shinyjs::click("process")
  })

  observeEvent(input$clearCache, {
    removed <- clearProcessCache()
    cache_refresh(cache_refresh() + 1L)
    showNotification(
      sprintf("Removed %d cached result(s) (%.1f MB).",
              removed, processCacheSize() / 1024^2),
      type = "message", duration = 5
    )
  })
  # the search and the column filters of the peak table. They belong to the app,
  # not to the table widget: only that way does the text survive when the table is
  # rendered again (after another model was fitted for a feature, for example).
  table_search <- shiny::debounce(reactive({
    value <- input$mzTableSearch
    if (is.null(value)) "" else value
  }), 250)

  # the columns that can be filtered: the ones in the table that is shown now. A
  # column that comes later (the cluster label) gets its field with it.
  filterColumns <- reactive({
    resultFilterColumns(appData$stats)
  })

  # what was typed into the fields. It is kept here and not in the rendered UI, so
  # the row can be built again when the columns change without losing the text.
  filterValues <- reactiveVal(list())

  output$mzTableFilters <- renderUI({
    columns <- filterColumns()
    # isolated: typing into a field must not render the row again (which would
    # take the focus out of the field)
    values <- isolate(filterValues())

    column(12, style = paste("display: flex; gap: 4px; align-items: flex-end;",
                             "padding: 0 0 4px 0;"),
           lapply(columns, function(column) {
             div(style = "flex: 1 1 0; min-width: 60px;",
                 tags$label(column, `for` = paste0("mzFilter_", column),
                            style = paste("margin: 0; font-weight: normal;",
                                          "font-size: 70%; color: #555;")),
                 # the filter applies when the field is done - Enter or leaving
                 # it - and not on every keystroke: "800-900" passes through
                 # "800" and "800-" on the way, and the table should not
                 # flicker through the states in between
                 tags$input(id = paste0("mzFilter_", column), type = "text",
                            class = "form-control",
                            style = "height: 28px; padding: 2px 6px;",
                            value = if (is.null(values[[column]])) "" else values[[column]],
                            placeholder = filterHint(column),
                            onchange = paste0("Shiny.setInputValue('",
                                              paste0("mzFilter_", column),
                                              "', this.value, {priority: 'event'});"),
                            onkeydown = paste0("if (event.key === 'Enter' || ",
                                               "event.keyCode === 13) {",
                                               " event.preventDefault();",
                                               " this.blur(); }")))
           })
    )
  })

  # keep what was typed
  observe({
    columns <- filterColumns()
    values <- isolate(filterValues())
    changed <- FALSE
    for (column in columns) {
      value <- input[[paste0("mzFilter_", column)]]
      if (is.null(value) || identical(values[[column]], value)) {
        next
      }
      values[[column]] <- value
      changed <- TRUE
    }
    if (changed) {
      filterValues(values)
    }
  })

  # one filter field per column, collected into a named list
  table_filters <- shiny::debounce(reactive({
    values <- filterValues()
    values[intersect(names(values), filterColumns())]
  }), 300)

  observeEvent(input$mzTableSearchClear, {
    updateTextInput(session, "mzTableSearch", value = "")
  })

  observeEvent(input$mzTableFilterClear, {
    for (column in filterColumns()) {
      updateTextInput(session, paste0("mzFilter_", column), value = "")
    }
    filterValues(list())
  })

  # the rows the table shows: the statistics, narrowed by the search and the
  # filters. Both are reactive, so the table is rendered again when either of them
  # changes - and the text stays where the user typed it.
  tableRows <- reactive({
    filterStats(appData$stats, table_search(), table_filters())
  })

  # reactable reports the order and the page it shows. The order is given to the
  # table when it is built again (after another model was fitted for one feature,
  # for example), the page after it exists: only that one row changes, everything
  # else the user was looking at stays.
  tableSorted <- reactive({
    input[[paste0("mzTable__reactable__sorted")]]
  })

  output$mzTable <- reactable::renderReactable({
    rows <- tableRows()
    # isolated: sorting must not render the table again, it only says where the
    # rows were when it was built
    sorted <- isolate(tableSorted())
    page <- isolate(input[[paste0("mzTable__reactable__page")]])
    pages <- max(1L, ceiling(nrow(rows) / 20))
    if (length(page) != 1L || !is.finite(page)) {
      page <- 1L
    }
    page <- min(page, pages)

    # the table is not sent yet: the page has to wait until it is, so it is set
    # after this flush and not before it
    if (page > 1L) {
      session$onFlushed(function() {
        reactable::updateReactable("mzTable", page = as.integer(page))
      }, once = TRUE)
    }

    resultTable(rows, plot_ready = appData$show_plot, sorted = sorted)
  })

  # the model of one feature was changed in the table: fit that feature again and
  # take its numbers into the table. Everything else in the result stays, so this
  # is a fit of one curve, not a run.
  observeEvent(input$mzTableModel, {
    change <- input$mzTableModel
    if (is.null(change) || is.null(change$mzIdx) || is.null(change$model)) {
      return()
    }
    if (is.null(appData$res)) {
      return()
    }

    # the model it already has? then there is nothing to fit. The browser also
    # filters that, but a redraw can report the same value again
    current <- tryCatch(MALDIcellassay::getFitModel(appData$res),
                        error = function(e) NULL)
    if (!is.null(current)) {
      now <- current$model[current$mzIdx == as.integer(change$mzIdx)]
      if (length(now) == 1L && !is.na(now) && identical(as.character(now),
                                                       as.character(change$model))) {
        return()
      }
    }

    engine <- tryCatch(MALDIcellassay::getFitEngine(appData$res),
                       error = function(e) NULL)
    if (!identical(engine, "drc")) {
      showNotification("The model can only be changed for the drc engine.",
                       type = "warning", duration = 6)
      return()
    }

    # the m/z of the feature, so a failing fit can be found again from the log
    featureMz <- tryCatch(getMzFromMzIdx(appData$res, as.integer(change$mzIdx)),
                          error = function(cond) NULL)

    res <- tryCatch(
      MALDIcellassay::setFeatureModel(appData$res, as.integer(change$mzIdx),
                                      change$model),
      error = function(cond) {
        # the user sees that the model failed, the line says what the fit said
        logError("could not fit the feature: ", conditionMessage(cond),
                 mz = featureMz)
        showNotification(paste("Could not fit this feature:",
                               conditionMessage(cond)),
                         type = "error", duration = 10)
        NULL
      }
    )
    if (is.null(res)) {
      return()
    }

    appData$res <- res

    # only the row of this feature is new: the intensities did not change, so
    # SSMD, V' and Z' stay - the curve related numbers and the score that uses the
    # fold change are taken over. One feature costs milliseconds.
    one <- tryCatch(MALDIcellassay::getFeatureStatistics(res, as.integer(change$mzIdx)),
                    error = function(cond) NULL)
    stats <- appData$stats
    i <- if (is.null(one)) integer(0) else which(stats$mzIdx == one$mzIdx)
    if (length(i) == 1L) {
      stats$fit[i] <- one$model
      stats$pEC50[i] <- round(one$pEC50, 2)
      stats$pEC50_low[i] <- round(one$pEC50_low, 2)
      stats$pEC50_high[i] <- round(one$pEC50_high, 2)
      stats$R2[i] <- round(one$R2, 2)
      stats$systematic_error[i] <- one$systematic_error
      stats$log2FC[i] <- round(one$log2FC, 2)
      # V' is the residual spread of the fit, so it changes with the model as well
      vPrime <- tryCatch(
        MALDIcellassay::calculateVPrime(res, idx = as.integer(change$mzIdx)),
        error = function(cond) NA_real_
      )
      if (length(vPrime) == 1L && is.finite(vPrime)) {
        stats$FV[i] <- round(vPrime, 2)
      }
      score <- CalculateCurveResponseScore(z = stats$FZ[i], v = stats$FV[i],
                                           log2FC = stats$log2FC[i])
      stats$CRS[i] <- max(0, score)
      # the AIC of every family that was fitted for this feature: switching may
      # have changed which one is shown
      aic <- tryCatch(MALDIcellassay::getCandidateAic(res, idx = i),
                      error = function(cond) NULL)
      if (!is.null(aic) && nrow(aic) == 1L) {
        for (column in c("AIC_4PL", "AIC_5PL", "AIC_BC")) {
          if (column %in% names(stats) && column %in% names(aic)) {
            stats[[column]][i] <- aic[[column]][1L]
          }
        }
      }
      appData$stats_original <- stats
      # the table renders itself again from the new statistics; the search field
      # keeps its text because it is an input of the app
      appData$stats <- stats
    } else {
      # the table does not know the feature (should not happen): rebuild it
      stats <- getStatistics(res) %>%
        dplyr::rename("FZ" = `Z'`, "FV" = `V'`, "FS" = SSMD)
      appData$stats_original <- stats
      appData$stats <- stats
    }

    showNotification(
      sprintf("Feature %s is now fitted with %s.",
              format(stats$mz[i], nsmall = 3), change$model),
      type = "message", duration = 4
    )
  })

  ### curve and peak plots ####
  # at most 4 features can be compared
  selected_features <- reactive({
    sel <- input$mzTable_selected
    sel <- sel[!is.na(sel)]
    utils::head(sel, 4)
  })
  # a share link may carry the compared features; apply them once results
  # are available
  applyPendingSelection <- function() {
    pending <- appData$pending_selection
    if (length(pending) == 0L) {
      return(invisible(NULL))
    }
    appData$pending_selection <- integer(0)
    keep <- pending[pending >= 1L & pending <= nrow(appData$stats)]
    if (length(keep) > 0L) {
      session$sendCustomMessage("m2ara_set_selection",
                                as.list(utils::head(keep, 4)))
    }
    invisible(NULL)
  }


  # share link: current settings, folder and compared features in the URL
  observeEvent(input$copyLink, {
    state <- appStateFromInput(input,
                                dir = appData$selected_dir,
                                features = selected_features())
    url <- appShareUrl(session, state)
    shiny::updateQueryString(paste0("?state=",
                                    utils::URLencode(encodeAppState(state), reserved = TRUE)),
                             mode = "replace", session = session)
    local_host <- shiny::isolate(session$clientData$url_hostname) %in%
      c("127.0.0.1", "localhost", "::1")
    session$sendCustomMessage("m2ara_show_link", list(url = url, local = local_host))
    showNotification("Share link ready - use the box in the lower right corner.", type = "message", duration = 6)
  })

  observeEvent(input$clearSelection, {
    session$sendCustomMessage("m2ara_reset_selection", list())
  })

  output$curve <- renderPlotly({

    if (appData$show_plot) {
      sel <- selected_features()

      if (length(sel) == 0L) {
        return(dummyPlot("Select a feature\nin the table"))
      }

      if (length(sel) > 1L) {
        p <- plotCurvesOverlay(appData$res, sel,
                               errorbars = input$errorbars,
                               normalize = isTRUE(input$normalizeCompare))
        return(addCurveBand(ggplotly(p), p))
      }

      # one feature uses the same overlay, so "normalize curves" works here too;
      # a single curve stays black like in the original curve plot
      p <- plotCurvesOverlay(appData$res, sel,
                             errorbars = input$errorbars,
                             normalize = isTRUE(input$normalizeCompare),
                             colour = "black")
      band <- attr(p, "m2araBand")
      p_curve <- p +
        labs(title = paste0("m/z = ",
                            round(
                              getMzFromMzIdx(appData$res,
                                             selected_features()[1]),
                              2)))
      attr(p_curve, "m2araBand") <- band

      addCurveBand(ggplotly(p_curve), p_curve)
    } else {
      dummyPlot()
    }
  })

  # the peak panel grows with the number of compared features: two features are
  # one row, three and four are a 2 x 2 grid
  output$peakUi <- renderUI({
    sel <- selected_features()
    if (length(sel) > 1L) {
      rows <- ceiling(length(sel) / 2)
      height <- if (rows == 1L) "340px" else paste0(300 * rows, "px")
      plotOutput("peakGrid", height = height)
    } else {
      plotly::plotlyOutput("peak", height = "auto")
    }
  })

  output$peakGrid <- renderPlot({
    sel <- selected_features()
    if (!appData$show_plot || length(sel) < 2L) {
      return(NULL)
    }
    peakGrid(appData$res, sel,
             tol = input$zoom,
             centroided = isTRUE(appData$centroided),
             showPeaks = isTRUE(input$showPeaks))
  },
  # a minimum device size avoids the transient "figure margins too large"
  # error while the panel is still being laid out
  width = function() {
    w <- session$clientData[["output_peakGrid_width"]]
    if (is.null(w) || !is.finite(w)) 640 else max(480, w)
  },
  height = function() {
    rows <- ceiling(max(1, length(selected_features())) / 2)
    if (rows == 1L) 340 else 300 * rows
  })

  output$peak <- renderPlotly({
    if (appData$show_plot) {
      if (length(selected_features()) == 0L) {
        return(dummyPlot("Select a feature\nin the table"))
      }

      p_peak <- plotPeak(appData$res,
                         mzIdx = selected_features()[1],
                         tol = input$zoom,
                         centroided = isTRUE(appData$centroided),
                         showPeaks = isTRUE(input$showPeaks)) +
        labs(title = NULL)
      ggplotly(p_peak)
    } else {
      dummyPlot()
    }
  })

  ### score plot ####
  output$scorePlot <- renderPlotly({
    if (appData$show_plot) {
      scorePlot(appData$stats, metric = input$metric)
    } else {
      dummyPlot()
    }
  })

  ### QC tab ####
  # re-calibration check
  output$checkRecal <- renderPlotly({
    if (appData$show_plot) {
      p <- checkRecalibration(appData$res,
                              idx = seq_along(getAvgSpectra(appData$res)),
                              centroided = isTRUE(appData$centroided))
      ggplotly(p)
    } else {
      dummyPlot()
    }
  })

  # spots come from Bruker flex folders and from the mzML spectrum ids
  spotsAvailable <- reactive({
    if (is.null(appData$res)) {
      return(FALSE)
    }
    spots <- getSpots(appData$res)
    length(spots) > 0L && any(!is.na(spots) & nzchar(spots))
  })

  output$platemap <- renderPlot({
    if (isTRUE(appData$show_plot) && isTRUE(spotsAvailable())) {
      shinyjs::show(id = "plateStat")
      shinyjs::toggle(id = "plateScale",
                      condition = input$plateStat %in% plateLogMetrics())
      plateMapPlot(appData,
                   stat = input$plateStat,
                   PCs = c(input$pcaX, input$pcaY),
                   log10 = input$plateScale,
                   mz_idx = selected_features()[1])
    } else {
      shinyjs::hide(id = "plateStat")
      shinyjs::hide(id = "plateScale")
    }
  })

  # summary
  observeEvent(input$process, {
    output$summaryText <- renderUI({
      if (appData$info_state == "processed") {
        generateSummaryText(appData$res,
                            smooth = appData$preprocessing$smooth,
                            rmBl = appData$preprocessing$rmBl,
                            sqrtTrans = appData$preprocessing$sqrtTrans,
                            monoFil = appData$preprocessing$monoisotopicFilter,
                            concUnit = input$concUnits)
      }
    })
  })

  ### PCA tab ####
  # default plot for PCA
  # the two axes must show different components
  pcaComponents <- reactive({
    if (is.null(appData$pca)) {
      return(paste0("PC", 1:5))
    }
    nonEmptyComponents(appData$pca)
  })

  observeEvent(input$pcaX, {
    keep <- pcaComponents()
    if (!is.null(input$pcaY) && identical(input$pcaY, input$pcaX) && length(keep) > 1L) {
      updateSelectInput(session, "pcaY", selected = setdiff(keep, input$pcaX)[1])
    }
  }, ignoreInit = TRUE)

  observeEvent(input$pcaY, {
    keep <- pcaComponents()
    if (!is.null(input$pcaX) && identical(input$pcaX, input$pcaY) && length(keep) > 1L) {
      updateSelectInput(session, "pcaX", selected = setdiff(keep, input$pcaY)[1])
    }
  }, ignoreInit = TRUE)

  output$pca <- renderPlotly({
    dummyPlot()
  })

  # the preprocessing may already apply a sqrt transform; a log transform on
  # top of it would be a double transform, so it is only offered without it
  pcaTransformChoices <- reactive({
    if (isTRUE(handlePreprocSettings(input$preproc_settings, "sqrtTrans"))) {
      return(c("as processed (sqrt)" = "as_processed"))
    }
    c("as processed" = "as_processed", "log10(x + 1)" = "log10")
  })

  observeEvent(input$doPca, {
    if (is.null(appData$res)) {
      return()
    }

    choices <- pcaTransformChoices()
    updateSelectInput(session, "pcaTransform",
                      choices = choices,
                      selected = if (input$pcaTransform %in% unname(choices)) input$pcaTransform else choices[[1]])

    withProgress(message = "Performing sparse PCA", value = 0.5, {
      pca <- tryCatch(
        generatePCA(appData$res,
                    num_PC = 5,
                    alpha = 10^input$pcaAlpha,
                    beta = 10^input$pcaBeta,
                    transform = if (length(choices) == 1L) "as_processed" else input$pcaTransform,
                    verbose = FALSE),
        error = function(e) e
      )
    })

    if (inherits(pca, "error")) {
      logError("PCA failed: ", conditionMessage(pca))
      showNotification(paste("PCA failed:", conditionMessage(pca)),
                       type = "error", duration = 10)
      return()
    }

    appData$pca <- pca

    if (pca$dropped > 0L) {
      showNotification(sprintf("%d constant feature(s) were dropped for the PCA.",
                               pca$dropped), type = "message", duration = 6)
    }
    if (pca$naReplaced > 0L) {
      showNotification(sprintf("%d missing intensity value(s) were treated as 0.",
                               pca$naReplaced), type = "message", duration = 6)
    }
    if (any(pca$active == 0L)) {
      empty <- names(pca$active)[pca$active == 0L]
      showNotification(
        paste0("Component(s) ", paste(empty, collapse = ", "),
               " have no active feature - the L1 penalty is too high."),
        type = "warning", duration = 10)
    }

    # the axes have to differ; a run with only one component must not leave the
    # y axis on PC1 forever
    keep <- nonEmptyComponents(pca)
    sel_x <- if (input$pcaX %in% keep) input$pcaX else keep[1]
    others <- setdiff(keep, sel_x)

    if (length(others) == 0L) {
      sel_y <- sel_x
      showNotification("Only one component contains features - reduce the L1 penalty to get more.",
                       type = "warning", duration = 8)
    } else {
      sel_y <- if (input$pcaY %in% others) input$pcaY else others[1]
    }

    updateSelectInput(session, "pcaX", choices = keep, selected = sel_x)
    updateSelectInput(session, "pcaY", choices = keep, selected = sel_y)
  })

  output$pcaSparsity <- renderText({
    pca <- appData$pca
    if (is.null(pca)) {
      return("")
    }

    total <- length(pca$mzIdx)
    counts <- paste(names(pca$active),
                    paste0(pca$active, "/", total),
                    sep = " ", collapse = " \u00b7 ")

    # the numbers belong to the last run, the sliders may already differ
    changed <- !isTRUE(all.equal(pca$alpha, 10^input$pcaAlpha))
    hint <- if (changed) {
      "  - settings changed, press 'Perform PCA' again"
    } else {
      ""
    }

    paste0("last run: ", counts,
           "  (L1 = ", signif(pca$alpha, 2),
           ", ", pca$transform,
           "; active = |loading| \u2265 1 % of the component max)", hint)
  })

  observeEvent(input$doPca, {
    output$pca <- renderPlotly({
      if (!is.null(appData$pca)) {
        pcaPlot(pca = appData$pca,
                conc = factor(getConc(appData$res)),
                x = input$pcaX,
                y = input$pcaY,
                ellipseLevel = as.numeric(input$pcaEllipse),
                spots = getSpots(appData$res))
      } else {
        dummyPlot()
      }
    })
  })

  output$pcaLoading1 <- renderPlotly({
    if (appData$show_plot & !is.null(appData$pca)) {
      p <- loadingsPlot(appData$pca,
                        pc = input$pcaX,
                        simple = input$simpleLoadings)

      return(p)
    } else {
      dummyPlot()
    }
  })

  output$pcaLoading2 <- renderPlotly({
    if (appData$show_plot & !is.null(appData$pca)) {
      p <- loadingsPlot(appData$pca,
                        pc = input$pcaY,
                        simple = input$simpleLoadings)

      return(p)

    } else {
      dummyPlot()
    }
  })

  observeEvent(input$pca2peaksTable, {
    if (appData$show_plot & !is.null(appData$pca)) {
      loadings <- extractLoadings(appData$pca,
                                  appData$res,
                                  input$pcaX,
                                  input$pcaY)

      appData$stats <- appData$stats_original %>%
        left_join(loadings, by = join_by(mzIdx))
    }
  })

  ### clustering tab #####
  clust_job <- reactiveVal(NULL)
  clust_status <- reactiveVal(NULL)
  clust_cancelled <- reactiveVal(FALSE)

  output$clustRunning <- reactive({ !is.null(clust_job()) })
  outputOptions(output, "clustRunning", suspendWhenHidden = FALSE)

  output$clustStatus <- renderUI({
    status <- clust_status()
    if (is.null(status)) {
      return(NULL)
    }
    tags$div(
      style = "font-size: 85%; margin-bottom: 4px;",
      status
    )
  })

  observeEvent(input$doClust, {
    req(isTRUE(appData$show_plot))
    if (!is.null(clust_job())) {
      showNotification("Clustering is already running.", type = "warning")
      return()
    }

    # sampling the fitted curves is fast, the clustering runs in the background
    curves <- curveClusterData(appData$res)
    if (is.null(curves)) {
      showNotification(
        paste("No curves with a shape - cannot run clustering.",
              "At least 10 curves that rise above their noise are needed."),
        type = "error", duration = 15)
      return()
    }

    features <- attr(curves, "features")
    if (features < 10L) {
      showNotification(
        sprintf(paste("Only %d curves rise above their noise - the clustering",
                      "needs at least 10."), features),
        type = "error", duration = 15)
      return()
    }

    if (features > maxClusterFeatures) {
      showNotification(
        sprintf(paste("This would cluster %d features, the limit is %d.",
                      "Reduce the number of features with the Var. filter first."),
                features, maxClusterFeatures),
        type = "error", duration = 20)
      return()
    }

    # flat curves are not part of the clustering (they cannot be normalised), but
    # they are shown as a group of their own in the table
    appData$clust_flat <- attr(curves, "flat")
    if (length(appData$clust_flat) > 0L) {
      showNotification(
        sprintf(paste("%d curves do not rise above their noise: they are not",
                      "clustered and appear as cluster 0 in the table."),
                length(appData$clust_flat)),
        type = "message", duration = 10)
    }

    clust_cancelled(FALSE)
    appData$clust <- NULL
    appData$clust_distance <- input$clustDistance
    appData$clust_centroid <- input$centroid_method
    clust_status(clusterStageLabel("queued"))
    clust_job(clusterCurvesAsync(curves, nClusters = 10,
                                 centroidMethod = input$centroid_method,
                                 distance = input$clustDistance))
    showNotification("Clustering started. You can cancel it below.",
                     type = "message", duration = 5)
  })

  # poll the background job
  observe({
    job <- clust_job()
    if (is.null(job)) {
      return()
    }

    invalidateLater(500)

    if (!clusterJobDone(job)) {
      clust_status(clusterStageLabel(clusterJobProgress(job)))
      return()
    }

    models <- clusterJobResult(job)
    cancelled <- isTRUE(clust_cancelled())
    log <- clusterJobLog(job)
    clusterJobCleanup(job)
    clust_job(NULL)
    clust_status(NULL)

    if (cancelled) {
      showNotification("Clustering cancelled.", type = "message", duration = 5)
      return()
    }

    if (is.null(models)) {
      showNotification(
        paste0("Clustering failed. ", if (nzchar(log)) log else "See the console."),
        type = "error", duration = 15)
      return()
    }

    appData$clust <- models
    showNotification("Clustering finished.", type = "message", duration = 5)
  })


  observeEvent(input$cancelClust, {
    job <- clust_job()
    if (!is.null(job)) {
      clust_cancelled(TRUE)
      clusterJobCancel(job)
      clust_status("Cancelling clustering ...")
    }
  })

  output$clustPlot <- renderPlotly({
    if (appData$show_plot & !is.null(appData$clust)) {
      plotClusters(appData$clust, k = input$num_cluster)
    }
  })

  output$clustCurvesPlot <- renderPlotly({
    if (appData$show_plot & !is.null(appData$clust)) {
      plotTraj(appData$clust, k = input$num_cluster)
    }
  })

  # the shown result belongs to the settings it was computed with
  output$clustOutdated <- renderText({
    if (is.null(appData$clust)) {
      return("")
    }

    changed <- c(if (!identical(appData$clust_distance, input$clustDistance))
                   sprintf("distance (%s -> %s)", appData$clust_distance, input$clustDistance),
                 if (!identical(appData$clust_centroid, input$centroid_method))
                   sprintf("centroid (%s -> %s)", appData$clust_centroid, input$centroid_method))

    if (length(changed) == 0L) {
      return("")
    }

    sprintf("The plots were computed with a different %s. Press \"Perform clustering\" to apply the new setting.",
            paste(changed, collapse = " and "))
  })
  output$clustSuggestion <- renderText({
    if (is.null(appData$clust)) {
      return("")
    }
    suggestClustersText(appData$clust)
  })

  output$optNumClust <- renderPlotly({
    if (appData$show_plot & !is.null(appData$clust)) {
      plotClusterMetrics(appData$clust)
    }
  })

  observeEvent(input$clust2peaksTable, {
    if (appData$show_plot & !is.null(appData$clust)) {

      clusters <- extractLaClusters(appData$clust, k = input$num_cluster)
      # curves that do not rise above their noise were not clustered; they are the
      # group 0 of the result so that no feature disappears from the table
      flat <- tryCatch(appData$clust_flat, error = function(cond) NULL)
      if (is.null(flat)) {
        flat <- numeric(0)
      }
      clusters <- clustersWithFlat(clusters, flat)
      appData$stats <- appData$stats_original %>%
        left_join(clusters, by = join_by(mzIdx))
      logDebug("peak table updated with the clustering data")
    }
  })

  ### save settings ####
  observeEvent(input$saveSettings, {
    saveSettings(input, filename = "settings.csv", info_state = appData$info_state,
                 selected_dir = appData$selected_dir)
    settings_saved(Sys.time())
    showNotification("Settings saved to settings.csv.", type = "message", duration = 5)
  })

  ### log ####
  # the file the logger writes; the button hands it over as it is, so the user
  # can attach the session to a bug report
  output$logInfo <- renderText({
    path <- logFile()
    if (is.null(path)) {
      return("no log file")
    }
    dirname(path)
  })

  output$downloadLog <- downloadHandler(
    filename = function() {
      path <- logFile()
      if (is.null(path)) "m2ara.log" else basename(path)
    },
    content = function(file) {
      path <- logFile()
      if (is.null(path) || !file.exists(path)) {
        logError("no log file to download")
        stop("There is no log file for this session.", call. = FALSE)
      }
      if (!isTRUE(file.copy(path, file, overwrite = TRUE))) {
        logError("the log file could not be copied: ", path)
        stop("The log file could not be copied.", call. = FALSE)
      }
    }
  )

  ### download handler ####
  output$downloadPlot <- downloadHandlerPlots(res = appData$res,
                                              mzIdx = selected_features()[1],
                                              errorbars = input$errorbars,
                                              zoom = input$zoom,
                                              centroided = isTRUE(appData$centroided),
                                              showPeaks = isTRUE(input$showPeaks),
                                              plot_ready = appData$show_plot)

  # one archive with the tables, the settings, run information and an overview
  # figure of the top ranked features
  output$exportRun <- downloadHandler(
    # the browser needs a file name even when nothing can be exported: an empty
    # name makes Shiny fail with a message that says nothing about the reason
    filename = function() {
      stem <- tryCatch(basename(getDirectory(appData$res)),
                       error = function(cond) NULL)
      if (is.null(stem) || !nzchar(stem) || is.na(stem)) {
        stem <- "M2ara"
      }
      paste0(stem, "_M2ara_export.zip")
    },
    content = function(file) {
      # the archive needs a result, not a figure on the screen
      if (is.null(appData$res) || is.null(appData$stats)) {
        showNotification("Nothing to export - run the spectra first.",
                         type = "warning", duration = 8)
        stop("Nothing to export: there is no processed result yet.", call. = FALSE)
      }

      settings_file <- file.path(tempdir(), "m2ara_settings_export.csv")
      utils::write.csv(appData$settings_snapshot, settings_file, row.names = FALSE)

      exportRun(
        file = file,
        res = appData$res,
        stats = appData$stats,
        settings = settings_file,
        centroided = isTRUE(appData$centroided),
        samples = appData$samples,
        samples_source = appData$mapping_source
      )
    }
  )

  # concentration mapping by an external sample sheet


  exportTestValues(numSpec = if (!is.null(appData$spec_all)) length(appData$spec_all) else appData$n_spectra,
                   isSpectrumList = MALDIquant::isMassSpectrumList(appData$spec_all),
                   infoState =  appData$info_state,
                   showPlot = appData$show_plot,
                   pca =  appData$pca,
                   clust = appData$clust)

  # shut down when the browser is gone, but not on a page reload
  registerSession()
  session$onSessionEnded(function() {
    unregisterSession(function() shiny::stopApp())
  })

}

