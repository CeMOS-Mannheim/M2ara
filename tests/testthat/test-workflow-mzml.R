library(shinytest2)
library(testthat)

test_that("mzML workflow: load spectra, process, export a complete archive", {
  # ------------------------------------------------------------------
  # 1. Obtain test data (figshare download, cached in mzML/)
  # ------------------------------------------------------------------
  skip_if_not(obtain_mzml_data(),
              "Could not obtain mzML test data (figshare WAF may block download).")
  withr::defer(clean_mzml_data())

  test_data_dir <- normalizePath("mzML", winslash = "/", mustWork = TRUE)

  # ------------------------------------------------------------------
  # 2. Prepare a temporary app directory with a settings.csv that points
  #    to the test data. M2ara reads and writes settings.csv in the
  #    working directory, so a dedicated directory keeps the test isolated.
  # ------------------------------------------------------------------
  app_dir <- file.path(tempdir(), "m2ara-mzml-workflow")
  unlink(app_dir, recursive = TRUE)
  dir.create(app_dir, recursive = TRUE, showWarnings = FALSE)

  writeLines("M2ara::runApp()", file.path(app_dir, "app.R"))

  mzml_settings <- read.csv("settings_mzML_data.csv",
                            stringsAsFactors = FALSE)
  # nur die Features mit hoher Varianz: der Test prueft den Weg durch die App,
  # nicht wie viele Kurven sich fitten lassen - mit allen 250 Peaks dauert der
  # Lauf auf einem geteilten Runner eine Viertelstunde
  mzml_settings$VarFilterMethod <- "mean"
  mzml_settings$dir <- test_data_dir

  write.csv(mzml_settings, file.path(app_dir, "settings.csv"), row.names = FALSE)

  # ------------------------------------------------------------------
  # 3. Launch the Shiny app
  # ------------------------------------------------------------------
  app <- AppDriver$new(
    app_dir = app_dir,
    name   = "mzml-workflow",
    height = 1200,
    width  = 1600,
    load_timeout = 30000
  )
  withr::defer(app$stop())

  # ------------------------------------------------------------------
  # 4. Verify directory was pre-set from settings.csv
  # ------------------------------------------------------------------
  expect_equal(app$get_value(export = "infoState"), "dir_set")

  # ------------------------------------------------------------------
  # 5./6. One button: "Process spectra" loads the spectra (if necessary) and
  #      processes them
  # ------------------------------------------------------------------
  app$click("process", wait_ = FALSE)

  # the testdata is small enough that a shared runner finishes in seconds;
  # the wait is a safety net, not a benchmark
  expect_true(wait_for_info_state(app, "processed", timeout = 600))
  if (!identical(app$get_value(export = "infoState"), "processed")) {
    print(utils::tail(app$get_logs(), 20))
  }

  # ------------------------------------------------------------------
  # 7. Export the results (one ZIP with all tables)
  # ------------------------------------------------------------------
  # the job is finished, so the app is idle again
  app$wait_for_idle(timeout = 60000)

  # a failing download hides the reason in the server process: show its log
  zip_path <- tryCatch(app$get_download("exportRun"), error = function(cond) {
    print(utils::tail(app$get_logs(), 60))
    stop(cond)
  })
  expect_true(file.exists(zip_path),
              info = "Downloaded archive should exist on disk")

  entries <- utils::unzip(zip_path, list = TRUE)$Name
  expect_true(all(c("peak_table.csv", "fitting_parameters.csv",
                    "intensity_matrix.csv", "run_info.json") %in% entries))

  unpacked <- file.path(tempdir(), "mzml_export")
  unlink(unpacked, recursive = TRUE)
  dir.create(unpacked, recursive = TRUE)
  withr::defer(unlink(unpacked, recursive = TRUE))
  utils::unzip(zip_path, exdir = unpacked)

  csv_content <- read.csv(file.path(unpacked, "peak_table.csv"))
  expect_gt(nrow(csv_content), 0)

  # the reference point of the dataset: the E3S signal at 349.11 is the feature
  # the publication reports, its pIC50 should be 6.1 (README)
  target <- csv_content[which.min(abs(csv_content$mz - 349.11)), ]
  expect_lt(abs(target$mz - 349.11), 0.1)
  expect_gt(target$CRS, 0)
  expect_gt(target$R2, 0.9)
  expect_lt(abs(target$pEC50 - 6.1), 0.3)
})
