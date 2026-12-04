# The logger writes what the app reports into a file per session, filters by
# level and keeps the lines readable on their own.

test_that("a line carries the time, the level and the context", {
  dir <- withr::local_tempdir()
  withr::local_options(list(m2ara.log_dir = dir, m2ara.log_level = "DEBUG"))
  logReset()

  path <- logStart()
  expect_true(file.exists(path))

  logSetRun("ab12cd")
  logSetStage("fit")
  logInfo("fitted the curve", mz = 349.11)
  logSetRun(NULL)
  logSetStage(NULL)
  logStop()

  lines <- readLines(path)
  expect_true(any(grepl(
    paste0("^\\d{4}-\\d{2}-\\d{2} \\d{2}:\\d{2}:\\d{2}\\.\\d{3} \\[INFO \\] ",
           "run=ab12cd stage=fit mz=349\\.11 fitted the curve$"),
    lines)))
  # the session says what it is: version, R, platform, file, directory
  expect_true(any(grepl("\\[INFO \\] M2ara .* started \\(R .*\\)$", lines)))
  expect_true(any(grepl("\\[INFO \\] log file: .*m2ara-.*\\.log", lines)))
  expect_true(any(grepl("session ended$", lines)))
})

test_that("the level decides what reaches the file", {
  dir <- withr::local_tempdir()
  withr::local_options(list(m2ara.log_dir = dir, m2ara.log_level = "INFO"))
  logReset()

  path <- logStart()
  logDebug("only at debug")
  logInfo("at info")
  logWarn("at warn")
  logStop()

  lines <- readLines(path)
  expect_false(any(grepl("only at debug", lines)))
  expect_true(any(grepl("\\[INFO \\] .*at info$", lines)))
  expect_true(any(grepl("\\[WARN \\] .*at warn$", lines)))
})

test_that("the level comes from the option or the environment", {
  withr::local_options(list(m2ara.log_level = NULL))

  withr::local_envvar(c(M2ARA_LOG_LEVEL = "debug"))
  expect_equal(logLevel(), "DEBUG")

  # a value that is not a level must not silence the app
  withr::local_envvar(c(M2ARA_LOG_LEVEL = "chatty"))
  expect_equal(logLevel(), "INFO")

  expect_error(logSetLevel("TRACE"), "unknown log level")
})

test_that("each session writes its own file", {
  dir <- withr::local_tempdir()
  withr::local_options(list(m2ara.log_dir = dir))
  logReset()

  first <- logStart()
  logStop()
  second <- logStart()
  logStop()

  expect_false(identical(first, second))
  expect_true(all(file.exists(c(first, second))))
  expect_match(basename(first), "^m2ara-\\d{8}-\\d{6}-p\\d+\\.log$")
})

test_that("only the last sessions are kept", {
  dir <- withr::local_tempdir()
  withr::local_options(list(m2ara.log_dir = dir, m2ara.log_keep = 10L))
  logReset()

  # twelve sessions of earlier starts, the first is the oldest
  old <- file.path(dir, sprintf("m2ara-20250101-%06d-p1.log", 1:12))
  invisible(file.create(old))
  invisible(Sys.setFileTime(old, Sys.time() - rev(seq_along(old)) * 60))

  path <- logStart()
  logStop()

  kept <- list.files(dir, pattern = "^m2ara-.*\\.log$", full.names = TRUE)
  expect_length(kept, 10L)
  expect_true(basename(path) %in% basename(kept))
  expect_false(old[1L] %in% kept)
})

test_that("a long session moves the old part aside", {
  dir <- withr::local_tempdir()
  withr::local_options(list(m2ara.log_dir = dir, m2ara.log_max_bytes = 400))
  logReset()

  path <- logStart()
  for (i in 1:20) {
    logInfo("line ", i, ": ", strrep("x", 60))
  }
  logStop()

  part <- sub("\\.log$", ".part2.log", path)
  expect_true(file.exists(part))
  expect_true(any(grepl("line 20", readLines(path))))
})

test_that("a log directory that cannot be used does not break the app", {
  blocker <- tempfile("m2ara-log-blocker")
  invisible(file.create(blocker))
  on.exit(unlink(blocker), add = TRUE)

  withr::local_options(list(m2ara.log_dir = blocker))
  logReset()

  expect_null(logStart())
  expect_no_error(logInfo("still works"))
  expect_null(logFile())
  expect_silent(logDebug("quiet"))
})

test_that("a multi-line message keeps one prefixed line per line", {
  dir <- withr::local_tempdir()
  withr::local_options(list(m2ara.log_dir = dir, m2ara.log_level = "DEBUG"))
  logReset()

  path <- logStart()
  logError("first line\nsecond line")
  logCondition(tryCatch(stop("boom"), error = function(e) e))
  logStop()

  lines <- readLines(path)
  expect_equal(sum(grepl("\\[ERROR\\] .*first line$", lines)), 1L)
  expect_equal(sum(grepl("\\[ERROR\\] .*second line$", lines)), 1L)
  expect_true(any(grepl("\\[ERROR\\] .*boom$", lines)))
  # a failure caught at the top has no frame of the app left: the shiny and
  # callr frames around it would only fill pages, so none of them is written
  expect_false(any(grepl("tryCatchList|withCallingHandlers|callr", lines)))
})

test_that("INFO stays on the console, DEBUG only in the file", {
  dir <- withr::local_tempdir()
  withr::local_options(list(m2ara.log_dir = dir, m2ara.log_level = "DEBUG"))
  logReset()

  invisible(logStart())
  expect_message(logInfo("visible"), "visible")
  expect_silent(logDebug("invisible"))
  logStop()
})

test_that("a settings dump is written at debug", {
  dir <- withr::local_tempdir()
  withr::local_options(list(m2ara.log_dir = dir, m2ara.log_level = "INFO"))
  logReset()

  path <- logStart()
  logDump("settings", list(normMz = 208.1139, fitModel = "LL.4"))
  logStop()

  expect_false(any(grepl("normMz", readLines(path))))

  withr::local_options(list(m2ara.log_level = "DEBUG"))
  path <- logStart()
  logDump("settings", list(normMz = 208.1139, fitModel = "LL.4"))
  logStop()

  lines <- readLines(path)
  expect_true(any(grepl("\\[DEBUG\\] .*settings:", lines)))
  expect_true(any(grepl("normMz", lines)))
})

test_that("a run id is six characters of the id alphabet", {
  expect_match(newRunId(), "^[0-9a-f]{6}$")
})
