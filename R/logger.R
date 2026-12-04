# Logging ---------------------------------------------------------------------
#
# The pipeline reports what it does, but on a user's machine the console is
# invisible and a report of a failing run is what explains it. The logger writes
# those reports to a file next to the app's cache: one file per session (a
# session is one R process), the last few sessions are kept.
#
#   level:  DEBUG < INFO < WARN < ERROR, default INFO
#           options(m2ara.log_level = "DEBUG") or M2ARA_LOG_LEVEL
#   place:  options(m2ara.log_dir = ...) or M2ARA_LOG_DIR, default
#           tools::R_user_dir("M2ara", "cache")/logs
#
# A line carries the time, the level and the run/stage it belongs to:
#
#   2026-12-03 07:12:33.123 [INFO ] run=ab12cd stage=fit mz=349.11 message
#
# What the user sees (notifications, progress) is separate: the log is a record
# next to it, it never replaces a message and it never swallows an error.

# the levels in the order they are filtered, the value is their rank
logLevels <- c(DEBUG = 1L, INFO = 2L, WARN = 3L, ERROR = 4L)

# a session file stops growing here, the older part becomes .part2.log
logMaxBytes <- function() {
  limit <- getOption("m2ara.log_max_bytes", 5 * 1024^2)
  if (!is.numeric(limit) || length(limit) != 1L || is.na(limit) || limit <= 0) {
    limit <- 5 * 1024^2
  }
  as.numeric(limit)
}

# how many session files are kept, the oldest are removed at start
logKeepFiles <- function() {
  keep <- getOption("m2ara.log_keep", 10L)
  if (!is.numeric(keep) || length(keep) != 1L || is.na(keep) || keep < 1) {
    keep <- 10L
  }
  as.integer(keep)
}

# state of the session: the file that is written, and the run and stage a line
# belongs to (both may be empty, so a message outside a run stays readable)
m2araLog <- new.env(parent = emptyenv())
m2araLog$initialized <- FALSE
m2araLog$path <- NULL
m2araLog$run <- NULL
m2araLog$stage <- NULL

logDirectory <- function() {
  dir <- getOption("m2ara.log_dir")
  if (is.null(dir) || !nzchar(as.character(dir)[1L])) {
    dir <- Sys.getenv("M2ARA_LOG_DIR", "")
  }
  if (!nzchar(dir)) {
    dir <- file.path(tools::R_user_dir("M2ara", which = "cache"), "logs")
  }
  as.character(dir)[1L]
}

# the level the lines need, from the option or the environment; an unknown value
# must not silence the app, so it falls back to INFO
logLevel <- function() {
  level <- getOption("m2ara.log_level")
  if (is.null(level) || !nzchar(as.character(level)[1L])) {
    level <- Sys.getenv("M2ARA_LOG_LEVEL", "INFO")
  }
  level <- toupper(trimws(as.character(level)[1L]))
  if (is.na(level) || !level %in% names(logLevels)) {
    return("INFO")
  }
  level
}

logSetLevel <- function(level) {
  level <- toupper(trimws(as.character(level)[1L]))
  if (is.na(level) || !level %in% names(logLevels)) {
    stop("unknown log level: ", level, call. = FALSE)
  }
  options(m2ara.log_level = level)
  invisible(level)
}

logIsEnabled <- function(level) {
  logLevels[[level]] >= logLevels[[logLevel()]]
}

logStamp <- function(time = Sys.time()) {
  format(time, "%Y-%m-%d %H:%M:%OS3")
}

# one message as lines: the fields go in front of the message, and every line of
# a multi-line message (a call stack, a dump) carries them as well, so a single
# line can be read on its own
logLine <- function(level, text, run = NULL, stage = NULL, mz = NULL,
                    time = Sys.time()) {
  fields <- character(0)
  if (!is.null(run) && length(run) > 0L && !is.na(run) && nzchar(run)) {
    fields <- c(fields, paste0("run=", run))
  }
  if (!is.null(stage) && length(stage) > 0L && !is.na(stage) && nzchar(stage)) {
    fields <- c(fields, paste0("stage=", stage))
  }
  if (!is.null(mz) && length(mz) > 0L && !is.na(mz[1L])) {
    fields <- c(fields, paste0("mz=", format(mz[1L], digits = 6, trim = TRUE)))
  }

  prefix <- sprintf("%s [%-5s]", logStamp(time), level)
  if (length(fields) > 0L) {
    prefix <- paste(prefix, paste(fields, collapse = " "))
  }

  parts <- strsplit(gsub("\r\n?", "\n", text), "\n", fixed = TRUE)[[1L]]
  while (length(parts) > 1L && !nzchar(parts[length(parts)])) {
    parts <- parts[-length(parts)]
  }
  if (length(parts) == 0L) {
    parts <- ""
  }

  paste(prefix, parts)
}

# INFO and above stay on the console, so a developer sees what the app does;
# DEBUG is for the file only
logPrint <- function(level, lines) {
  if (logLevels[[level]] < logLevels[["INFO"]]) {
    return(invisible(NULL))
  }
  message(paste(lines, collapse = "\n"))
  invisible(NULL)
}

# the file in use, NULL when the log is not active
logFile <- function() {
  m2araLog$path
}

# append to the file of the session that started this process (the clustering
# child): one file tells the whole story of the app
logAttach <- function(path) {
  if (is.null(path) || length(path) != 1L || is.na(path) || !nzchar(path) ||
      !file.exists(path)) {
    return(invisible(NULL))
  }
  m2araLog$path <- path
  m2araLog$initialized <- TRUE
  invisible(path)
}

# writing a line must never break the app: if the file cannot be written, the
# logging stops and everything else keeps working
logAppend <- function(lines) {
  path <- m2araLog$path
  if (is.null(path)) {
    return(invisible(FALSE))
  }
  path <- logRotate(path)
  ok <- tryCatch(
    {
      con <- file(path, open = "a", encoding = "UTF-8")
      on.exit(close(con), add = TRUE)
      writeLines(enc2utf8(lines), con, useBytes = TRUE)
      TRUE
    },
    error = function(e) FALSE,
    warning = function(w) FALSE
  )
  if (!ok) {
    m2araLog$path <- NULL
  }
  invisible(ok)
}

# a session that grew too long moves its old part aside instead of filling the
# disk
logRotate <- function(path) {
  if (!file.exists(path) || grepl("\\.part2\\.log$", path)) {
    return(path)
  }
  size <- file.size(path)
  if (is.na(size) || size < logMaxBytes()) {
    return(path)
  }
  part <- sub("\\.log$", ".part2.log", path)
  unlink(part)
  if (!file.rename(path, part)) {
    # the file is in use somewhere: keep writing rather than lose the lines
    return(path)
  }
  path
}

# the sessions of earlier starts are only interesting for a while
logPrune <- function(dir = logDirectory(), keep = logKeepFiles()) {
  files <- list.files(dir, pattern = "^m2ara-.*\\.log$", full.names = TRUE)
  if (length(files) <= keep) {
    return(invisible(character(0)))
  }
  info <- file.info(files)
  files <- files[order(info$mtime, decreasing = TRUE)]
  old <- files[-seq_len(keep)]
  unlink(old, force = TRUE)
  invisible(old)
}

# the version that runs: a checkout says what its DESCRIPTION says, not what the
# installed package of the same name says
m2araVersion <- function() {
  source <- processDevelopmentPath()
  if (!is.null(source)) {
    desc <- file.path(source, "DESCRIPTION")
    if (file.exists(desc)) {
      version <- tryCatch(unname(read.dcf(desc, fields = "Version")[1L, 1L]),
                          error = function(e) NA_character_)
      if (!is.na(version) && nzchar(version)) {
        return(version)
      }
    }
  }
  tryCatch(as.character(utils::packageVersion("M2ara")),
           error = function(e) "unknown")
}

# one file per session; called at the start of the app and safe to call twice
logStart <- function(force = FALSE) {
  if (isTRUE(m2araLog$initialized) && !force) {
    return(invisible(m2araLog$path))
  }

  m2araLog$initialized <- TRUE
  m2araLog$path <- NULL

  dir <- logDirectory()
  if (!dir.exists(dir) && !dir.create(dir, recursive = TRUE, showWarnings = FALSE)) {
    logEvent("WARN", "no log file: cannot create ", dir)
    return(invisible(NULL))
  }

  stem <- sprintf("m2ara-%s-p%d", format(Sys.time(), "%Y%m%d-%H%M%S"),
                  Sys.getpid())
  path <- file.path(dir, paste0(stem, ".log"))
  n <- 1L
  while (file.exists(path)) {
    n <- n + 1L
    path <- file.path(dir, sprintf("%s-%d.log", stem, n))
  }
  m2araLog$path <- path

  logEvent("INFO", "M2ara ", m2araVersion(), " started (R ", getRversion(), ", ",
           R.version$platform, ")")
  logEvent("INFO", "log file: ", path, " (level ", logLevel(), ")")
  logEvent("INFO", "working directory: ", getwd())

  # the file of this session is the newest, so the ones that go are older
  logPrune(dir)

  invisible(path)
}

# the end of a session: a line that says the file is complete
logStop <- function() {
  if (!isTRUE(m2araLog$initialized)) {
    return(invisible(NULL))
  }
  m2araLog$run <- NULL
  m2araLog$stage <- NULL
  logEvent("INFO", "session ended")
  m2araLog$path <- NULL
  m2araLog$initialized <- FALSE
  invisible(NULL)
}

# back to the state before the first line, for a new session or a test
logReset <- function() {
  m2araLog$path <- NULL
  m2araLog$initialized <- FALSE
  m2araLog$run <- NULL
  m2araLog$stage <- NULL
  invisible(NULL)
}

# the run and the stage a line belongs to; both are sticky, so the pipeline sets
# them once and every line in between carries them
logSetRun <- function(run) {
  m2araLog$run <- if (is.null(run)) NULL else as.character(run)[1L]
  invisible(m2araLog$run)
}

logSetStage <- function(stage) {
  m2araLog$stage <- if (is.null(stage)) NULL else as.character(stage)[1L]
  invisible(m2araLog$stage)
}

# a short id for one run, so the lines of a run can be told apart
newRunId <- function() {
  paste0(sample(c(0:9, letters[1:6]), 6L, replace = TRUE), collapse = "")
}

# the one entry point: level, message, and the context as named arguments
logEvent <- function(level, ..., run = NULL, stage = NULL, mz = NULL) {
  level <- toupper(as.character(level)[1L])
  if (is.na(level) || !level %in% names(logLevels)) {
    level <- "INFO"
  }
  if (!logIsEnabled(level)) {
    return(invisible(NULL))
  }

  text <- paste0(..., collapse = "")
  if (!nzchar(text)) {
    return(invisible(NULL))
  }

  if (is.null(run)) {
    run <- m2araLog$run
  }
  if (is.null(stage)) {
    stage <- m2araLog$stage
  }

  lines <- logLine(level, text, run = run, stage = stage, mz = mz)
  logPrint(level, lines)
  logAppend(lines)
  invisible(NULL)
}

logDebug <- function(...) logEvent("DEBUG", ...)
logInfo <- function(...) logEvent("INFO", ...)
logWarn <- function(...) logEvent("WARN", ...)
logError <- function(...) logEvent("ERROR", ...)

# the calls that led to a failure, one line per frame. The frames of this package
# and of MALDIcellassay are what explains a run; the shiny, callr and promise
# frames around them say nothing about the data and would fill pages.
#
# A frame is recognised by the name it calls: the frames of sys.calls() do not
# line up with sys.function(), so asking for the function of a frame would name
# the wrong one.
logTrace <- function(level = "ERROR", max_frames = 20L, max_chars = 200L) {
  calls <- sys.calls()
  own <- c(ls(getNamespace("M2ara"), all.names = TRUE),
           ls(getNamespace("MALDIcellassay"), all.names = TRUE))
  logger <- c("logCondition", "logTrace", "logEvent", "logAppend", "logPrint",
              "logLine", "logDump")

  kept <- character(0)
  left_out <- 0L
  for (i in seq_along(calls)) {
    head <- tryCatch(as.character(calls[[i]])[1L], error = function(cond) "")
    owned <- if (grepl("::", head, fixed = TRUE)) {
      grepl("^(M2ara|MALDIcellassay)::", head)
    } else {
      head %in% own
    }
    if (!owned || head %in% logger) {
      left_out <- left_out + 1L
      next
    }

    text <- paste(deparse(calls[[i]], width.cutoff = 120L), collapse = " ")
    if (nchar(text) > max_chars) {
      text <- paste0(substr(text, 1L, max_chars), " ...")
    }
    kept <- c(kept, paste0("  ", i, ": ", text))
  }

  # the innermost frames are where it broke, the outermost is where it started
  if (length(kept) > max_frames) {
    left_out <- left_out + length(kept) - max_frames
    kept <- utils::tail(kept, max_frames)
  }

  # an error that was caught at the top has no frame of the app left: the stack
  # would only name shiny and callr, so nothing is written
  if (length(kept) == 0L) {
    return(invisible(NULL))
  }

  for (line in kept) {
    logEvent(level, line)
  }
  if (left_out > 0L) {
    logEvent(level, "  (", left_out, " frames outside the app not shown)")
  }
  invisible(NULL)
}

# a failed run: the message, optionally what failed, and the calls that led to
# it. The message the user sees is sent by the caller, this is the record next
# to it.
logCondition <- function(condition, stage = NULL, prefix = NULL, trace = TRUE) {
  logEvent("ERROR", prefix, conditionMessage(condition), stage = stage)
  if (isTRUE(trace)) {
    logTrace()
  }
  invisible(NULL)
}

# a value as it was when a line was written (the settings of a failed run): one
# line per element. DEBUG normally, because it is long; a failure writes it at
# whatever level the log runs on, so the file always says what it ran with.
logDump <- function(label, value, level = "DEBUG") {
  if (!logIsEnabled(level)) {
    return(invisible(NULL))
  }
  text <- utils::capture.output(utils::str(value, list.len = 100L, vec.len = 10L))
  logEvent(level, label, ":",
           if (length(text) > 0L) paste0("\n", paste(text, collapse = "\n")))
  invisible(NULL)
}

# a path in a line: the full path only where the log is written for debugging,
# the name alone otherwise
logPath <- function(path) {
  if (identical(logLevel(), "DEBUG")) {
    return(path)
  }
  basename(path)
}
