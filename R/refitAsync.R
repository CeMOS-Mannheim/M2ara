# Asynchronous refit -----------------------------------------------------------
#
# The same curves, fitted again with other fit settings. The data a refit needs
# is part of the result, so nothing is read from the folder: the result travels
# to the child (a few megabytes), the child fits and writes the new result.

refitAsync <- function(res, settings) {
  data_file <- tempfile(pattern = "m2ara_refit_", fileext = ".rds")
  result_file <- tempfile(pattern = "m2ara_result_", fileext = ".rds")
  progress_file <- tempfile(pattern = "m2ara_progress_", fileext = ".txt")
  stdout_file <- tempfile(pattern = "m2ara_stdout_", fileext = ".log")
  stderr_file <- tempfile(pattern = "m2ara_stderr_", fileext = ".log")

  saveRDS(list(res = res, settings = settings), data_file)
  writeLines("queued", progress_file)

  job <- callr::r_bg(
    function(data_file, progress_file, result_file, dev_path) {
      if (!is.null(dev_path) && nzchar(dev_path)) {
        if (!requireNamespace("pkgload", quietly = TRUE)) {
          stop("M2ara is not installed and pkgload is not available")
        }
        pkgload::load_all(dev_path, quiet = TRUE)
      }

      args <- readRDS(data_file)
      refit <- utils::getFromNamespace("refitAssay", "M2ara")

      out <- tryCatch(
        list(ok = TRUE, res = refit(args$res, args$settings)),
        error = function(cond) list(ok = FALSE, error = "fitErrorOther",
                                    problem = conditionMessage(cond))
      )

      utils::getFromNamespace("writeJobResult", "M2ara")(out, result_file)
      invisible(NULL)
    },
    args = list(
      data_file = data_file,
      progress_file = progress_file,
      result_file = result_file,
      dev_path = processDevelopmentPath()
    ),
    env = callr::rcmd_safe_env(),
    supervise = FALSE,
    stdout = stdout_file,
    stderr = stderr_file
  )

  structure(
    list(
      job = job,
      data_file = data_file,
      result_file = result_file,
      progress_file = progress_file,
      stdout_file = stdout_file,
      stderr_file = stderr_file
    ),
    class = "m2ara_process_job"
  )
}

