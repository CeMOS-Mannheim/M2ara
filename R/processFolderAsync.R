# Asynchronous run from the folder --------------------------------------------
#
# The whole run in a background R process: the child reads the spectra from the
# folder itself, processes them and writes the result. Reading is the longest
# step of a run, so doing it there keeps the app responsive, reports progress per
# spectrum, and saves sending the spectra (a few hundred megabytes) to the child.
# The child reports every stage - and for reading, the count - to a file.

processFolderAsync <- function(folder, input, mapping, settings) {
  data_file <- tempfile(pattern = "m2ara_run_", fileext = ".rds")
  result_file <- tempfile(pattern = "m2ara_result_", fileext = ".rds")
  progress_file <- tempfile(pattern = "m2ara_progress_", fileext = ".txt")
  stdout_file <- tempfile(pattern = "m2ara_stdout_", fileext = ".log")
  stderr_file <- tempfile(pattern = "m2ara_stderr_", fileext = ".log")

  saveRDS(
    list(folder = folder, input = input, mapping = mapping, settings = settings),
    data_file
  )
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
      run <- utils::getFromNamespace("loadAndProcess", "M2ara")

      out <- run(
        input = args$input,
        folder = args$folder,
        mapping = args$mapping,
        settings = args$settings,
        progress = function(stage, done, total) {
          if (is.null(total) || is.na(total)) {
            cat(stage, "\n", sep = "", file = progress_file, append = TRUE)
          } else {
            cat(stage, "|", done, "|", total, "\n", sep = "", file = progress_file,
                append = TRUE)
          }
        }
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

