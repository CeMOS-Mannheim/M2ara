# Writing the result of a background job ----------------------------------------
#
# The parent has to tell a finished result from one that is half written. A
# rename of the file would do that, but Windows can block renaming a file that
# was just written (a scanner holds it), so the result is written directly and a
# tiny marker file next to it says that it is complete. The marker is written
# last and is too small to be caught in the middle.

# path of the marker that says the result is complete
jobResultMarker <- function(result_file) {
  paste0(result_file, ".done")
}

writeJobResult <- function(value, result_file) {
  unlink(jobResultMarker(result_file))
  # no compression: the parent reads it right away and deletes it
  saveRDS(value, result_file, compress = FALSE)
  writeLines("done", jobResultMarker(result_file))
  invisible(result_file)
}

# TRUE when the result of a job is complete
jobResultReady <- function(job) {
  file.exists(jobResultMarker(job$result_file))
}
