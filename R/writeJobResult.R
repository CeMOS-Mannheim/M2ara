# Writing the result of a background job ----------------------------------------
#
# The parent decides that a job is finished by looking at its result file, so the
# file must never be visible while it is still being written. It is written under
# a temporary name and renamed when complete - a reader either sees no file or a
# complete one.

writeJobResult <- function(value, result_file) {
  partial <- paste0(result_file, ".part")
  # no compression: the parent reads it right away and deletes it, so the time
  # spent packing is wasted - and on a large result it is what keeps the
  # progress bar at 100 % after the last curve
  saveRDS(value, partial, compress = FALSE)
  if (!file.rename(partial, result_file)) {
    # renaming can fail on a busy file system; the content is complete, so copy
    # and remove instead
    file.copy(partial, result_file, overwrite = TRUE)
    unlink(partial)
  }
  invisible(result_file)
}
