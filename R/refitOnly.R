# Can the curves be fitted again instead of running everything? ----------------
#
# Everything up to the averaged intensity matrix - smoothing, baseline, peak
# detection, recalibration, normalization, alignment, binning, averaging - is
# baked into that matrix, so a change there needs the spectra. Only the settings
# after it can be applied to an existing result: the engine, the model and the
# variance filter.

# the settings a refit can change
refitSettings <- c("fitEngine", "fitModel", "VarFilterMethod")

# TRUE when `new` differs from `old` only in those
refitOnly <- function(old, new) {
  if (is.null(old) || is.null(new)) {
    return(FALSE)
  }

  # the fields that must be identical, everything the result already contains
  fields <- union(names(old), names(new))
  fields <- setdiff(fields, refitSettings)

  identical(
    lapply(fields, function(field) old[[field]]),
    lapply(fields, function(field) new[[field]])
  )
}
