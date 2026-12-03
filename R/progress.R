# Progress of a run -------------------------------------------------------------
#
# The pipeline reports its stages while it runs ("load", "fit", "statistics"),
# with a counter where it has one ("fit 12/314"). The stage becomes the label of
# the progress bar and a percentage through a fixed range per stage; the bar only
# moves forward, so a stage without a counter cannot pull it back.

# the stages the pipeline reports, as text for the user
processStageLabel <- function(stage) {
  switch(
    stage,
    queued = "Starting ...",
    load = "Reading the spectra ...",
    start = "Preparing data ...",
    preprocess = "Preprocessing spectra ...",
    aggregate = "Calculating average spectra ...",
    intensity = "Extracting intensities ...",
    fit = "Fitting curves ...",
    statistics = "Calculating peak statistics ...",
    statistics_done = "Building the result ...",
    done = "Done",
    stage
  )
}

# share of the overall progress for each stage, from the measured run times
processStageRange <- function(stage) {
  switch(
    stage,
    queued = c(0, 2),
    load = c(2, 45),
    start = c(45, 47),
    preprocess = c(47, 55),
    aggregate = c(55, 65),
    intensity = c(65, 68),
    fit = c(68, 92),
    statistics = c(92, 95),
    statistics_done = c(95, 98),
    done = c(100, 100),
    c(0, 100)
  )
}

# a progress function may take only the stage, the stage and its counter, or all
# three; the pipeline always calls it with what it has
adaptProgress <- function(progress) {
  if (!is.function(progress)) {
    return(function(stage, done = NA, total = NA) NULL)
  }
  n <- length(formals(progress))
  if (n >= 3L) {
    return(progress)
  }
  if (n == 2L) {
    return(function(stage, done = NA, total = NA) progress(stage, done))
  }
  function(stage, done = NA, total = NA) progress(stage)
}

# a stage and its counters as label and percentage, never below `previous`
runProgress <- function(stage, done = NA, total = NA, previous = 0) {
  range <- processStageRange(stage)
  fraction <- 0
  if (isTRUE(total > 0) && stage %in% c("load", "fit")) {
    fraction <- min(1, done / total)
  }
  percent <- round(range[1L] + (range[2L] - range[1L]) * fraction)
  if (percent < previous) {
    percent <- previous
  }

  label <- processStageLabel(stage)
  if (isTRUE(total > 0)) {
    label <- sprintf("%s %d/%d", label, done, total)
  }

  list(percent = percent, label = label)
}
