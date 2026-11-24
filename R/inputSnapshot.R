# Snapshot of the input values a background run needs ---------------------------
#
# `input` is a reactive list: it can only be read in the app process and cannot
# be sent to a child process. Everything the run needs is copied into a plain
# list here, so the child can work with it.

inputSnapshot <- function(input) {
  list(
    fileFormat = input$fileFormat,
    checkEmpty = isTRUE(input$checkEmpty),
    smooth = isTRUE(input$smooth),
    rmBl = isTRUE(input$rmBl),
    sqrtTrans = isTRUE(input$sqrtTrans),
    monoisotopicFilter = isTRUE(input$monoisotopicFilter),
    concUnits = input$concUnits,
    SNR = input$SNR
  )
}
