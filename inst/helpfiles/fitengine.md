### Fit engine

The dose-response curves of all peaks are fitted with one of two engines.

**nplr** fits a logistic curve to the log10 of the concentration. It is the
default and the engine the published results were produced with.

**drc** fits the same family of curves (`LL.4`, and `LL.5` where four parameters
are not enough) with its own optimiser. It reaches a smaller residual sum of
squares on almost every peak, and it reports the uncertainty of the fit, which
`getConfidenceIntervals()` returns.

Both engines report the same quantities, so the peak table keeps its columns:

* `pEC50` is the negative log10 of the concentration at the middle between the
  two asymptotes of the fitted curve.
* `R2` is 1 − SSE/SST of the fit.

The engine is part of the run information (`run_info.json`) of an export.
