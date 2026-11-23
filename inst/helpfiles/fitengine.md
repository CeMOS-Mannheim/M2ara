### Fit engine

The dose-response curves of all peaks are fitted with one of two engines.

**drc** is the default. It fits the logistic curve (`LL.4`, and `LL.5` where four
parameters are not enough) with its own optimiser. It reaches a smaller residual
sum of squares on almost every peak, and it reports the uncertainty of the fit,
which `getConfidenceIntervals()` returns.

**nplr** is the engine the published results were produced with. It fits a
logistic curve to the log10 of the concentration and is kept for those results;
the peak table is the same with both engines.

Both engines report the same quantities, so the peak table keeps its columns:

* `pEC50` is the negative log10 of the concentration at the middle between the
  two asymptotes of the fitted curve. It is only reported when that
  concentration lies inside the measured range; otherwise the data does not
  determine an EC50 and the cell stays empty.
* `R2` is 1 − SSE/SST of the fit.

The engine is part of the run information (`run_info.json`) of an export.
