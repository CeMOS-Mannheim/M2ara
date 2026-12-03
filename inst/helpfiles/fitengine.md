### Fit engine

The dose-response curves of all peaks are fitted with the `drc` engine. It fits
the logistic curve (`LL.4`, `LL.5` when four parameters are not enough, and the
Brain-Cousens curve for a biphasic response) with its own optimiser, reaches a
smaller residual sum of squares on almost every peak and reports the
uncertainty of the fit, which `getConfidenceIntervals()` returns.

The `nplr` engine the earlier versions offered was removed: it is no longer
maintained. A settings file that still says `nplr` is accepted and the curves
are fitted with `drc`.


The peak table reports:

* `pEC50` is the negative log10 of the concentration at the middle between the
  two asymptotes of the fitted curve. It is only reported when that
  concentration lies inside the measured range; otherwise the data does not
  determine an EC50 and the cell stays empty.
* `R2` is 1 − SSE/SST of the fit.

The engine is part of the run information (`run_info.json`) of an export.
