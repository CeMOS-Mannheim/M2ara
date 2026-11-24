### Curve model

The dose-response curves are fitted with a logistic curve of four parameters
(`4PL`). Two kinds of curves are not described by it:

* **asymmetric** ones, which need a fifth parameter (`5PL`),
* features that are **not a curve at all** - a flat line through the
  concentrations.

**prefer 4PL** keeps the four parameter curve whenever it fits and only falls
back to five parameters when it does not converge. That is the faster choice and
the one that keeps the model comparable everywhere.

**best fit (AIC)** fits both families for every feature and lets AIC decide,
which pays for the fifth parameter. A curve that the 4PL only roughly describes
becomes a 5PL. That follows the advice that a significant lack of fit means the
model family is too rigid. It costs one more fit per feature - about 20 % of the
total run time - and the `fit` column of the table shows which model was chosen
for a feature.

Both settings are part of `settings.csv` and of the cache key, so an existing
result is not reused after a change.
