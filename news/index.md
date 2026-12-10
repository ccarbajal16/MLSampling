# Changelog

## MLSampling 0.1.0

- Added geometric greedy maximin, bounded genetic and simulated
  annealing searches, and a random baseline. The legacy UFN interface
  runs covariate maximin. These paths do not fit neural networks.
- Random Forest ranks candidates by tree disagreement, predictor novelty
  or their combined ranks. It excludes prior observations, outside
  points, duplicates, and missing predictors. Out-of-bag diagnostics do
  not replace independent spatial validation.
- Comparisons dispatch the chosen algorithms, measure elapsed time and
  spatial separation, and report unmeasured memory as missing.
  Statistical comparisons describe variation within a field, not
  independent field validation.
- Design recommendations use measured mean squared reference-to-site
  distances in square metres, with no arbitrary winner for ties or
  missing measurements. Ensemble voting aligns member CRS and clusters
  geographic points without treating angular degrees as uniform lengths.
- The legacy BDL interface fits a linear model, reuses training
  coordinate scaling for prediction batches, and rejects saturated fits.
  Neural or graph optimization, dropout, variational inference, parallel
  comparison, standalone simulated benchmark reports, and uncertainty
  interpolation are unavailable.
- Corrected R heap reporting and batching, made tests work with
  installed packages, and added an executable vignette for the supported
  workflows.
- Clarified response-column selection and made report scratch files
  unique.

## MLSampling 0.0.3

### Bug fixes

- Random Forest classification works again.
  `calculate_spatial_features()` computed the spatial lag as
  `weights %*% values`, which fails for a factor target, and
  `spatial_autocorr` defaults to `TRUE`, so classification failed under
  the default configuration. A factor target now produces the
  neighbourhood class composition instead: one `spatial_lag_<level>`
  column per level holding the inverse distance weighted proportion of
  neighbours in that class. Numeric targets keep the single
  `spatial_lag` column and are unchanged.

### Testing

- The Random Forest property tests no longer wrap their assertions in
  [`tryCatch()`](https://rdrr.io/r/base/conditions.html), which was
  turning expectation failures into informational messages and reporting
  a passing suite. This had been masking both the classification failure
  above and the covariate assertion on the feature importance table.

## MLSampling 0.0.2

### Impact on existing results

Models fitted with version 0.0.1 were trained without any environmental
covariates, and when `target_variable` was left unset they were trained
against a spatial coordinate rather than the measured property. Any
result produced with 0.0.1 should be regenerated with this version.

### Bug fixes

- Covariate extraction no longer discards the first covariate.
  [`terra::extract()`](https://rspatial.github.io/terra/reference/extract.html)
  returns an `ID` column only for `SpatVector` input, but every call
  site passes a coordinate matrix, so the unconditional
  `[, -1, drop = FALSE]` removed a real covariate instead. With a
  single-layer raster the feature set was emptied entirely and the
  models trained on no covariates at all. Fixed in the Random Forest,
  Bayesian Deep Learning and design comparison modules.

- Random Forest no longer trains on the `x` coordinate. When
  `target_variable` was not supplied, `prepare_training_data()` kept the
  `x` and `y` columns in the sample data, so the automatic target
  detection selected `x` as the value to model.

- Bayesian Deep Learning carried the same defect in its own
  `prepare_training_data()` and is fixed the same way. Coordinates
  remain available as model features through `spatial_encoding`; only
  the target selection changed.

- Hyperparameter tuning no longer yields `mtry = 0` for a
  single-covariate feature set, which `randomForest` silently reset
  while `config_used` reported the unusable value.

### Behaviour changes

- Sample data whose only numeric columns are `x` and `y` now fails with
  “No numeric target variable found” instead of silently training
  against a coordinate. Supply a column holding the measured property,
  or pass `target_variable` explicitly.

### Documentation

- Added the `LICENSE` file required by the `MIT + file LICENSE`
  declaration in `DESCRIPTION`, which was previously missing.

- Added status badges to the README.

- The README sampling examples now include a numeric target column, so
  they run as written.

## MLSampling 0.0.1

- Initial release.
