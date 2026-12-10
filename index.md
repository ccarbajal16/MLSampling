# MLSampling

MLSampling proposes field sampling locations inside a study polygon. It
includes geometric and random designs, covariate-based spreading, and
Random Forest ranking. Design comparisons use measured distances and
elapsed time.

## Install the development version

``` r

remotes::install_github("ccarbajal16/MLSampling")
```

## Try a small spatial design

This synthetic example demonstrates the interface, not accuracy in a
field.

``` r

library(MLSampling)

outline <- rbind(c(0, 0), c(100, 0), c(100, 100), c(0, 100), c(0, 0))
study <- sf::st_sf(geometry = sf::st_sfc(sf::st_polygon(list(outline)), crs = 32618))
gradient <- terra::rast(nrows = 25, ncols = 25, xmin = 0, xmax = 100,
                        ymin = 0, ymax = 100, crs = "EPSG:32618")
xy <- terra::xyFromCell(gradient, seq_len(terra::ncell(gradient)))
terra::values(gradient) <- xy[, 1] + 0.5 * xy[, 2]
names(gradient) <- "gradient"
field <- list(boundary = study, covariates = gradient)

tool <- create_ml_sampling_tool(interactive = FALSE)
set.seed(104)
designs <- tool$compare_models(field, n_new_samples = 5,
                               algorithms = c("greedy", "random"),
                               n_iterations = 1)
designs$comparison_matrix
```

See the [spatial design
vignette](https://ccarbajal16.github.io/MLSampling/vignettes/spatial-design-basics.Rmd)
for a Random Forest example using a response column measured at existing
sites.

## Choosing a method

- **Geometric design and random baseline:** greedy maximin, bounded
  genetic search, simulated annealing, and random selection. Use the
  random baseline when comparing alternatives.
- **Covariate design:** maximin spread in standardized numeric predictor
  space. This is the non-neural implementation retained under the legacy
  UFN name.
- **Random Forest:** tree disagreement by default; predictor novelty
  weighted by feature importance or a hybrid rank are also available
  internally. Tree disagreement is not a calibrated interval. Out-of-bag
  model metrics are not independent spatial validation.
- **Prediction uncertainty:** the legacy BDL interface uses a fitted
  linear model. It does not fit a neural model.

For analysis, use independent spatial validation when evaluating
predictive performance. Design scores alone describe the candidate
locations, not the accuracy of a soil map or the reliability of
estimated effects.

Neural training, Monte Carlo dropout, variational inference, standalone
synthetic benchmark reports, parallel comparison, and uncertainty-raster
interpolation are not implemented. The [historical
README](https://ccarbajal16.github.io/MLSampling/archive/README-legacy.md)
describes exploratory prototypes, not current capabilities.
