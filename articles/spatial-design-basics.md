# Spatial sampling design with MLSampling

Use a study polygon, numeric raster covariates, and (for Random Forest)
a table of measured responses. This example is synthetic and
demonstrates the interface, not field validation.

``` r

library(MLSampling)
outline <- rbind(c(0, 0), c(100, 0), c(100, 100), c(0, 100), c(0, 0))
boundary <- sf::st_sf(geometry = sf::st_sfc(sf::st_polygon(list(outline)), crs = 32618))
covariate <- terra::rast(nrows = 25, ncols = 25, xmin = 0, xmax = 100,
                        ymin = 0, ymax = 100, crs = "EPSG:32618")
cells <- terra::xyFromCell(covariate, seq_len(terra::ncell(covariate)))
terra::values(covariate) <- cells[, 1] + 0.5 * cells[, 2]
names(covariate) <- "gradient"
field <- list(boundary = boundary, covariates = covariate)
tool <- create_ml_sampling_tool(interactive = FALSE)
```

    ## [2026-12-10 05:03:06] INFO: Configuration updated successfully 
    ## [2026-12-10 05:03:06] INFO: ConfigManager initialized with constitutional compliance 
    ## [2026-12-10 05:03:06] INFO: Configuration updated successfully 
    ## [2026-12-10 05:03:06] INFO: BenchmarkingService initialized with 3 algorithms, 3 datasets 
    ## [2026-12-10 05:03:07] INFO: MLSampling initialized with constitutional compliance and advanced ML modules

The greedy design spreads points geometrically. The random design is a
baseline. Comparison measures nearest-sample distance, separation and
elapsed time; it does not measure prediction quality.

``` r

set.seed(104)
designs <- tool$compare_models(field, n_new_samples = 5,
                               algorithms = c("greedy", "random"),
                               n_iterations = 1)
```

    ## [2026-12-10 05:03:07] INFO: Starting model comparison with 2 algorithms 
    ## [2026-12-10 05:03:08] INFO: Model comparison completed in 0.29 seconds

``` r

designs$comparison_matrix
```

    ##   algorithm spatial_balance elapsed_seconds
    ## 1    greedy       1.0000000           0.140
    ## 2    random       0.9218844           0.085

The Random Forest path estimates tree disagreement to rank new sites.
Its out-of-bag diagnostics are not an independent spatial validation and
its disagreement score is not a calibrated prediction interval.

``` r

indices <- sample.int(nrow(cells), 35)
samples <- data.frame(x = cells[indices, 1], y = cells[indices, 2])
samples$response <- 2 * samples$x - samples$y + stats::rnorm(nrow(samples), sd = 2)
rf <- tool$run_rf_optimization(field, samples, n_new_samples = 5)
```

    ## [2026-12-10 05:03:08] INFO: Starting RF optimization

``` r

rf$model_performance
```

    ## $rmse
    ## [1] 20.70126
    ## 
    ## $r2
    ## [1] 0.8554286
    ## 
    ## $validation
    ## [1] "out_of_bag"

``` r

sf::st_coordinates(rf$selected_locations)
```

    ##             X        Y
    ## [1,] 3.195781 7.794278
    ## [2,] 7.740136 6.332460
    ## [3,] 5.597776 6.333488
    ## [4,] 7.074538 6.087260
    ## [5,] 3.563363 7.155136
