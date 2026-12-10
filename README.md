# MLSampling <img src="man/figures/logo.png" align="right" width="120" alt="MLSampling package logo" />

[![Latest release](https://img.shields.io/github/v/release/ccarbajal16/MLSampling)](https://github.com/ccarbajal16/MLSampling/releases/latest)
[![License: MIT](https://img.shields.io/badge/License-MIT-blue.svg)](https://github.com/ccarbajal16/MLSampling/blob/master/LICENSE.md)
[![R 4.3 or later](https://img.shields.io/badge/R-%E2%89%A5%204.3-276DC3?logo=r&logoColor=white)](https://github.com/ccarbajal16/MLSampling/blob/master/DESCRIPTION)
[![Documentation build](https://github.com/ccarbajal16/MLSampling/actions/workflows/pkgdown.yml/badge.svg?branch=master)](https://github.com/ccarbajal16/MLSampling/actions/workflows/pkgdown.yml)

**Plan where to sample next.** MLSampling is an R package for choosing field sampling sites inside a study boundary. Use it to spread points across a field, cover variation in raster covariates, or prioritize new samples when you already have field measurements.

For example, a soil survey team with terrain rasters and a limited sampling budget can compare a design that spreads points across the field with a random baseline before deciding where to go. With existing soil measurements, the team can also use Random Forest to prioritize areas where trees disagree in their predictions.

[Getting started](https://ccarbajal16.github.io/MLSampling/articles/spatial-design-basics.html) · [Function reference](https://ccarbajal16.github.io/MLSampling/reference/index.html) · [Release notes](https://github.com/ccarbajal16/MLSampling/releases/latest)

## Installation

Requires **R 4.3.0 or later**. The commands below install the stable release, `v0.1.0`.

### From GitHub with pak (recommended)

`pak` installs the tagged release and resolves its R package dependencies.

```r
# Run once if pak is not installed:
install.packages("pak")
pak::pkg_install("ccarbajal16/MLSampling@v0.1.0")
```

### From GitHub with remotes or devtools

```r
# Run once if remotes is not installed:
install.packages("remotes")
remotes::install_github("ccarbajal16/MLSampling@v0.1.0")
```

If you already use `devtools`, the equivalent command is
`devtools::install_github("ccarbajal16/MLSampling@v0.1.0")`.

### From a local source package (base R, no installer add-on)

If you already have a built `MLSampling_0.1.0.tar.gz`, skip to the R command below.
Otherwise, build it from the tagged source in a terminal with Git and R on your path:

```sh
git clone --depth 1 --branch v0.1.0 https://github.com/ccarbajal16/MLSampling.git
R CMD build --no-build-vignettes MLSampling
```

Then run this in R from the directory containing the archive, or supply its full path:

```r
install.packages("MLSampling_0.1.0.tar.gz", repos = NULL, type = "source")
```

Install the required R dependencies listed in [DESCRIPTION](https://github.com/ccarbajal16/MLSampling/blob/v0.1.0/DESCRIPTION) first. With `repos = NULL`, R does not fetch missing dependencies. Use the archive produced by `R CMD build`, rather than GitHub’s automatic **Source code** archive, for this command.

**Verify the installation** with `packageVersion("MLSampling")`. For the development branch, omit `@v0.1.0` from the `pak`, `remotes`, or `devtools` command. Use `install.packages("MLSampling")` for a CRAN installation only once CRAN lists the package.

## Choose a sampling design

| Your goal | Start with | What it prioritizes |
| --- | --- | --- |
| Spread points across the study area | **Greedy maximin** | Geographic separation. Bounded genetic search and simulated annealing offer alternative searches. |
| Cover a range of environmental conditions | **Covariate maximin** | Separation in standardized numeric predictor space, such as terrain covariates. Available through the legacy UFN interface; no neural network is fitted. |
| Prioritize new sites after collecting field measurements | **Random Forest** | Disagreement among trees, novelty in predictor space, or a combination of their ranks. |
| Check whether a more complex design improves coverage | **Random baseline** | A reference design to compare against with the same number of sites. |

The core inputs are a study polygon (`sf`), numeric raster covariates (`terra`) and a sampling budget. Use a consistent coordinate reference system across inputs. For Random Forest, also supply existing sample coordinates and a measured response.

## Quick start: plan five new sites

This runnable example uses a synthetic 100 m × 100 m field. It shows how to use the package, not how well it predicts soil properties in a real field.

### 1. Set up a study boundary and raster

```r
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

### 2. Compare a spread-out design with a random baseline

```r
set.seed(104)
designs <- tool$compare_models(field, n_new_samples = 5,
                               algorithms = c("greedy", "random"),
                               n_iterations = 1)
designs$comparison_matrix
```

The comparison reports spatial distances, site separation and elapsed time. Balance those results against practical constraints such as site access before using the design in the field.

### 3. Rank new sites using existing measurements

Here the existing responses are simulated. For field data with several numeric columns, pass `target_variable` explicitly to name the response you intend to model.

```r
indices <- sample.int(nrow(cells), 35)
samples <- data.frame(x = cells[indices, 1], y = cells[indices, 2])
samples$response <- 2 * samples$x - samples$y + stats::rnorm(nrow(samples), sd = 2)
rf <- tool$run_rf_optimization(field, samples, n_new_samples = 5)
rf$model_performance
sf::st_coordinates(rf$selected_locations)
```

## Interpret the results

- **Design scores describe the placement of sites.** They do not measure map accuracy. Use independent spatial validation to evaluate predictive performance.
- **Random Forest disagreement is a ranking score**, not a calibrated prediction interval. Out-of-bag diagnostics do not replace spatial validation.
- **Version 0.1.0 focuses on verified methods.** It does not train neural networks or interpolate uncertainty rasters. The legacy BDL interface fits a linear model. The [archived README](https://github.com/ccarbajal16/MLSampling/blob/master/.github/archive/README-legacy.md) describes earlier prototypes, not current functionality.

## License and feedback

MLSampling is developed by Carlos Carbajal and released under the [MIT license](https://github.com/ccarbajal16/MLSampling/blob/master/LICENSE.md). To report a problem, [open a GitHub issue](https://github.com/ccarbajal16/MLSampling/issues) with the package version and a minimal example.
