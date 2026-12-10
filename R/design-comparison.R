# Design Comparison Framework for MLSampling
# Implements metrics and statistical testing for comparing sampling designs

#' @title DesignComparison
#'
#' @description
#' Provides tools for comparing different sampling designs based on coverage,
#' efficiency, and spatial representativeness.
#'
#' @details
#' The DesignComparison class implements:
#' - Comparison metrics: Coverage (MSSD), Efficiency, Representativeness
#' - Statistical testing: Wilcoxon rank-sum test, t-test
#' - Spatial cross-validation for design assessment
#'
#' @export
DesignComparison <- R6::R6Class("DesignComparison",
  
  public = list(
    
    #' Initialize Design Comparison Framework
    #'
    #' @param config Optional configuration list
    initialize = function(config = list()) {
      private$config <- private$set_default_config(config)
      invisible(self)
    },
    
    #' Compare Multiple Designs
    #'
    #' @param designs List of sf objects representing different sampling designs
    #' @param field_data Field data (SpatRaster or list with boundary/covariates)
    #' @param true_values Optional raster of true values for validation (if available)
    #'
    #' @return List containing comparison results and metrics
    compare_designs = function(designs, field_data, true_values = NULL) {
      
      if (!is.list(designs) || length(designs) == 0) {
        stop("designs must be a non-empty list of sf objects")
      }
      
      results <- list()
      metrics_df <- data.frame()
      
      for (name in names(designs)) {
        design <- designs[[name]]
        metrics <- private$calculate_metrics(design, field_data, true_values)
        metrics$design <- name
        metrics_df <- rbind(metrics_df, as.data.frame(metrics))
        results[[name]] <- metrics
      }
      
      return(list(
        metrics_summary = metrics_df,
        detailed_results = results
      ))
    },
    
    #' Perform Statistical Test Between Two Designs
    #'
    #' @param design1_metrics Vector of metric values for design 1
    #' @param design2_metrics Vector of metric values for design 2
    #' @param test_type "wilcoxon" or "t-test"
    #'
    #' @return Test result (htest object)
    perform_statistical_test = function(design1_metrics, design2_metrics, test_type = "wilcoxon") {
      
      if (test_type == "wilcoxon") {
        return(wilcox.test(design1_metrics, design2_metrics))
      } else if (test_type == "t-test") {
        return(t.test(design1_metrics, design2_metrics))
      } else {
        stop("Unknown test type")
      }
    },
    
    #' Spatial Cross-Validation for Design Assessment
    #'
    #' @param design sf object of sampling locations
    #' @param field_data Field data
    #' @param k Number of folds
    #'
    #' @return CV performance metrics
    cross_validate_design = function(design, field_data, k = 5) {
      # This would typically involve:
      # 1. Splitting the design into K folds
      # 2. Training a model (e.g., Kriging or RF) on K-1 folds
      # 3. Predicting on the Kth fold
      # 4. Calculating RMSE/MAE
      
      # For this implementation, we'll calculate the average nearest neighbor distance
      # within folds as a proxy for spatial spread consistency
      
      coords <- sf::st_coordinates(design)
      n <- nrow(coords)
      
      # Simple random CV for demonstration
      folds <- sample(rep(1:k, length.out = n))
      
      cv_metrics <- numeric(k)
      
      for (i in 1:k) {
        test_idx <- which(folds == i)
        train_idx <- which(folds != i)
        
        # Calculate coverage of training set (MSSD)
        train_coords <- coords[train_idx, , drop = FALSE]
        
        # Calculate Mean Squared Shortest Distance (MSSD) for training set
        # This measures how well the training set covers the area
        # Using a simple approximation based on nearest neighbors
        if (nrow(train_coords) > 1) {
          dists <- as.matrix(dist(train_coords))
          diag(dists) <- Inf
          min_dists <- apply(dists, 1, min)
          cv_metrics[i] <- mean(min_dists^2)
        } else {
          cv_metrics[i] <- NA
        }
      }
      
      return(list(
        mean_metric = mean(cv_metrics, na.rm = TRUE),
        fold_metrics = cv_metrics
      ))
    }
  ),
  
  private = list(
    
    config = NULL,
    
    set_default_config = function(user_config) {
      default <- list(
        metric_types = c("coverage", "representativeness")
      )
      
      if (is.null(user_config)) {
        user_config <- list()
      }
      
      modifyList(default, user_config)
    },
    
    calculate_metrics = function(design, field_data, true_values = NULL) {
      if (!is.null(true_values)) {
        stop(ValidationError("External accuracy validation is not implemented by compare_designs()"))
      }
      boundary <- field_data$boundary
      if (inherits(boundary, "SpatVector")) boundary <- sf::st_as_sf(boundary)
      points <- if (is.null(boundary)) design else spatial_sampling_points(design, boundary)
      if (!inherits(points, "sf") || !nrow(points) || is.na(sf::st_crs(points))) {
        stop(SpatialError("Design requires nonempty points with a known coordinate reference system"))
      }
      mssd <- NA_real_
      reference <- NULL
      if (!is.null(boundary)) {
        grid <- terra::spatSample(terra::vect(boundary), size = 1000, method = "regular")
        reference <- sf::st_as_sf(grid)
        if (nrow(reference)) {
          nearest <- sf::st_nearest_feature(reference, points)
          distances <- sf::st_distance(reference, points[nearest, , drop = FALSE], by_element = TRUE)
          mssd <- mean(as.numeric(units::set_units(distances, "m", mode = "standard"))^2)
        }
      }

      feature_ks_mean <- NA_real_
      raster <- field_data$covariates
      if (!is.null(raster)) {
        raster_crs <- sf::st_crs(terra::crs(raster))
        point_xy <- sf::st_coordinates(sf::st_transform(points, raster_crs))[, 1:2, drop = FALSE]
        samples <- terra::extract(raster, point_xy)
        if (!is.null(reference) && nrow(reference)) {
          ref_xy <- sf::st_coordinates(sf::st_transform(reference, raster_crs))[, 1:2, drop = FALSE]
          reference_values <- terra::extract(raster, ref_xy)
        } else {
          reference_values <- terra::spatSample(raster, size = 1000, method = "regular", na.rm = TRUE)
        }
        # Compare empirical distribution shapes without implying the samples
        # are independent or reporting a hypothesis-test p value.
        disparities <- vapply(seq_len(ncol(samples)), function(i) {
          x <- samples[[i]]
          y <- reference_values[[i]]
          if (!is.numeric(x) || !is.numeric(y)) return(NA_real_)
          x <- x[is.finite(x)]
          y <- y[is.finite(y)]
          if (!length(x) || !length(y)) return(NA_real_)
          support <- sort(unique(c(x, y)))
          max(abs(stats::ecdf(x)(support) - stats::ecdf(y)(support)))
        }, numeric(1))
        if (any(is.finite(disparities))) feature_ks_mean <- mean(disparities[is.finite(disparities)])
      }

      list(mssd = mssd, feature_ks_mean = feature_ks_mean)
    }
  )
)

recommend_spatial_design <- function(metrics) {
  errors <- metrics$mssd
  labels <- as.character(metrics$design)
  valid <- is.finite(errors) & errors >= 0
  preferred <- NA_character_
  tied_methods <- character()
  # Comparing only one finite result cannot justify selecting it over another.
  if (length(errors) >= 2L && all(valid)) {
    best <- min(errors)
    tolerance <- sqrt(.Machine$double.eps) * max(1, abs(best))
    tied_methods <- labels[abs(errors - best) <= tolerance]
    if (length(tied_methods) == 1L) preferred <- tied_methods
  }
  list(best_method = preferred, tied_methods = if (length(tied_methods) > 1L) tied_methods else character(),
       basis = "Minimum measured mean squared reference-to-nearest-site distance (square metres)")
}
