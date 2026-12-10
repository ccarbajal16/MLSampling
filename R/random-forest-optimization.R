# Random Forest Optimization Module for MLSampling
# Implements RF-based feature importance analysis and spatial sampling optimization

#' @title RandomForestOptimization
#'
#' @description
#' Implements Random Forest techniques for spatial sampling optimization,
#' focusing on feature importance analysis and spatial autocorrelation handling.
#'
#' @details
#' The RandomForestOptimization class provides:
#' - Feature importance-based sampling location optimization
#' - Spatial Random Forest implementation with autocorrelation support
#' - Hyperparameter tuning for optimal model performance
#' - Support for both regression and classification tasks
#'
#' @field model Trained Random Forest model
#' @field config Configuration parameters for RF optimization
#' @field importance_cache Cached feature importance results
#'
#' @examples
#' \dontrun{
#' # Initialize RF module
#' rf_opt <- RandomForestOptimization$new()
#'
#' # Fit model and calculate importance
#' rf_opt$fit_model(field_data, existing_samples)
#'
#' # Optimize new locations based on feature importance
#' new_locations <- rf_opt$optimize_locations(
#'   field_data = field_data,
#'   n_new_samples = 20
#' )
#' }
#'
#' @export
RandomForestOptimization <- R6::R6Class("RandomForestOptimization",
  
  public = list(
    
    #' Initialize Random Forest Optimization Module
    #'
    #' @param config Optional configuration list for RF parameters
    #'
    #' @examples
    #' \dontrun{
    #' rf_opt <- RandomForestOptimization$new()
    #' rf_custom <- RandomForestOptimization$new(config = list(ntree = 1000))
    #' }
    initialize = function(config = list()) {
      
      # Set default configuration
      private$config <- private$set_default_config(config)
      
      # Initialize state
      private$model <- NULL
      private$importance_cache <- list()
      
      invisible(self)
    },
    
    #' Fit Random Forest model to spatial data
    #'
    #' @param field_data List containing boundary, covariates, and metadata
    #' @param existing_samples Data frame or sf object with existing samples
    #' @param target_variable Name of target variable to predict
    #' @param perform_tuning Whether to perform hyperparameter tuning
    #'
    #' @return Fitted RF model with performance metrics
    fit_model = function(field_data, 
                         existing_samples, 
                         target_variable = NULL,
                         perform_tuning = FALSE) {
      
      # Validate inputs
      if (is.null(field_data)) {
        stop(RFError("field_data is required for model fitting"))
      }
      
      if (is.null(existing_samples) || nrow(existing_samples) == 0) {
        stop(RFError("existing_samples with data is required for model fitting"))
      }
      
      # Prepare training data
      training_data <- private$prepare_training_data(
        field_data, existing_samples, target_variable
      )
      
      # Perform hyperparameter tuning if requested
      if (perform_tuning) {
        private$config <- private$tune_hyperparameters(training_data)
      }
      
      # Fit Random Forest model
      model_result <- private$fit_rf_model(training_data)
      
      # Store fitted model
      private$model <- model_result$model
      private$training_features <- training_data$features
      private$training_coordinates <- training_data$all_coordinates
      private$importance_cache <- model_result$importance
      
      return(list(
        model = model_result$model,
        performance = model_result$performance,
        importance = model_result$importance,
        config_used = private$config
      ))
    },
    
    #' Optimize sampling locations using Random Forest
    #'
    #' @param field_data List containing boundary, covariates, and metadata
    #' @param n_new_samples Number of new samples to select
    #' @param candidate_points Optional set of candidate points
    #' @param strategy Importance-weighted predictor novelty, between-tree
    #' disagreement, or an equal-rank combination ("importance", "uncertainty",
    #' or "hybrid"). Disagreement is not a calibrated uncertainty interval.
    #'
    #' @return Data frame of optimized sample locations
    optimize_locations = function(field_data, 
                                  n_new_samples, 
                                  candidate_points = NULL,
                                  strategy = "uncertainty") {
      
      if (is.null(private$model)) {
        stop(RFError("Model must be fitted before optimization"))
      }
      
      if (!is.numeric(n_new_samples) || length(n_new_samples) != 1L ||
          !is.finite(n_new_samples) || n_new_samples < 1 ||
          n_new_samples != floor(n_new_samples)) {
        stop(RFError("n_new_samples must be a positive integer"))
      }
      strategy <- match.arg(strategy, c("uncertainty", "importance", "hybrid"))
      if (is.null(candidate_points)) {
        candidate_points <- private$generate_candidates(field_data, n_new_samples)
      }
      coords <- private$coordinate_matrix(candidate_points, field_data)
      features <- private$make_features(coords, field_data)
      if (!identical(names(features), names(private$training_features))) {
        stop(RFError("Candidate covariates must match the fitted Random Forest predictors"))
      }
      keys <- function(x) paste(formatC(x[, 1L], digits = 13, format = "fg"),
                                formatC(x[, 2L], digits = 13, format = "fg"))
      valid <- complete.cases(features) & !duplicated(coords) &
        !keys(coords) %in% keys(private$training_coordinates) &
        rowSums(!is.finite(as.matrix(features))) == 0L
      if (!is.null(field_data$boundary)) {
        boundary <- if (inherits(field_data$boundary, "SpatVector")) sf::st_as_sf(field_data$boundary) else field_data$boundary
        raster_crs <- if (is.null(field_data$covariates)) sf::st_crs(boundary) else sf::st_crs(terra::crs(field_data$covariates))
        candidates_sf <- sf::st_as_sf(data.frame(x = coords[, 1L], y = coords[, 2L]),
                                       coords = c("x", "y"), crs = raster_crs)
        if (!isTRUE(sf::st_crs(candidates_sf) == sf::st_crs(boundary))) {
          candidates_sf <- sf::st_transform(candidates_sf, sf::st_crs(boundary))
        }
        valid <- valid & lengths(sf::st_intersects(candidates_sf, boundary)) > 0L
      }
      if (sum(valid) < n_new_samples) {
        stop(RFError("Not enough unique candidates with complete Random Forest predictors"))
      }
      ix <- which(valid)
      features <- features[ix, , drop = FALSE]
      importance <- uncertainty <- NULL
      if (strategy %in% c("importance", "hybrid")) {
        importance <- private$candidate_novelty(features)
      }
      if (strategy %in% c("uncertainty", "hybrid")) {
        uncertainty <- private$candidate_uncertainty(features)
      }
      chosen <- switch(strategy,
        "importance" = order(importance, decreasing = TRUE),
        "uncertainty" = order(uncertainty, decreasing = TRUE),
        "hybrid" = order(rank(-importance, ties.method = "average") +
                         rank(-uncertainty, ties.method = "average"))
      )
      candidate_points[ix[chosen[seq_len(n_new_samples)]], , drop = FALSE]

    },
    
    #' Get Feature Importance
    #'
    #' @return Data frame of feature importance scores
    get_feature_importance = function() {
      if (is.null(private$model)) {
        stop(RFError("Model must be fitted to get feature importance"))
      }
      return(private$importance_cache)
    }
  ),
  
  private = list(
    
    # Configuration parameters
    config = NULL,
    
    # Fitted model
    model = NULL,
    
    training_features = NULL,
    training_coordinates = NULL,

    # Importance cache
    importance_cache = NULL,
    
    # Set default configuration
    set_default_config = function(user_config) {
      
      default_config <- list(
        # RF parameters
        ntree = 500,
        mtry = NULL, # Default to sqrt(p) for class, p/3 for reg
        nodesize = 5,
        importance = TRUE,
        importance_type = 1L,
        
        # Spatial parameters
        spatial_autocorr = TRUE,
        autocorr_method = "moran",
        
        # Optimization parameters
        n_candidates = 10000,
        tuning_grid = NULL
      )
      
      if (is.null(user_config)) {
        user_config <- list()
      }
      
      modifyList(default_config, user_config)
    },
    
    # Put sf coordinates in the covariate CRS. Unlabelled x/y values are
    # interpreted in that CRS by contract.
    coordinate_matrix = function(points, field_data) {
      if (inherits(points, "sf")) {
        crs <- if (!is.null(field_data$covariates)) {
          sf::st_crs(terra::crs(field_data$covariates))
        } else if (!is.null(field_data$boundary)) {
          sf::st_crs(field_data$boundary)
        } else {
          sf::st_crs(points)
        }
        if (!is.na(crs) && is.na(sf::st_crs(points))) {
          stop(RFError("Sampling points require a coordinate reference system"))
        }
        if (!is.na(crs) && sf::st_crs(points) != crs) {
          points <- sf::st_transform(points, crs)
        }
        if (any(sf::st_geometry_type(points) != "POINT") || any(sf::st_is_empty(points))) {
          stop(RFError("Sampling geometries must be nonempty points"))
        }
        return(sf::st_coordinates(points)[, 1:2, drop = FALSE])
      }
      if (!is.data.frame(points) || !all(c("x", "y") %in% names(points)) ||
          !is.numeric(points$x) || !is.numeric(points$y)) {
        stop(RFError("Sampling points need numeric x and y columns"))
      }
      as.matrix(points[, c("x", "y")])
    },

    make_features = function(coords, field_data) {
      if (any(!is.finite(coords))) {
        stop(RFError("Sampling coordinates must be finite"))
      }
      # Coordinate-only spatial predictors avoid sharing observed outcomes
      # between out-of-bag rows and the trees' training feature matrices.
      spatial <- data.frame(spatial_x = coords[, 1L], spatial_y = coords[, 2L])
      if (is.null(field_data$covariates)) return(spatial)
      features <- as.data.frame(terra::extract(field_data$covariates, coords, method = "bilinear"))
      if (isTRUE(private$config$spatial_autocorr)) features <- cbind(features, spatial)
      names(features) <- make.unique(names(features))
      if (!all(vapply(features, is.numeric, logical(1)))) {
        stop(RFError("Random Forest candidate scoring requires numeric raster covariates"))
      }
      features
    },

    prepare_training_data = function(field_data, existing_samples, target_variable) {
      coords <- private$coordinate_matrix(existing_samples, field_data)
      sample_data <- if (inherits(existing_samples, "sf")) sf::st_drop_geometry(existing_samples) else existing_samples
      sample_data <- sample_data[, !names(sample_data) %in% c("x", "y"), drop = FALSE]
      if (is.null(target_variable)) {
        numeric_cols <- vapply(sample_data, is.numeric, logical(1)) &
          !tolower(names(sample_data)) %in% c("id", "sample_id", "location_id")
        target_variable <- names(sample_data)[numeric_cols][1L]
      }
      if (length(target_variable) != 1L || is.na(target_variable) ||
          !target_variable %in% names(sample_data)) {
        stop(RFError("Specify an available numeric or factor target variable"))
      }
      targets <- sample_data[[target_variable]]
      if (!is.numeric(targets) && !is.factor(targets)) {
        stop(RFError("Random Forest target must be numeric or a factor"))
      }
      features <- private$make_features(coords, field_data)
      ok <- complete.cases(features, targets) & rowSums(!is.finite(as.matrix(features))) == 0L
      if (is.numeric(targets)) ok <- ok & is.finite(targets)
      targets <- targets[ok]
      if (is.factor(targets)) targets <- droplevels(targets)
      if (length(targets) < 2L || length(unique(targets)) < 2L) {
        stop(RFError("Random Forest requires at least two complete observations with differing targets"))
      }
      list(features = features[ok, , drop = FALSE], targets = targets, all_coordinates = coords,
           task_type = if (is.factor(targets)) "classification" else "regression")
    },

    # Tune hyperparameters
    tune_hyperparameters = function(data) {
      # Simple random search or grid search
      # Placeholder for full implementation
      best_config <- private$config
      
      if (data$task_type == "classification") {
        best_config$mtry <- max(1, floor(sqrt(ncol(data$features))))
      } else {
        best_config$mtry <- max(1, floor(ncol(data$features) / 3))
      }
      
      return(best_config)
    },
    
    # Fit RF model
    fit_rf_model = function(data) {
      
      if (!requireNamespace("randomForest", quietly = TRUE)) {
        stop("RFError: randomForest package is required")
      }
      
      # Fit model
      
      # Handle mtry default
      mtry <- private$config$mtry
      if (is.null(mtry)) {
        if (data$task_type == "classification") {
          mtry <- floor(sqrt(ncol(data$features)))
        } else {
          mtry <- floor(ncol(data$features) / 3)
        }
        if (mtry < 1) mtry <- 1
      }
      
      rf_model <- randomForest::randomForest(
        x = data$features,
        y = data$targets,
        ntree = private$config$ntree,
        mtry = mtry,
        nodesize = private$config$nodesize,
        importance = private$config$importance
      )
      
      # Calculate importance
      importance_scores <- randomForest::importance(rf_model, type = if (private$config$importance) private$config$importance_type else 2L)
      importance_df <- data.frame(
        feature = rownames(importance_scores),
        importance = importance_scores[, 1]
      )
      importance_df <- importance_df[order(-importance_df$importance), ]
      
      # Use the stored out-of-bag estimates, not fitted training predictions.
      # These are internal diagnostics, not spatially independent validation.
      if (data$task_type == "classification") {
        error_rate <- unname(utils::tail(rf_model$err.rate[, "OOB"], 1L))
        performance <- list(
          accuracy = if (is.finite(error_rate)) 1 - error_rate else NA_real_,
          validation = "out_of_bag"
        )
      } else {
        mse <- utils::tail(rf_model$mse, 1L)
        r2 <- utils::tail(rf_model$rsq, 1L)
        performance <- list(
          rmse = if (is.finite(mse)) sqrt(mse) else NA_real_,
          r2 = if (is.finite(r2)) r2 else NA_real_,
          validation = "out_of_bag"
        )
      }

      return(list(
        model = rf_model,
        importance = importance_df,
        performance = performance
      ))
    },
    
    # Use the field boundary for drawing, then express coordinates in the
    # raster CRS so extraction and returned numeric coordinates agree.
    generate_candidates = function(field_data, n_new_samples) {
      if (is.null(field_data$boundary)) {
        stop(RFError("Boundary required to generate candidates"))
      }
      boundary <- if (inherits(field_data$boundary, "SpatVector")) field_data$boundary else terra::vect(field_data$boundary)
      points <- terra::spatSample(boundary, size = max(n_new_samples, private$config$n_candidates), method = "random")
      if (!is.null(field_data$covariates) && !identical(terra::crs(points), terra::crs(field_data$covariates))) {
        points <- terra::project(points, terra::crs(field_data$covariates))
      }
      coords <- terra::crds(points)
      data.frame(x = coords[, 1L], y = coords[, 2L])
    },

    # Weighted standardized departure from the observed predictor profile;
    # this is a transparent novelty heuristic, not prediction error.
    candidate_novelty = function(features) {
      center <- vapply(private$training_features, stats::median, numeric(1))
      spread <- vapply(private$training_features, stats::sd, numeric(1))
      weights <- private$importance_cache$importance[match(names(features), private$importance_cache$feature)]
      weights[!is.finite(weights) | weights < 0 | !is.finite(spread) | spread <= 0] <- 0
      keep <- weights > 0
      if (!any(keep)) {
        stop(RFError("Importance ranking needs at least one variable with positive importance and variation; try the uncertainty strategy"))
      }
      scaled <- abs(sweep(sweep(as.matrix(features[, keep, drop = FALSE]), 2L, center[keep]), 2L, spread[keep], "/"))
      as.vector(scaled %*% (weights[keep] / sum(weights[keep])))
    },

    # Tree disagreement is a ranking heuristic, not a calibrated interval.
    candidate_uncertainty = function(features) {
      if (identical(private$model$type, "classification")) {
        votes <- stats::predict(private$model, features, type = "prob")
        return(1 - apply(votes, 1L, max))
      }
      if (private$model$ntree < 2L) stop(RFError("Tree disagreement requires at least two trees"))
      tree_predictions <- stats::predict(private$model, features, predict.all = TRUE)$individual
      apply(tree_predictions, 1L, stats::sd)
    }
  )
)
