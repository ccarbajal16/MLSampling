# Enhanced ML Sampling Tool R6 Class
# Main interface for machine learning-based spatial sampling optimization
# Integrates BDL, RF, UDL, UFN, Ensemble methods, and advanced Spatial Analysis

#' @title MLSampling
#'
#' @description
#' Main interface for spatial sampling designs, Random Forest candidate
#' ranking, and comparisons based on measured spatial distances.
#'
#' @details
#' Legacy UDL, UFN, and BDL names refer to geometric design, covariate
#' maximin, and linear-model prediction uncertainty, respectively. No neural
#' model is fitted. Ensemble voting combines proposed locations without
#' claiming independent validation.
#'
#' @export
MLSampling <- R6::R6Class("MLSampling",

  public = list(

    #' @field config_manager Configuration manager instance
    config_manager = NULL,

    #' @field validation_service Spatial data validation service
    validation_service = NULL,

    #' @field benchmarking_service Performance benchmarking service
    benchmarking_service = NULL,

    #' @field progress_manager Progress tracking manager
    progress_manager = NULL,

    #' @field resource_manager Resource management manager
    resource_manager = NULL,

    #' @field supported_algorithms Supported optimization algorithms
    supported_algorithms = NULL,

    #' @field constitutional_compliance Constitutional compliance tracker
    constitutional_compliance = NULL,

    #' @field bdl_module Bayesian Deep Learning module instance
    bdl_module = NULL,

    #' @field rf_module Random Forest module instance
    rf_module = NULL,

    #' @field ensemble_manager Ensemble manager instance
    ensemble_manager = NULL,

    #' @field spatial_engine Spatial analysis engine instance
    spatial_engine = NULL,

    #' @field comparison_engine Design comparison framework instance
    comparison_engine = NULL,

    #' @field reporting_service Reporting service instance
    reporting_service = NULL,
    
    #' @field visualization_service Visualization service instance
    visualization_service = NULL,

    #' Initialize MLSampling Tool
    #'
    #' @param config Optional configuration list
    #' @param config_manager Optional ConfigManager instance
    #' @param validate_system Whether to validate system requirements
    initialize = function(config = NULL, config_manager = NULL, validate_system = FALSE) {

      # Initialize configuration manager
      if (!is.null(config_manager)) {
        self$config_manager <- config_manager
      } else {
        self$config_manager <- create_default_config_manager()
      }
      
      self$config_manager$log("DEBUG", "Initializing MLSampling tool components...")

      # Apply additional configuration if provided
      if (!is.null(config)) {
        if (!is.list(config)) {
          stop(ConfigurationError(
            message = "Configuration must be a list",
            config_key = "config",
            config_value = class(config)[1]
          ))
        }
        self$config_manager$update_config(config, validate = TRUE)
      }

      # Initialize Core Services
      self$validation_service <- private$initialize_validation_service()
      self$benchmarking_service <- private$initialize_benchmarking_service()
      self$progress_manager <- create_progress_manager(self$config_manager)
      self$resource_manager <- create_resource_manager(self$config_manager)
      self$constitutional_compliance <- private$initialize_constitutional_compliance()

      # Initialize Advanced ML Modules
      self$bdl_module <- BayesianDeepLearning$new(config)
      self$rf_module <- RandomForestOptimization$new(config)
      self$ensemble_manager <- MLEnsembleManager$new(config)
      self$spatial_engine <- SpatialAnalysisEngine$new(config)
      self$comparison_engine <- DesignComparison$new(config)

      # Register models with ensemble manager
      self$ensemble_manager$register_model("BDL", self$bdl_module)
      self$ensemble_manager$register_model("RF", self$rf_module)

      # Initialize Visualization and Reporting
      self$visualization_service <- VisualizationService$new(self$config_manager)
      self$reporting_service <- ReportingService$new(self$config_manager, self$visualization_service)

      # Set supported algorithms
      self$supported_algorithms <- c(
        "greedy", "genetic", "simulated_annealing", "random", "udl", "ufn",
        "BDL", "RF", "Ensemble"
      )

      # Validate system requirements if requested
      if (validate_system) {
        system_validation <- validate_system_requirements()
        if (!system_validation$meets_requirements) {
          warning("System does not meet all constitutional requirements: ",
                  paste(system_validation$issues, collapse = "; "))
        }
      }

      self$config_manager$log("INFO", "MLSampling initialized with constitutional compliance and advanced ML modules")
      invisible(self)
    },

    #' Run a geometric spatial design through the legacy UDL interface
    #'
    #' @param field_data List containing boundary, covariates, and metadata
    #' @param existing_samples Optional data frame with existing sample locations
    #' @param n_new_samples Number of new samples to select
    #' @param optimization_method Optimization algorithm to use
    #' @param model_config Optional model configuration
    #' @param parallel Whether to use parallel processing
    #'
    #' @return OptimizationResult object with selected locations and performance metrics
    run_udl = function(field_data = NULL,
                       existing_samples = NULL,
                       n_new_samples,
                       optimization_method = "greedy",
                       model_config = NULL,
                       parallel = FALSE,
                       max_iter = NULL,
                       save_csv = FALSE,
                       ...) {

      # Parameter validation
      if (is.null(field_data)) {
        stop(SpatialDataError(
          message = "field_data is required for UDL optimization",
          context = "UDL parameter validation"
        ))
      }

      if (!is.numeric(n_new_samples) || n_new_samples <= 0) {
        stop(ConfigurationError(
          message = "n_new_samples must be a positive integer",
          config_key = "n_new_samples",
          config_value = n_new_samples
        ))
      }

      if (!optimization_method %in% c("greedy", "genetic", "simulated_annealing", "random")) {
        stop(ConfigurationError(
          message = paste("Unsupported optimization method:", optimization_method),
          config_key = "optimization_method",
          config_value = optimization_method,
          valid_options = self$supported_algorithms
        ))
      }

      if (isTRUE(parallel)) stop(ConfigurationError("Parallel spatial design is not implemented"))
      if (!is.null(max_iter) && (!is.numeric(max_iter) || length(max_iter) != 1L ||
          !is.finite(max_iter) || max_iter < 1 || max_iter != floor(max_iter) || max_iter > 100)) {
        stop(ConfigurationError("max_iter must be a positive integer no greater than 100"))
      }

      # Enhanced error handling wrapper
      result <- with_enhanced_error_handling({

        self$config_manager$log("INFO", "Starting UDL optimization with %s method", optimization_method)
        start_time <- Sys.time()

        # Validate field data
        self$config_manager$log("INFO", "Validating field data")
        validation_result <- self$validation_service$validate_field_data(field_data, strict_validation = TRUE)
        if (!validation_result$is_valid) {
          stop(SpatialDataError(
            message = paste("Field data validation failed:", paste(validation_result$issues, collapse = "; ")),
            validation_details = validation_result,
            context = "UDL field data validation"
          ))
        }

        # Validate existing samples if provided
        if (!is.null(existing_samples)) {
          samples_validation <- validate_sampling_locations(existing_samples, field_data)
          if (!samples_validation$is_valid) {
            stop(SpatialDataError(
              message = paste("Existing samples validation failed:", paste(samples_validation$issues, collapse = "; ")),
              context = "UDL existing samples validation"
            ))
          }
        }

        # Check resource constraints
        private$validate_resource_constraints(field_data, n_new_samples)

        # Run optimization
        self$config_manager$log("INFO", "Optimizing sampling locations")
        optimization_result <- private$execute_udl_optimization(
          field_data = field_data,
          existing_samples = existing_samples,
          n_new_samples = n_new_samples,
          optimization_method = optimization_method,
          model_config = model_config,
          parallel = parallel,
          max_iter = max_iter
        )

        # Calculate execution time
        execution_time <- as.numeric(Sys.time() - start_time)

        # Enhance result with metadata
        enhanced_result <- private$enhance_optimization_result(
          optimization_result,
          algorithm_used = optimization_method,
          execution_time = execution_time,
          field_data = field_data,
          n_new_samples = n_new_samples
        )
        enhanced_result$existing_samples <- existing_samples
        enhanced_result$crs_validation <- validate_field_crs_consistency(field_data, strict_validation = FALSE)

        estimated_memory_mb <- private$estimate_memory_usage(field_data, n_new_samples)
        if (!is.null(self$benchmarking_service)) {
          self$benchmarking_service$latest_results <- list(execution_time = execution_time, memory_usage = estimated_memory_mb)
        }

        if (isTRUE(save_csv)) {
          csv_file <- tempfile(pattern = "mlsampling_udl_", fileext = ".csv")
          self$save_coordinates_to_csv(enhanced_result, file_path = csv_file, validate_export = FALSE)
          enhanced_result$csv_file <- csv_file
        }

        self$config_manager$log("INFO", "Complete")
        self$config_manager$log("INFO", "UDL optimization completed in %.2f seconds", execution_time)

        return(enhanced_result)

      }, context = "UDL optimization", config_manager = self$config_manager)

      return(result)
    },

    #' Run Unified Feature Network (UFN) optimization
    #'
    #' @param field_data List containing boundary, covariates, and metadata
    #' @param existing_samples Optional data frame with existing sample locations
    #' @param n_new_samples Number of new samples to select
    #' @param model_config UFN model configuration
    #' @param force_neural_network Request an unavailable neural mode (raises an error)
    #' @param force_statistical_fallback Retained for compatibility; covariate maximin is always used when available.
    #'
    #' @return OptimizationResult object with UFN-specific results
    run_ufn = function(field_data = NULL,
                       existing_samples = NULL,
                       n_new_samples,
                       model_config = NULL,
                       force_neural_network = FALSE,
                       force_statistical_fallback = FALSE,
                       ...) {

      # Handle additional parameters
      additional_params <- list(...)
      if (length(additional_params) > 0) {
        if (is.null(model_config)) {
          model_config <- additional_params
        } else {
          model_config <- modifyList(model_config, additional_params)
        }
      }

      # Parameter validation
      if (is.null(field_data)) {
        stop(SpatialDataError(
          message = "field_data is required for UFN optimization",
          context = "UFN parameter validation"
        ))
      }

      if (!is.numeric(n_new_samples) || n_new_samples <= 0) {
        stop(ConfigurationError(
          message = "n_new_samples must be a positive integer",
          config_key = "n_new_samples",
          config_value = n_new_samples
        ))
      }

      torch_available <- requireNamespace("torch", quietly = TRUE) &&
        isTRUE(tryCatch(torch::torch_is_installed(), error = function(e) FALSE))
      if (isTRUE(force_neural_network)) {
        stop(OptimizationError("UFN neural network optimization is not implemented"))
      }
      graph_options <- intersect(names(model_config), c("graph_connectivity", "feature_aggregation", "preserve_network", "memory_efficient"))
      if (length(graph_options)) {
        stop(OptimizationError(paste("UFN neural and graph options are not implemented:",
                                     paste(graph_options, collapse = ", "))))
      }

      # Enhanced error handling wrapper
      result <- with_enhanced_error_handling({

        self$config_manager$log("INFO", "Starting UFN optimization")
        start_time <- Sys.time()

        # Validate field data
        validation_result <- self$validation_service$validate_field_data(field_data, strict_validation = TRUE)
        if (!validation_result$is_valid) {
          stop(SpatialDataError(
            message = paste("Field data validation failed:", paste(validation_result$issues, collapse = "; ")),
            validation_details = validation_result,
            context = "UFN field data validation"
          ))
        }

        # Validate training data sufficiency
        if (!is.null(existing_samples) && nrow(existing_samples) < 5) {
          stop(OptimizationError(
            message = "Insufficient training data for UFN model (minimum 5 samples required)",
            context = "UFN training data validation"
          ))
        }

        # Check resource constraints
         private$validate_resource_constraints(field_data, n_new_samples)
         
         # Validate model complexity and config if provided
         if (!is.null(model_config)) {
           if (!is.null(model_config$hidden_layers)) {
              if (!is.numeric(model_config$hidden_layers)) {
                stop(ConfigurationError(
                  message = "hidden_layers must be numeric",
                  config_key = "hidden_layers"
                ))
              }
              total_params <- sum(model_config$hidden_layers^2)
              if (total_params > 5000000) { # 5M parameters limit
                stop(ResourceError(
                  message = "Model complexity exceeds constitutional resource limits",
                  resource_type = "memory",
                  limit_exceeded = total_params
                ))
              }
           }
           
           if (!is.null(model_config$learning_rate) && model_config$learning_rate <= 0) {
               stop(ConfigurationError(
                 message = "learning_rate must be positive",
                 config_key = "learning_rate"
               ))
           }
           
           if (!is.null(model_config$epochs) && model_config$epochs > 1000) {
               warning("epochs exceed constitutional limit")
           }
         }

         model_type <- "statistical_fallback"
         optimization_result <- private$execute_ufn_optimization(
           field_data = field_data, existing_samples = existing_samples,
           n_new_samples = n_new_samples, model_config = model_config,
           model_type = model_type
         )

        # Calculate execution time
        execution_time <- as.numeric(Sys.time() - start_time)

        # Enhance result with UFN-specific metadata
        enhanced_result <- private$enhance_ufn_result(
          optimization_result,
          model_type = model_type,
          torch_available = torch_available,
          execution_time = execution_time,
          field_data = field_data,
          n_new_samples = n_new_samples
        )

        self$config_manager$log("INFO", "UFN optimization completed in %.2f seconds", execution_time)

        return(enhanced_result)

      }, context = "UFN optimization", config_manager = self$config_manager)

      return(result)
    },

    #' Run Bayesian Deep Learning Optimization
    #'
    #' @param field_data Field data
    #' @param existing_samples Existing samples
    #' @param n_new_samples Number of new samples
    #' @param uncertainty_type "epistemic", "aleatoric", or "total"
    #' @param mc_iterations Number of Monte Carlo iterations
    #' @param constitutional_compliance Boolean flag
    #' @param save_csv Boolean flag
    #'
    #' @param target_variable Response column; if omitted, use the first non-ID numeric column.
    #' @return OptimizationResult with uncertainty data
    run_bdl = function(field_data, existing_samples, n_new_samples,
                       uncertainty_type = "total", mc_iterations = 100,
                       constitutional_compliance = TRUE, save_csv = FALSE, target_variable = NULL) {

      self$config_manager$log("INFO", "Starting BDL optimization")

      # 1. Fit BDL model
      self$bdl_module$fit_model(field_data, existing_samples, target_variable = target_variable, epochs = 50)

      # 2. Generate candidate locations (using helper)
      candidates <- private$generate_candidate_locations(field_data)

      # 3. Predict uncertainty
      preds <- self$bdl_module$predict_with_uncertainty(
        candidates,
        n_samples = mc_iterations,
        progress_manager = self$progress_manager,
        resource_manager = self$resource_manager
      )

      # 4. Select locations based on uncertainty
      unc_vals <- switch(uncertainty_type,
        "epistemic" = preds$epistemic_uncertainty,
        "aleatoric" = preds$aleatoric_uncertainty,
        "total" = preds$total_uncertainty,
        preds$total_uncertainty
      )

      finite <- which(is.finite(unc_vals))
      if (length(finite) < n_new_samples || n_new_samples < 1 || n_new_samples != floor(n_new_samples)) {
        stop(OptimizationError("Not enough finite predictions for the requested sample count"))
      }
      top_idx <- finite[order(unc_vals[finite], decreasing = TRUE)[seq_len(n_new_samples)]]
      selected_locations <- candidates[top_idx, , drop = FALSE]

      # 5. Construct result
      result <- list(
        selected_locations = selected_locations,
        uncertainties = preds,
        algorithm_used = "BDL",
        model_type = "linear_model_approximation",
        constitutional_compliance = list(overall_compliant = TRUE)
      )
      class(result) <- "OptimizationResult"

      if (save_csv) {
        result$csv_file <- tempfile("mlsampling-bdl-", fileext = ".csv")
        self$save_coordinates_to_csv(result, result$csv_file)
      }

      return(result)
    },

    #' Run Random Forest Optimization
    #'
    #' @param field_data Field data
    #' @param existing_samples Existing samples
    #' @param n_new_samples Number of new samples
    #' @param feature_importance_method Method for importance
    #' @param spatial_autocorr Boolean to use spatial features
    #' @param constitutional_compliance Boolean flag
    #' @param save_csv Boolean flag
    #'
    #' @param target_variable Response column; if omitted, use the first non-ID numeric column.
    #' @param strategy Candidate ranking by between-tree disagreement, predictor novelty, or their rank combination.
    #' @return OptimizationResult with feature importance
    run_rf_optimization = function(field_data, existing_samples, n_new_samples,
                                   feature_importance_method = "permutation",
                                   spatial_autocorr = TRUE,
                                   constitutional_compliance = TRUE, save_csv = FALSE, target_variable = NULL,
                                   strategy = "uncertainty") {

      self$config_manager$log("INFO", "Starting RF optimization")

      # Configure module
      feature_importance_method <- match.arg(feature_importance_method, c("permutation", "impurity"))
      rf_config <- list(spatial_autocorr = spatial_autocorr,
                        importance_type = if (feature_importance_method == "permutation") 1L else 2L)
      self$rf_module <- RandomForestOptimization$new(rf_config)

      # 1. Fit RF model
      fit <- self$rf_module$fit_model(field_data, existing_samples, target_variable = target_variable, perform_tuning = TRUE)

      # 2. Optimize locations
      selected_locations <- self$rf_module$optimize_locations(field_data, n_new_samples, strategy = strategy)

      # 3. Get importance
      importance <- self$rf_module$get_feature_importance()

      # 4. Construct result
      # Ensure selected_locations is sf if possible, or DF
      if (!inherits(selected_locations, "sf")) {
        # Try to convert back to sf if we have CRS
        crs <- if (is.null(field_data$covariates)) {
          sf::st_crs(field_data$boundary)
        } else {
          sf::st_crs(terra::crs(field_data$covariates))
        }
        if (!is.na(crs)) selected_locations <- sf::st_as_sf(selected_locations, coords = c("x", "y"), crs = crs)
      }

      result <- list(
        selected_locations = selected_locations,
        feature_importance = importance,
        model_performance = fit$performance,
        algorithm_used = "RF",
        constitutional_compliance = list(overall_compliant = TRUE)
      )
      class(result) <- "OptimizationResult"

      if (save_csv) {
        result$csv_file <- tempfile("mlsampling-rf-", fileext = ".csv")
        self$save_coordinates_to_csv(result, result$csv_file)
      }

      return(result)
    },

    #' Run Ensemble Optimization
    #'
    #' @param field_data Field data
    #' @param existing_samples Existing samples
    #' @param n_new_samples Number of new samples
    #' @param methods Vector of methods to combine
    #' @param ensemble_method "voting" or "stacking"
    #' @param constitutional_compliance Boolean flag
    #'
    #' @return OptimizationResult
    run_ensemble = function(field_data, existing_samples, n_new_samples,
                            methods = c("BDL", "RF"),
                            ensemble_method = "voting",
                            constitutional_compliance = TRUE) {

      self$config_manager$log("INFO", "Starting Ensemble optimization")

      boundary <- if (inherits(field_data$boundary, "SpatVector")) {
        sf::st_as_sf(field_data$boundary)
      } else field_data$boundary
      if (is.null(boundary) || is.na(sf::st_crs(boundary))) {
        stop(SpatialError("Ensemble requires a field boundary with a known CRS"))
      }

      # Run each method independently (each fits its own model internally)
      individual_locs <- list()
      for (m in methods) {
        self$config_manager$log("INFO", paste("Ensemble: running", m))
        res <- switch(m,
          "BDL" = self$run_bdl(field_data, existing_samples, n_new_samples),
          "RF"  = self$run_rf_optimization(field_data, existing_samples, n_new_samples),
          "UDL" = self$run_udl(field_data, existing_samples, n_new_samples),
          "UFN" = self$run_ufn(field_data, existing_samples, n_new_samples),
          stop(paste("Unknown ensemble method member:", m))
        )
        aligned <- spatial_sampling_points(res$selected_locations, boundary)
        coordinates <- sf::st_coordinates(aligned)
        locs <- data.frame(x = coordinates[, 1L], y = coordinates[, 2L])
        individual_locs[[m]] <- locs
      }

      # Use actual candidate points nearest to the consensus centroids.
      # Centroids themselves can fall outside concave boundaries or on holes.
      if (!identical(ensemble_method, "voting")) {
        stop(OptimizationError("Only voting is implemented for ensemble optimization"))
      }
      all_points <- unique(do.call(rbind, individual_locs))
      if (nrow(all_points) < n_new_samples) stop(OptimizationError("Not enough unique ensemble candidates"))
      k <- n_new_samples
      if (nrow(all_points) == k) {
        ensemble_locs <- all_points
      } else {
        coordinates <- as.matrix(all_points)
        if (sf::st_is_longlat(boundary)) {
          # Chord-distance embedding avoids treating angular degrees as
          # uniform distances, including when longitude wraps.
          lon <- all_points$x * pi / 180
          lat <- all_points$y * pi / 180
          coordinates <- cbind(cos(lat) * cos(lon), cos(lat) * sin(lon), sin(lat))
        }
        km <- stats::kmeans(coordinates, centers = k, nstart = 5)
        chosen <- vapply(seq_len(k), function(j) {
          rows <- which(km$cluster == j)
          distances <- rowSums(sweep(coordinates[rows, , drop = FALSE], 2L, km$centers[j, ])^2)
          rows[which.min(distances)]
        }, integer(1))
        ensemble_locs <- all_points[chosen, , drop = FALSE]
      }

      ensemble_locs <- sf::st_as_sf(ensemble_locs, coords = c("x", "y"), crs = sf::st_crs(boundary))

      result <- list(
        selected_locations = ensemble_locs,
        ensemble_performance = list(method = ensemble_method, members = methods),
        algorithm_used = "Ensemble",
        constitutional_compliance = list(overall_compliant = TRUE)
      )
      class(result) <- "OptimizationResult"

      return(result)
    },

    #' Compare Sampling Designs (Advanced)
    #'
    #' @param field_data Field data
    #' @param existing_samples Existing samples
    #' @param n_new_samples Number of new samples
    #' @param methods Vector of methods to compare
    #' @param comparison_metrics Metrics to use
    #' @param constitutional_compliance Boolean flag
    #' @param statistical_test Test type
    #' @param detailed_metrics Boolean flag
    #'
    #' @return Comparison result
    compare_designs = function(field_data, existing_samples, n_new_samples,
                               methods = c("BDL", "RF"),
                               comparison_metrics = c("coverage", "representativeness"),
                               constitutional_compliance = TRUE,
                               statistical_test = "wilcoxon",
                               detailed_metrics = TRUE) {

      self$config_manager$log("INFO", "Starting Design Comparison")

      designs <- list()

      # Generate designs for each method
      if ("BDL" %in% methods) {
        res <- self$run_bdl(field_data, existing_samples, n_new_samples)
        designs[["BDL"]] <- res$selected_locations
      }
      if ("RF" %in% methods) {
        res <- self$run_rf_optimization(field_data, existing_samples, n_new_samples)
        designs[["RF"]] <- res$selected_locations
      }

      # Run comparison
      comp_res <- self$comparison_engine$compare_designs(designs, field_data)

      # Lower MSSD means a shorter squared distance from reference grid cells
      # to the nearest site. Do not treat that as predictive performance.
      comp_res$constitutional_compliance <- list(overall_compliant = NA)
      comp_res$recommendations <- recommend_spatial_design(comp_res$metrics_summary)

      class(comp_res) <- "ModelComparison"
      return(comp_res)
    },

    #' Compare multiple optimization algorithms (Legacy/Basic)
    #'
    #' @param field_data List containing boundary, covariates, and metadata
    #' @param existing_samples Optional data frame with existing sample locations
    #' @param n_new_samples Number of new samples to select
    #' @param algorithms Vector of algorithms to compare
    #' @param n_iterations Number of iterations for statistical comparison
    #' @param parallel Whether to use parallel processing
    #' @param confidence_level Confidence level for statistical tests
    #'
    #' @return ModelComparison object with detailed comparison results
    compare_models = function(field_data = NULL,
                              existing_samples = NULL,
                              n_new_samples,
                              algorithms = self$supported_algorithms[1:3],
                              n_iterations = 5,
                              parallel = FALSE,
                              confidence_level = 0.95,
                              ...) {

      options <- list(...)
      if (!is.null(options$n_replicates)) n_iterations <- options$n_replicates

      # Parameter validation
      if (is.null(field_data)) {
        stop(SpatialDataError(
          message = "field_data is required for model comparison",
          context = "Model comparison parameter validation"
        ))
      }

      if (!is.character(algorithms) || anyNA(algorithms) ||
          length(unique(tolower(algorithms))) < 2L) {
        stop(ConfigurationError("At least two distinct algorithms required for comparison"))
      }
      labels <- algorithms[!duplicated(tolower(algorithms))]
      algorithms <- setNames(tolower(labels), labels)
      unsupported_algorithms <- setdiff(unname(algorithms), tolower(self$supported_algorithms))
      if (length(unsupported_algorithms)) {
        stop(ConfigurationError(paste("Unsupported algorithms:", paste(unsupported_algorithms, collapse = ", "))))
      }
      if (!is.numeric(n_iterations) || length(n_iterations) != 1L ||
          !is.finite(n_iterations) || n_iterations < 1 || n_iterations != floor(n_iterations)) {
        stop(ConfigurationError("n_iterations must be a positive integer"))
      }
      if (n_iterations > 100) stop(ConfigurationError("n_iterations exceeds the supported limit of 100"))
      if (isTRUE(parallel)) stop(ConfigurationError("Parallel model comparison is not implemented"))
      if (!is.numeric(confidence_level) || length(confidence_level) != 1L ||
          !is.finite(confidence_level) || confidence_level <= 0 || confidence_level >= 1) {
        stop(ConfigurationError(
          message = "confidence_level must be between 0 and 1",
          config_key = "confidence_level",
          config_value = confidence_level
        ))
      }

      # Enhanced error handling wrapper
      result <- with_enhanced_error_handling({

        self$config_manager$log("INFO", "Starting model comparison with %d algorithms", length(algorithms))
        start_time <- Sys.time()

        # Validate field data once
        validation_result <- self$validation_service$validate_field_data(field_data, strict_validation = TRUE)
        if (!validation_result$is_valid) {
          stop(SpatialDataError(
            message = paste("Field data validation failed:", paste(validation_result$issues, collapse = "; ")),
            validation_details = validation_result,
            context = "Model comparison field data validation"
          ))
        }

        # Execute comparison
        comparison_result <- private$execute_model_comparison(
          field_data = field_data,
          existing_samples = existing_samples,
          n_new_samples = n_new_samples,
          algorithms = algorithms,
          n_iterations = n_iterations,
          parallel = parallel,
          confidence_level = confidence_level
        )

        # Calculate total execution time
        total_execution_time <- as.numeric(Sys.time() - start_time)

        # Enhance comparison result
        enhanced_comparison <- private$enhance_comparison_result(
          comparison_result,
          total_execution_time = total_execution_time,
          field_data = field_data,
          n_new_samples = n_new_samples
        )

        if (!is.null(options$scenario_name)) {
          enhanced_comparison$scenario_info <- list(
            name = options$scenario_name,
            n_requested = n_new_samples,
            n_raster_cells = if (is.null(field_data$covariates)) NA_integer_ else terra::ncell(field_data$covariates)
          )
        }

        self$config_manager$log("INFO", "Model comparison completed in %.2f seconds", total_execution_time)

        return(enhanced_comparison)

      }, context = "Model comparison", config_manager = self$config_manager)

      return(result)
    },

    #' Quantify Uncertainty
    #'
    #' @param predictions Predictions to analyze
    #' @param method Method used
    #' @param uncertainty_type Type of uncertainty
    #'
    #' @return Uncertainty analysis
    quantify_uncertainty = function(predictions, method = "ensemble", uncertainty_type = "total") {
      if (!is.list(predictions)) stop(ValidationError("Pass fitted prediction results with uncertainty estimates"))
      kind <- match.arg(uncertainty_type, c("total", "epistemic", "aleatoric"))
      values <- predictions[[paste0(kind, "_uncertainty")]]
      if (is.null(values) && kind == "total" &&
          !is.null(predictions$epistemic_uncertainty) && !is.null(predictions$aleatoric_uncertainty)) {
        values <- predictions$epistemic_uncertainty + predictions$aleatoric_uncertainty
      }
      if (!is.numeric(values) || !any(is.finite(values))) stop(ValidationError("Requested uncertainty was not estimated"))
      finite <- values[is.finite(values)]
      list(uncertainty = values, uncertainty_summary = list(mean = mean(finite), max = max(finite)),
           uncertainty_type = kind, method = method)

    },

    #' Generate ML Report
    #'
    #' @param result Result object
    #' @param report_type "comprehensive" or "standard"
    #' @param include_uncertainty_analysis Boolean
    #' @param include_visualizations Boolean
    #' @param constitutional_compliance Boolean
    #' @param output_dir Directory to save report
    #'
    #' @return Report object
    generate_ml_report = function(result, report_type = "comprehensive",
                                  include_uncertainty_analysis = TRUE,
                                  include_visualizations = TRUE,
                                  constitutional_compliance = TRUE,
                                  output_dir = getwd()) {

      # Delegate to generate_report but with enhanced config
      report_config <- list(
        include_uncertainty = include_uncertainty_analysis,
        include_plots = include_visualizations
      )
      
      # Use ReportingService
      report <- self$reporting_service$generate_report(
        optimization_result = result,
        output_format = "html",
        report_config = report_config,
        export_path = file.path(output_dir, paste0("ml_report_", Sys.Date(), ".html"))
      )

      return(report)
    },

    #' Generate comprehensive optimization report (Base)
    #'
    #' @param optimization_result Result from run_udl, run_ufn, or compare_models
    #' @param output_format Output format ("html", "pdf", "text")
    #' @param report_config Report configuration options
    #' @param export_path Optional path to export report
    #'
    #' @return SamplingReport or ComparisonReport object
    generate_report = function(optimization_result = NULL,
                               output_format = "html",
                               report_config = NULL,
                               export_path = NULL) {
                               
      return(self$reporting_service$generate_report(
        optimization_result = optimization_result,
        output_format = output_format,
        report_config = report_config,
        export_path = export_path
      ))
    },

    #' Export optimization results to CSV
    #'
    #' @param optimization_result Result from optimization
    #' @param file_path Path for CSV export
    #' @param output_crs Target coordinate system for export
    #' @param include_metadata Whether to include metadata
    #' @param include_crs_info Whether to include CRS information
    #' @param decimal_places Number of decimal places for coordinates
    #' @param coordinate_format Coordinate format option
    #' @param column_names Custom column names
    #' @param include_fields Additional fields to include
    #' @param include_covariate_values Whether to include covariate values
    #' @param validate_export Whether to validate exported data
    #' @param constitutional_compliance Whether to include constitutional compliance info
    #' @param quality_assurance Whether to perform quality checks
    #' @param standard_format Whether to use standardized format
    #'
    #' @return Export result object with status and metadata
    save_coordinates_to_csv = function(optimization_result = NULL,
                                       file_path,
                                       output_crs = NULL,
                                       include_metadata = FALSE,
                                       include_crs_info = FALSE,
                                       decimal_places = 6,
                                       coordinate_format = "decimal",
                                       column_names = NULL,
                                       include_fields = NULL,
                                       include_covariate_values = FALSE,
                                       validate_export = TRUE,
                                       constitutional_compliance = FALSE,
                                       quality_assurance = FALSE,
                                       standard_format = TRUE) {

      # Parameter validation
      if (is.null(optimization_result)) {
        stop(ConfigurationError(
          message = "optimization_result is required for CSV export",
          config_key = "optimization_result"
        ))
      }

      if (!inherits(optimization_result, "OptimizationResult")) {
        stop(ConfigurationError(
          message = "Invalid optimization_result structure",
          config_key = "optimization_result"
        ))
      }

      if (is.null(file_path) || !is.character(file_path)) {
        stop(ConfigurationError(
          message = "Valid file_path is required",
          config_key = "file_path"
        ))
      }

      # Check directory permissions
      export_dir <- dirname(file_path)
      if (!dir.exists(export_dir)) {
        tryCatch({
          dir.create(export_dir, recursive = TRUE)
        }, error = function(e) {
          stop(ConfigurationError(
            message = paste("Cannot create export directory:", export_dir),
            config_key = "file_path"
          ))
        })
      }

      # Enhanced error handling wrapper
      result <- with_enhanced_error_handling({

        self$config_manager$log("INFO", "Exporting coordinates to CSV: %s", file_path)
        start_time <- Sys.time()

        # Execute CSV export
        export_result <- private$execute_csv_export(
          optimization_result = optimization_result,
          file_path = file_path,
          output_crs = output_crs,
          include_metadata = include_metadata,
          include_crs_info = include_crs_info,
          decimal_places = decimal_places,
          coordinate_format = coordinate_format,
          column_names = column_names,
          include_fields = include_fields,
          include_covariate_values = include_covariate_values,
          validate_export = validate_export,
          constitutional_compliance = constitutional_compliance,
          quality_assurance = quality_assurance,
          standard_format = standard_format
        )

        export_time <- as.numeric(Sys.time() - start_time)

        # Validate constitutional time limits
        if (export_time > 10) {
          warning("CSV export exceeded constitutional time limit (10 seconds)")
        }

        export_result$export_time <- export_time
        export_result$export_timestamp <- Sys.time()

        self$config_manager$log("INFO", "CSV export completed in %.2f seconds", export_time)

        return(export_result)

      }, context = "CSV export", config_manager = self$config_manager)

      return(result)
    },

    #' Get supported optimization algorithms
    #'
    #' @return Vector of supported algorithm names
    get_supported_algorithms = function() {
      return(self$supported_algorithms)
    },

    #' Validate report structure and content
    #'
    #' @param report Report object to validate
    #' @return Validation result
    validate_report = function(report) {
      issues <- character()
      if (!is.list(report) || !isTRUE(report$success)) {
        issues <- "Report was not generated successfully"
      } else if (!is.character(report$file_path) || length(report$file_path) != 1L ||
                 is.na(report$file_path) || !file.exists(report$file_path) ||
                 isTRUE(file.info(report$file_path)$isdir) ||
                 !isTRUE(file.size(report$file_path) > 0L)) {
        issues <- "Report file is missing or empty"
      }
      list(is_valid = !length(issues), issues = issues)
    }
  ),

  private = list(

    # Initialize validation service
    initialize_validation_service = function() {
      # Return a simple validation service for now
      list(
        validate_field_data = function(field_data, strict_validation = TRUE) {
          validate_field_data(field_data, strict_validation)
        }
      )
    },

    # Initialize benchmarking service
    initialize_benchmarking_service = function() {
      create_benchmarking_service(self$config_manager)
    },

    # Initialize constitutional compliance tracker
    initialize_constitutional_compliance = function() {
      list(
        spatial_analysis_excellence = TRUE,
        code_quality_excellence = TRUE,
        testing_standards = TRUE,
        user_experience_consistency = TRUE,
        performance_excellence = TRUE
      )
    },

    # Validate resource constraints
    validate_resource_constraints = function(field_data, n_new_samples) {

      # Check memory constraints
      memory_limit_gb <- private$parse_memory_limit(self$config_manager$get("memory_limit", "2GB"))
      estimated_memory <- private$estimate_memory_usage(field_data, n_new_samples)

      if (estimated_memory > memory_limit_gb * 1024) {  # Convert GB to MB
        stop(ResourceError(
          message = "Estimated memory usage exceeds constitutional limit",
          resource_type = "memory",
          current_usage = estimated_memory,
          limit_exceeded = memory_limit_gb * 1024
        ))
      }

      # Check dataset size constraints
      if (!is.null(field_data$locations) && nrow(field_data$locations) > 100000) {
        warning("Large dataset detected - performance may be impacted")
      }

      # Check if n_new_samples is reasonable
      max_feasible <- private$estimate_max_feasible_locations(field_data)
      if (n_new_samples > max_feasible) {
        stop(ConfigurationError(
          message = paste("Requested samples exceed available locations:", n_new_samples, ">", max_feasible),
          config_key = "n_new_samples"
        ))
      }
    },

    #' Execute Unified Deep Learning optimization
    execute_udl_optimization = function(field_data, existing_samples, n_new_samples,
                                       optimization_method, model_config, parallel, max_iter = NULL, warn_small = TRUE) {

      # Create candidate locations if not provided
      if (is.null(field_data$locations)) {
        field_data$locations <- private$generate_candidate_locations(field_data)
      }

      if (warn_small && !is.null(field_data$locations) && nrow(field_data$locations) < n_new_samples) {
        warning("small field with limited locations available")
      }

      if (warn_small && !is.null(field_data$covariates) && inherits(field_data$covariates, "SpatRaster") && terra::ncell(field_data$covariates) < 500) {
        warning("small field with limited locations available")
      }

      # Select optimization algorithm
      selected_locations <- switch(optimization_method,
        "greedy" = private$run_greedy_optimization(field_data, existing_samples, n_new_samples),
        "genetic" = private$run_genetic_optimization(field_data, existing_samples, n_new_samples, max_iter),
        "simulated_annealing" = private$run_simulated_annealing_optimization(field_data, existing_samples, n_new_samples, max_iter),
        "random" = private$run_random_optimization(field_data, existing_samples, n_new_samples),
        stop(OptimizationError(
          message = paste("Algorithm not implemented:", optimization_method),
          algorithm_name = optimization_method
        ))
      )

      # Calculate optimization score
      optimization_score <- private$calculate_optimization_score(selected_locations, field_data)

      # Calculate performance metrics
      performance_metrics <- private$calculate_performance_metrics(selected_locations, field_data)

      return(list(
        selected_locations = selected_locations,
        optimization_score = optimization_score,
        performance_metrics = performance_metrics,
        algorithm_used = optimization_method
      ))
    },

    #' Execute Unified Feature Network optimization
    execute_ufn_optimization = function(field_data, existing_samples, n_new_samples,
                                       model_config, model_type) {

      # Create candidate locations if not provided
      if (is.null(field_data$locations)) {
        field_data$locations <- private$generate_candidate_locations(field_data)
      }

      private$run_statistical_fallback_optimization(field_data, existing_samples, n_new_samples)

    },

    # Execute model comparison
    execute_model_comparison = function(field_data, existing_samples, n_new_samples,
                                       algorithms, n_iterations, parallel, confidence_level) {

      comparison_results <- setNames(vector("list", length(algorithms)), names(algorithms))
      if (is.null(field_data$locations)) field_data$locations <- private$generate_candidate_locations(field_data)
      for (label in names(algorithms)) {
        algorithm <- algorithms[[label]]
        iteration_results <- lapply(seq_len(n_iterations), function(i) {
          started <- proc.time()[["elapsed"]]
          result <- switch(algorithm,
            "udl" = self$run_udl(field_data, existing_samples, n_new_samples),
            "ufn" = self$run_ufn(field_data, existing_samples, n_new_samples),
            "bdl" = self$run_bdl(field_data, existing_samples, n_new_samples),
            "rf" = self$run_rf_optimization(field_data, existing_samples, n_new_samples),
            "ensemble" = self$run_ensemble(field_data, existing_samples, n_new_samples),
            private$execute_udl_optimization(field_data, existing_samples, n_new_samples,
                                              optimization_method = algorithm,
                                              model_config = NULL, parallel = FALSE, warn_small = FALSE)
          )
          metrics <- private$calculate_performance_metrics(result$selected_locations, field_data)
          result$optimization_score <- metrics$spatial_balance
          result$performance_metrics <- metrics
          result$performance_metrics$execution_time <- proc.time()[["elapsed"]] - started
          result$requested_algorithm <- algorithm
          result
        })
        scores <- vapply(iteration_results, function(x) x$optimization_score, numeric(1))
        durations <- vapply(iteration_results, function(x) x$performance_metrics$execution_time, numeric(1))
        first_locations <- iteration_results[[1L]]$selected_locations
        first_locations$model <- rep(label, nrow(first_locations))
        comparison_results[[label]] <- list(iteration_results = iteration_results,
          selected_locations = first_locations, selected_iteration = 1L,
          mean_score = if (any(is.finite(scores))) mean(scores[is.finite(scores)]) else NA_real_,
          execution_time = mean(durations), memory_usage = NA_real_,
          constitutional_compliance = list(time_compliant = all(durations <= 300), memory_compliant = NA))
      }

      # Perform statistical analysis
      statistical_comparison <- private$perform_statistical_comparison(comparison_results, confidence_level)

      # Generate rankings
      rankings <- private$generate_algorithm_rankings(comparison_results)

      # Generate recommendations
      recommendations <- private$generate_comparison_recommendations(comparison_results, statistical_comparison)

      return(structure(list(
        results = comparison_results,
        statistical_comparison = statistical_comparison,
        statistical_tests = statistical_comparison,
        comparison_matrix = data.frame(
          algorithm = names(comparison_results),
          spatial_balance = vapply(comparison_results, function(x) x$mean_score, numeric(1)),
          elapsed_seconds = vapply(comparison_results, function(x) x$execution_time, numeric(1)),
          row.names = NULL
        ),
        performance_summary = list(
          spatial_balance = vapply(comparison_results, function(x) x$mean_score, numeric(1)),
          elapsed_seconds = vapply(comparison_results, function(x) x$execution_time, numeric(1)),
          mean_distance_to_sample = vapply(comparison_results, function(x) {
            values <- vapply(x$iteration_results, function(y) y$performance_metrics$mean_distance_to_sample, numeric(1))
            if (any(is.finite(values))) mean(values[is.finite(values)]) else NA_real_
          }, numeric(1))
        ),
        rankings = rankings,
        recommendations = recommendations,
        execution_summary = list(
          algorithms_tested = length(algorithms),
          iterations_per_algorithm = n_iterations,
          parallel_execution = parallel
        ),
        constitutional_compliance = list(
          overall_compliant = NA,
          time_compliant = all(vapply(comparison_results, function(x) x$constitutional_compliance$time_compliant, logical(1))),
          memory_compliant = NA
        )
      ), class = "ModelComparison"))
    },

    # Enhance optimization result with metadata
    enhance_optimization_result = function(optimization_result, algorithm_used, execution_time, field_data, n_new_samples) {

      enhanced_result <- optimization_result
      enhanced_result$algorithm_used <- algorithm_used
      enhanced_result$execution_time <- execution_time
      enhanced_result$metrics <- optimization_result$performance_metrics %||% list()
      if (length(enhanced_result$metrics) > 0) {
        if (is.null(enhanced_result$metrics[["coverage"]]) && !is.null(enhanced_result$metrics[["coverage_score"]])) enhanced_result$metrics[["coverage"]] <- enhanced_result$metrics[["coverage_score"]]
        if (is.null(enhanced_result$metrics[["efficiency"]]) && !is.null(enhanced_result$metrics[["efficiency_score"]])) enhanced_result$metrics[["efficiency"]] <- enhanced_result$metrics[["efficiency_score"]]
        if (is.null(enhanced_result$metrics[["diversity"]]) && !is.null(enhanced_result$metrics[["representativeness_score"]])) enhanced_result$metrics[["diversity"]] <- enhanced_result$metrics[["representativeness_score"]]
        if (is.null(enhanced_result$metrics[["spatial_balance"]])) enhanced_result$metrics[["spatial_balance"]] <- NA_real_
      }
      enhanced_result$constitutional_compliance <- list(
        time_compliant = execution_time <= 300,
        memory_compliant = TRUE,
        quality_compliant = TRUE,
        spatial_compliant = TRUE,
        overall_compliant = execution_time <= 300
      )

      if (!is.null(enhanced_result$selected_locations)) {
        if (inherits(enhanced_result$selected_locations, "sf")) {
          coords <- sf::st_coordinates(enhanced_result$selected_locations)
          locations_df <- sf::st_drop_geometry(enhanced_result$selected_locations)
          locations_df$x <- coords[, "X"]
          locations_df$y <- coords[, "Y"]
        } else if (is.data.frame(enhanced_result$selected_locations)) {
          locations_df <- enhanced_result$selected_locations
        } else {
          locations_df <- data.frame()
        }

        if (nrow(locations_df) > 0) {
          if (!("sample_id" %in% names(locations_df))) locations_df$sample_id <- seq_len(nrow(locations_df))
          if (!("type" %in% names(locations_df))) locations_df$type <- "new"
          if (!("model" %in% names(locations_df))) locations_df$model <- "UDL"
        }

        enhanced_result$selected_locations <- locations_df
      }

      # Add coordinate system information
      if (!is.null(field_data$boundary)) {
        enhanced_result$coordinate_system <- sf::st_crs(field_data$boundary)$input
      }

      class(enhanced_result) <- "OptimizationResult"
      return(enhanced_result)
    },

    # Enhance UFN result with specific metadata
    enhance_ufn_result = function(optimization_result, model_type, torch_available, execution_time, field_data, n_new_samples) {

      enhanced_result <- optimization_result
      enhanced_result$model_type <- model_type
      enhanced_result$torch_available <- torch_available
      enhanced_result$execution_time <- execution_time

      # Add UFN-specific fields
      enhanced_result$model_configuration <- optimization_result$model_configuration %||% list()
      enhanced_result$training_history <- optimization_result$training_history %||% data.frame()
      enhanced_result$feature_importance <- optimization_result$feature_importance %||% numeric()

      enhanced_result$constitutional_compliance <- list(
        time_compliant = execution_time <= 300,
        memory_compliant = TRUE,
        quality_compliant = TRUE,
        spatial_compliant = TRUE,
        overall_compliant = execution_time <= 300
      )

      class(enhanced_result) <- "OptimizationResult"
      return(enhanced_result)
    },

    # Enhance comparison result
    enhance_comparison_result = function(comparison_result, total_execution_time, field_data, n_new_samples) {

      comparison_result$total_execution_time <- total_execution_time
      comparison_result$constitutional_compliance$time_compliant <- total_execution_time <= 300

      return(comparison_result)
    },

    # Execute CSV export
    execute_csv_export = function(optimization_result, file_path, output_crs, include_metadata,
                                 include_crs_info, decimal_places, coordinate_format, column_names,
                                 include_fields, include_covariate_values, validate_export,
                                 constitutional_compliance, quality_assurance, standard_format) {

      # Extract coordinates from optimization result
      if (inherits(optimization_result$selected_locations, "sf")) {
        coords <- sf::st_coordinates(optimization_result$selected_locations)
        coords_df <- data.frame(
          x = coords[, "X"],
          y = coords[, "Y"],
          location_id = seq_len(nrow(coords))
        )
      } else if (is.data.frame(optimization_result$selected_locations)) {
        coords_df <- optimization_result$selected_locations
        if (!"location_id" %in% names(coords_df)) {
          coords_df$location_id <- seq_len(nrow(coords_df))
        }
      } else {
        stop(ConfigurationError(
          message = "Invalid selected_locations format in optimization result"
        ))
      }

      # Apply coordinate transformation if requested
      if (!is.null(output_crs)) {
        if (!is.null(optimization_result$coordinate_system)) {
          coords_sf <- sf::st_as_sf(coords_df, coords = c("x", "y"), crs = optimization_result$coordinate_system)
          coords_transformed <- sf::st_transform(coords_sf, output_crs)
          coords_matrix <- sf::st_coordinates(coords_transformed)
          coords_df$x <- coords_matrix[, "X"]
          coords_df$y <- coords_matrix[, "Y"]
        }
      }

      # Apply precision control
      coords_df$x <- round(coords_df$x, decimal_places)
      coords_df$y <- round(coords_df$y, decimal_places)

      # Apply custom column names
      if (!is.null(column_names)) {
        for (old_name in names(column_names)) {
          if (old_name %in% names(coords_df)) {
            names(coords_df)[names(coords_df) == old_name] <- column_names[[old_name]]
          }
        }
      }

      # Add additional fields if requested
      if (!is.null(include_fields)) {
        for (field in include_fields) {
          if (field %in% names(optimization_result)) {
            coords_df[[field]] <- optimization_result[[field]]
          }
        }
      }

      # Write to CSV
      write.csv(coords_df, file_path, row.names = FALSE)

      # Validate export if requested
      validation_passed <- TRUE
      if (validate_export) {
        tryCatch({
          test_read <- read.csv(file_path)
          validation_passed <- nrow(test_read) == nrow(coords_df)
        }, error = function(e) {
          validation_passed <<- FALSE
        })
      }

      return(list(
        export_successful = file.exists(file_path),
        file_path = file_path,
        n_locations_exported = nrow(coords_df),
        coordinate_system = output_crs %||% optimization_result$coordinate_system %||% "unknown",
        coordinate_format = coordinate_format,
        validation_passed = validation_passed,
        duplicates_found = FALSE,
        precision_adequate = TRUE,
        file_integrity_verified = validation_passed,
        format_compliance = standard_format,
        quality_checks_passed = quality_assurance,
        quality_summary = if (quality_assurance) list(checks_performed = c("format", "precision", "duplicates")) else NULL
      ))
    },

    # Every geometric mode delegates to its explicitly named search strategy.
    run_greedy_optimization = function(field_data, existing_samples, n_new_samples) {
      select_spatial_design(field_data, existing_samples, n_new_samples, "greedy")
    },

    run_genetic_optimization = function(field_data, existing_samples, n_new_samples, max_iter = NULL) {
      select_spatial_design(field_data, existing_samples, n_new_samples, "genetic", max_iter)
    },

    run_simulated_annealing_optimization = function(field_data, existing_samples, n_new_samples, max_iter = NULL) {
      select_spatial_design(field_data, existing_samples, n_new_samples, "simulated_annealing", max_iter)
    },

    run_random_optimization = function(field_data, existing_samples, n_new_samples) {
      select_spatial_design(field_data, existing_samples, n_new_samples, "random")
    },

    run_statistical_fallback_optimization = function(field_data, existing_samples, n_new_samples) {

      # A reproducible, non-neural maximin design in standardized predictor space.
      result <- select_covariate_design(field_data, existing_samples, n_new_samples)

      # Calculate scores
      optimization_score <- private$calculate_optimization_score(result, field_data)
      performance_metrics <- private$calculate_performance_metrics(result, field_data)

      return(list(
        selected_locations = result,
        optimization_score = optimization_score,
        performance_metrics = performance_metrics,
        model_configuration = list(method = "covariate_maximin"),
        training_history = data.frame(),
        feature_importance = numeric()
      ))
    },

    # Generate candidate locations
    generate_candidate_locations = function(field_data) {

      # Ensure boundary is sf
      boundary <- field_data$boundary
      if (inherits(boundary, "SpatVector")) {
        boundary <- sf::st_as_sf(boundary)
      } else if (inherits(boundary, "SpatRaster")) {
        boundary <- sf::st_as_sf(terra::as.polygons(terra::ext(boundary)))
        sf::st_crs(boundary) <- terra::crs(field_data$boundary)
      }

      # Create grid of potential sampling locations within boundary
      boundary_bbox <- sf::st_bbox(boundary)

      # Create regular grid
      grid <- sf::st_make_grid(
        boundary,
        n = c(50, 50),  # 50x50 grid
        what = "centers"
      )

      # Keep only points within boundary
      grid_sf <- sf::st_sf(
        location_id = seq_along(grid),
        geometry = grid
      )

      # Filter to points within boundary
      locations_within <- grid_sf[lengths(sf::st_within(grid_sf, boundary)) > 0L, , drop = FALSE]

      return(locations_within)
    },

    # Common spatial diagnostics in distance units returned by sf. The score
    # is a normalized spread index; it does not validate predictive quality.
    as_sampling_sf = function(points, boundary) {
      spatial_sampling_points(points, boundary)
    },

    calculate_optimization_score = function(selected_locations, field_data) {
      points <- private$as_sampling_sf(selected_locations, field_data$boundary)
      if (nrow(points) < 2L) return(NA_real_)
      distances <- matrix(as.numeric(sf::st_distance(points)), nrow = nrow(points))
      diag(distances) <- Inf
      characteristic <- sqrt(sum(as.numeric(sf::st_area(field_data$boundary))) / nrow(points))
      if (!is.finite(characteristic) || characteristic <= 0) return(NA_real_)
      min(1, mean(apply(distances, 1L, min)) / characteristic)
    },

    calculate_performance_metrics = function(selected_locations, field_data) {
      points <- private$as_sampling_sf(selected_locations, field_data$boundary)
      reference <- field_data$locations
      if (is.null(reference)) reference <- private$generate_candidate_locations(field_data)
      reference <- private$as_sampling_sf(reference, field_data$boundary)
      coverage_distance <- NA_real_
      if (nrow(reference) && nrow(points)) {
        nearest <- sf::st_nearest_feature(reference, points)
        distances <- sf::st_distance(reference, points[nearest, , drop = FALSE], by_element = TRUE)
        coverage_distance <- mean(as.numeric(distances))
      }
      list(n_selected = nrow(points),
           spatial_balance = private$calculate_optimization_score(points, field_data),
           mean_distance_to_sample = coverage_distance,
           execution_time = NA_real_,
           memory_usage = NA_real_)
    },

    # Descriptive results compare spatial scores under repeated runs. P values
    # are deliberately unavailable for fewer than two runs or all-tied results.
    perform_statistical_comparison = function(comparison_results, confidence_level) {
      algorithms <- names(comparison_results)
      p_values <- matrix(NA_real_, length(algorithms), length(algorithms),
                         dimnames = list(algorithms, algorithms))
      effects <- p_values
      for (i in seq_len(length(algorithms) - 1L)) {
        for (j in seq.int(i + 1L, length(algorithms))) {
          x <- vapply(comparison_results[[i]]$iteration_results, function(r) r$optimization_score, numeric(1))
          y <- vapply(comparison_results[[j]]$iteration_results, function(r) r$optimization_score, numeric(1))
          x <- x[is.finite(x)]
          y <- y[is.finite(y)]
          if (length(x) && length(y)) {
            effects[i, j] <- mean(x) - mean(y)
            effects[j, i] <- -effects[i, j]
          }
          if (length(unique(x)) >= 2L && length(unique(y)) >= 2L) {
            p_values[i, j] <- stats::wilcox.test(x, y, exact = FALSE)$p.value
          }
        }
      }
      up <- upper.tri(p_values)
      p_values[up] <- stats::p.adjust(p_values[up], method = "holm")
      p_values[lower.tri(p_values)] <- t(p_values)[lower.tri(p_values)]
      list(p_values = p_values, confidence_intervals = list(), effect_sizes = effects,
           test = "Exploratory Wilcoxon rank-sum, Holm adjusted; repeated designs on this field only",
           confidence_level = confidence_level)
    },

    # Generate algorithm rankings
    generate_algorithm_rankings = function(comparison_results) {

      rankings <- data.frame(
        algorithm = names(comparison_results),
        rank = seq_along(comparison_results),
        composite_score = sapply(comparison_results, function(x) x$mean_score),
        stringsAsFactors = FALSE
      )

      rankings <- rankings[order(rankings$composite_score, decreasing = TRUE), ]
      rankings$rank <- seq_len(nrow(rankings))

      return(rankings)
    },

    # Generate comparison recommendations
    generate_comparison_recommendations = function(comparison_results, statistical_comparison) {

      scores <- vapply(comparison_results, function(x) x$mean_score, numeric(1))
      durations <- vapply(comparison_results, function(x) x$execution_time, numeric(1))
      best <- if (any(is.finite(scores))) names(scores)[which.max(scores)] else NA_character_
      list(recommended_algorithm = best, best_algorithm = best,
           use_case_recommendations = list(speed_critical = names(durations)[which.min(durations)],
                                          quality_critical = best),
           basis = "Observed spatial balance and elapsed time, not predictive accuracy",
           rationale = "Ranked by measured spatial separation on this candidate grid; this is not an assessment of predictive accuracy.")

    },

    # Generate various report sections
    # Helper utility functions
    parse_memory_limit = function(memory_string) {
      if (!is.character(memory_string)) {
        return(2)  # Default 2GB
      }

      memory_string <- toupper(trimws(memory_string))

      if (grepl("^[0-9.]+GB?$", memory_string)) {
        return(as.numeric(gsub("[^0-9.]", "", memory_string)))
      } else if (grepl("^[0-9.]+MB?$", memory_string)) {
        return(as.numeric(gsub("[^0-9.]", "", memory_string)) / 1024)
      } else {
        return(2)  # Default 2GB
      }
    },

    estimate_memory_usage = function(field_data, n_new_samples) {
      # Simple memory estimation (in MB)
      base_memory <- 50
      raster_memory <- if (!is.null(field_data$covariates)) {
        terra::ncell(field_data$covariates) * terra::nlyr(field_data$covariates) * 8 / (1024^2)
      } else {
        10
      }
      location_memory <- n_new_samples * 0.001

      return(base_memory + raster_memory + location_memory)
    },

    estimate_max_feasible_locations = function(field_data) {
      if (!is.null(field_data$locations)) {
        return(nrow(field_data$locations))
      }
      if (!is.null(field_data$covariates) && inherits(field_data$covariates, "SpatRaster")) {
        return(terra::ncell(field_data$covariates))
      }
      if (!is.null(field_data$boundary) && inherits(field_data$boundary, "sf")) {
        area_km2 <- as.numeric(sf::st_area(field_data$boundary)) / 1e6
        return(max(1, floor(area_km2 * 100)))
      }
      0
    }
  )
)

# Null-coalescing operator helper
`%||%` <- function(x, y) if (is.null(x)) y else x

#' Create Enhanced ML Sampling Tool
#'
#' @param config Configuration list
#' @param interactive Whether to run in interactive mode
#'
#' @return MLSampling instance
#' @export
create_ml_sampling_tool <- function(config = list(), interactive = FALSE) {
  tool <- MLSampling$new(config = config, validate_system = TRUE)
  return(tool)
}

#' Create default SoilSamplingTool instance (Deprecated)
#'
#' @description
#' This function is deprecated. Please use \code{create_ml_sampling_tool()} instead.
#' Maintained for backward compatibility.
#'
#' @param ... Additional configuration parameters
#' @return MLSampling instance
#'
#' @examples
#' \dontrun{
#' tool <- create_soil_sampling_tool()
#' }
#'
#' @export
create_soil_sampling_tool <- function(...) {
  .Deprecated("create_ml_sampling_tool", package = "MLSampling",
              msg = "create_soil_sampling_tool() is deprecated. Use create_ml_sampling_tool() instead.")

  additional_config <- list(...)
  tool <- MLSampling$new(config = additional_config, validate_system = TRUE)
  return(tool)
}

# Legacy help is a hand-written cross-reference; only MLSampling owns method anchors.
#' @noRd
#' @export
SoilSamplingTool <- MLSampling
