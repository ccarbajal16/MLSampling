# Resource Management for MLSampling
# Implements memory management and batch processing capabilities

#' @title ResourceManager
#'
#' @description
#' Manages system resources, memory usage, and batch processing for MLSampling.
#' Ensures constitutional compliance with resource limits.
#'
#' @details
#' The ResourceManager provides:
#' - Memory usage estimation and monitoring
#' - Batch processing for large datasets
#' - Resource-aware execution strategies
#'
#' @export
ResourceManager <- R6::R6Class("ResourceManager",
  
  public = list(
    
    #' @field config_manager Configuration manager instance
    config_manager = NULL,
    
    #' @field memory_limit_mb Memory limit in MB
    memory_limit_mb = 2048,
    
    #' Initialize Resource Manager
    #'
    #' @param config_manager Optional ConfigManager instance
    #' @param memory_limit_mb Memory limit in MB (default 2048)
    initialize = function(config_manager = NULL, memory_limit_mb = 2048) {
      self$config_manager <- config_manager
      self$memory_limit_mb <- memory_limit_mb
    },
    
    #' Check current memory usage
    #'
    #' @return Current memory usage in MB
    check_memory = function() {
      # gc() reports used Ncells and Vcells in MiB in its second column.
      # This measures R heap usage, not native allocations made by libraries.
      sum(gc()[, 2L])
    },
    
    #' Validate if operation fits in memory
    #'
    #' @param estimated_mb Estimated memory requirement
    #' @return Boolean
    can_fit_in_memory = function(estimated_mb) {
      current <- self$check_memory()
      available <- self$memory_limit_mb - current
      return(available > estimated_mb)
    },
    
    #' Estimate memory for raster processing
    #'
    #' @param raster SpatRaster object
    #' @return Estimated memory in MB
    estimate_raster_memory = function(raster) {
      if (inherits(raster, "SpatRaster")) {
        n_cells <- terra::ncell(raster)
        n_layers <- terra::nlyr(raster)
        # Double precision (8 bytes) per cell per layer
        return((n_cells * n_layers * 8) / (1024^2))
      }
      return(0)
    },
    
    #' Process data in batches
    #'
    #' @param data Data to process (vector, matrix, or list)
    #' @param batch_fn Function to apply to each batch
    #' @param batch_size Batch size
    #' @param combine_fn Function to combine results (default rbind)
    #' @param progress_manager Optional ProgressManager
    #'
    #' @return Combined results
    process_in_batches = function(data, batch_fn, batch_size = 1000, combine_fn = rbind, progress_manager = NULL) {
      
      if (!is.numeric(batch_size) || length(batch_size) != 1L ||
          !is.finite(batch_size) || batch_size < 1 || batch_size != floor(batch_size)) {
        stop("batch_size must be a positive whole number", call. = FALSE)
      }

      by_row <- is.matrix(data) || is.data.frame(data)
      n_total <- if (by_row) nrow(data) else length(data)
      n_batches <- ceiling(n_total / batch_size)
      results <- vector("list", n_batches)
      if (n_batches == 0L) {
        return(if (is.null(combine_fn)) results else do.call(combine_fn, results))
      }

      if (!is.null(progress_manager)) {
        progress_manager$start_progress(n_batches, format = "  Batch processing [:bar] :percent eta: :eta")
      }
      
      for (i in seq_len(n_batches)) {
        start_idx <- (i - 1) * batch_size + 1
        end_idx <- min(i * batch_size, n_total)
        
        # Extract batch
        batch_data <- if (by_row) {
          data[start_idx:end_idx, , drop = FALSE]
        } else {
          data[start_idx:end_idx]
        }

        # Process batch
        batch_result <- tryCatch(
          batch_fn(batch_data),
          error = function(e) {
            stop(ResourceError("Batch processing failed", batch_index = i, batch_start = start_idx, batch_end = end_idx, original_error = conditionMessage(e)))
          }
        )
        results[i] <- list(batch_result)
        
        # Check memory
        if (i %% 10 == 0) gc()
        
        if (!is.null(progress_manager)) {
          progress_manager$update_progress()
        }
      }
      
      if (!is.null(progress_manager)) {
        progress_manager$finish_progress()
      }
      
      # Combine results
      if (!is.null(combine_fn)) {
        return(do.call(combine_fn, results))
      } else {
        return(results)
      }
    }
  )
)

#' Create default resource manager
#'
#' @param config_manager Optional config manager
#' @return ResourceManager instance
#' @export
create_resource_manager <- function(config_manager = NULL) {
  ResourceManager$new(config_manager)
}
