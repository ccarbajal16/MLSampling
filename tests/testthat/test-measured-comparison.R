test_that("public comparison dispatches distinct measured spatial baselines", {
  shell <- cbind(c(0, 12, 12, 0, 0), c(0, 0, 12, 12, 0))
  boundary <- sf::st_sf(geometry = sf::st_sfc(sf::st_polygon(list(shell)), crs = 32618))
  r <- terra::rast(nrows = 8, ncols = 8, xmin = 0, xmax = 12, ymin = 0, ymax = 12, crs = "EPSG:32618")
  centres <- terra::xyFromCell(r, seq_len(terra::ncell(r)))
  terra::values(r) <- centres[, 1L]^2 + centres[, 2L]
  names(r) <- "covariate"
  candidates <- as.data.frame(centres)
  field <- list(boundary = boundary, covariates = r,
     locations = sf::st_as_sf(candidates, coords = c("x", "y"), crs = 32618))
  tool <- MLSampling$new()
  result <- suppressWarnings(tool$compare_models(field, n_new_samples = 4,
       algorithms = c("UDL", "UFN"), n_iterations = 1))
  expect_s3_class(result, "ModelComparison")
  expect_named(result$results, c("UDL", "UFN"))
  udl <- result$results$UDL$iteration_results[[1]]
  ufn <- result$results$UFN$iteration_results[[1]]
  expect_identical(udl$algorithm_used, "greedy")
  expect_identical(ufn$model_type, "statistical_fallback")
  expect_identical(ufn$model_configuration$method, "covariate_maximin")
  for (fit in list(udl, ufn)) {
    expect_equal(nrow(fit$selected_locations), 4)
    expect_equal(fit$performance_metrics$n_selected, 4)
    expect_true(is.finite(fit$performance_metrics$mean_distance_to_sample))
    expect_gte(fit$performance_metrics$execution_time, 0)
    expect_true(is.na(fit$performance_metrics$memory_usage))
  }
  expect_true(all(is.na(result$statistical_comparison$p_values)))
  expect_error(tool$compare_models(field, n_new_samples = 4, n_iterations = 101),
               "exceeds the supported limit")
  expect_error(tool$compare_models(field, n_new_samples = 4, parallel = TRUE),
               "Parallel model comparison is not implemented")
  expect_error(tool$run_ufn(field, n_new_samples = 4, force_neural_network = TRUE),
               "neural network optimization is not implemented")
})

test_that("fitted linear uncertainty is invariant to prediction batch size", {
  old <- expand.grid(x = seq(1, 9, length.out = 5), y = seq(1, 9, length.out = 5))
  old$target <- 4 + 3 * old$x - 2 * old$y + sin(old$x * old$y) / 20
  bdl <- BayesianDeepLearning$new()
  fit <- bdl$fit_model(list(covariates = NULL), old, target_variable = "target")
  expect_s3_class(fit$model, "lm")
  expect_false(fit$torch_used)
  points <- data.frame(x = seq(1, 9, length.out = 1024), y = 4.5)
  prediction <- bdl$predict_with_uncertainty(points)
  batched <- bdl$predict_with_uncertainty(points, resource_manager = create_resource_manager())
  expect_equal(unname(prediction$mean), unname(batched$mean))
  expect_equal(unname(prediction$total_uncertainty), unname(batched$total_uncertainty))
  expect_error(bdl$variational_inference(list(features = matrix(1:4, 2))),
               "Variational inference is not implemented")
})

test_that("public UDL accepts bounded genetic and annealing searches", {
  shell <- cbind(c(0, 12, 12, 0, 0), c(0, 0, 12, 12, 0))
  boundary <- sf::st_sf(geometry = sf::st_sfc(sf::st_polygon(list(shell)), crs = 32618))
  r <- terra::rast(nrows = 8, ncols = 8, xmin = 0, xmax = 12, ymin = 0, ymax = 12, crs = "EPSG:32618")
  centres <- terra::xyFromCell(r, seq_len(terra::ncell(r)))
  terra::values(r) <- centres[, 1L]
  names(r) <- "gradient"
  field <- list(boundary = boundary, covariates = r,
                locations = sf::st_as_sf(as.data.frame(centres), coords = c("x", "y"), crs = 32618))
  tool <- MLSampling$new()
  for (method in c("genetic", "simulated_annealing")) {
    result <- suppressWarnings(tool$run_udl(field, n_new_samples = 4, optimization_method = method, max_iter = 2))
    expect_identical(result$algorithm_used, method)
    expect_equal(nrow(result$selected_locations), 4)
  }
  expect_error(tool$run_udl(field, n_new_samples = 4, max_iter = 101), "no greater than 100")
})

test_that("linear inference rejects a saturated fit instead of returning missing predictions", {
  model <- BayesianDeepLearning$new()
  training <- data.frame(x = c(0, 1, 0), y = c(0, 0, 1), id = 1:3, target = c(10, 11, 14))
  expect_error(model$fit_model(list(covariates = NULL), training),
               "Insufficient complete observations to estimate residual uncertainty", class = "BDLError")
})

test_that("ensemble voting aligns member CRS and returns actual sites", {
  square <- rbind(c(-1, -1), c(1, -1), c(1, 1), c(-1, 1), c(-1, -1))
  study <- sf::st_sf(geometry = sf::st_sfc(sf::st_polygon(list(square)), crs = 4326))
  first <- sf::st_as_sf(data.frame(x = c(-0.8, 0.7), y = c(-0.7, 0.7)),
                       coords = c("x", "y"), crs = 4326)
  other <- sf::st_as_sf(data.frame(x = c(-0.6, 0.8), y = c(-0.8, 0.6)),
                       coords = c("x", "y"), crs = 4326)
  fixture_class <- R6::R6Class("EnsembleCRSFixture", inherit = MLSampling, public = list(
    run_bdl = function(...) list(selected_locations = first),
    run_rf_optimization = function(...) list(selected_locations = sf::st_transform(other, 3857))
  ))
  result <- fixture_class$new()$run_ensemble(list(boundary = study), data.frame(), 2)
  expect_identical(sf::st_crs(result$selected_locations), sf::st_crs(study))
  expect_true(all(lengths(sf::st_within(result$selected_locations, study)) == 1L))
  candidates <- rbind(sf::st_coordinates(first), sf::st_coordinates(other))
  chosen <- sf::st_coordinates(result$selected_locations)
  expect_true(all(apply(chosen, 1, function(row) any(rowSums(sweep(candidates, 2, row)^2) < 1e-10))))
})
