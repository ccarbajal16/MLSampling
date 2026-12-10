# Geometry-only sampling methods. No model is fitted by these routines.
spatial_sampling_points <- function(points, boundary) {
  boundary <- if (inherits(boundary, "SpatVector")) sf::st_as_sf(boundary) else boundary
  result <- if (inherits(points, "SpatVector")) sf::st_as_sf(points) else points
  if (!inherits(result, "sf")) {
    result <- sf::st_as_sf(result, coords = c("x", "y"), crs = sf::st_crs(boundary))
  }
  if (!isTRUE(sf::st_crs(result) == sf::st_crs(boundary))) {
    if (is.na(sf::st_crs(result))) stop(SpatialError("Sampling locations require a CRS"))
    result <- sf::st_transform(result, sf::st_crs(boundary))
  }
  result
}

select_spatial_design <- function(field_data, existing_samples, n, method, max_iter = NULL) {
  boundary <- if (inherits(field_data$boundary, "SpatVector")) sf::st_as_sf(field_data$boundary) else field_data$boundary
  points <- spatial_sampling_points(field_data$locations, boundary)
  points <- points[!duplicated(sf::st_coordinates(points)), , drop = FALSE]
  points <- points[lengths(sf::st_intersects(points, boundary)) > 0L, , drop = FALSE]
  existing <- NULL
  if (!is.null(existing_samples) && nrow(existing_samples)) {
    existing <- spatial_sampling_points(existing_samples, boundary)
    points <- points[lengths(sf::st_equals(points, existing)) == 0L, , drop = FALSE]
  }
  if (!is.numeric(n) || length(n) != 1L || !is.finite(n) || n < 1L || n != floor(n)) {
    stop(OptimizationError("n_new_samples must be a positive integer"))
  }
  n_candidates <- nrow(points)
  if (n_candidates < n) stop(OptimizationError("Not enough unique candidate locations"))
  if (n_candidates == n) return(points)

  if (method == "random") {
    return(points[sample.int(n_candidates, n), , drop = FALSE])
  }

  prior_distance <- if (is.null(existing)) NULL else {
    previous <- matrix(as.numeric(sf::st_distance(points, existing)), nrow = n_candidates)
    apply(previous, 1L, min)
  }
  if (method == "greedy") {
    if (is.null(prior_distance)) {
      coordinates <- sf::st_coordinates(points)
      center <- apply(coordinates, 2L, function(v) mean(range(v)))
      current <- -rowSums(sweep(coordinates, 2L, center)^2)
    } else {
      current <- prior_distance
    }
    indices <- integer(n)
    for (i in seq_len(n)) {
      indices[i] <- which.max(current)
      distance <- as.numeric(sf::st_distance(points, points[indices[i], , drop = FALSE]))
      current <- if (i == 1 && is.null(prior_distance)) distance else pmin(current, distance)
      current[indices[seq_len(i)]] <- -Inf
    }
    return(points[indices, , drop = FALSE])
  }

  score <- function(idx) {
    distances <- if (is.null(prior_distance)) numeric() else prior_distance[idx]
    if (length(idx) > 1L) {
      within <- matrix(as.numeric(sf::st_distance(points[idx, , drop = FALSE])), nrow = length(idx))
      distances <- c(distances, within[upper.tri(within)])
    }
    if (length(distances)) min(distances) else 0
  }
  swap <- function(idx) {
    other <- setdiff(seq_len(n_candidates), idx)
    idx[sample.int(length(idx), 1L)] <- other[sample.int(length(other), 1L)]
    idx
  }
  if (method == "genetic") {
    population <- replicate(8L, sample.int(n_candidates, n), simplify = FALSE)
    for (i in seq_len(if (is.null(max_iter)) 8L else max_iter)) {
      elite <- population[order(vapply(population, score, numeric(1)), decreasing = TRUE)[1:3]]
      offspring <- lapply(seq_len(5L), function(j) {
        parents <- sample.int(length(elite), 2L)
        pool <- unique(c(elite[[parents[1L]]], elite[[parents[2L]]]))
        swap(pool[sample.int(length(pool), n)])
      })
      population <- c(elite, offspring)
    }
    winner <- population[[which.max(vapply(population, score, numeric(1)))]]
  } else if (method == "simulated_annealing") {
    current <- winner <- sample.int(n_candidates, n)
    current_score <- best <- score(current)
    initial_temperature <- max(1, current_score)
    for (i in seq_len(if (is.null(max_iter)) 32L else max_iter)) {
      trial <- swap(current)
      trial_score <- score(trial)
      temperature <- initial_temperature * 0.9^(i - 1L)
      if (trial_score >= current_score || stats::runif(1L) < exp((trial_score - current_score) / temperature)) {
        current <- trial
        current_score <- trial_score
      }
      if (trial_score > best) {
        best <- trial_score
        winner <- trial
      }
    }
  } else {
    stop(OptimizationError(paste("Unsupported spatial design:", method)))
  }
  points[winner, , drop = FALSE]
}

select_covariate_design <- function(field_data, existing_samples, n) {
  if (is.null(field_data$covariates)) {
    return(select_spatial_design(field_data, existing_samples, n, "greedy"))
  }
  points <- spatial_sampling_points(field_data$locations, field_data$boundary)
  points <- points[!duplicated(sf::st_coordinates(points)), , drop = FALSE]
  points <- points[lengths(sf::st_intersects(points, field_data$boundary)) > 0L, , drop = FALSE]
  existing <- if (is.null(existing_samples) || !nrow(existing_samples)) NULL else {
    spatial_sampling_points(existing_samples, field_data$boundary)
  }
  if (!is.null(existing)) points <- points[lengths(sf::st_equals(points, existing)) == 0L, , drop = FALSE]
  extract_features <- function(places) {
    raster_crs <- sf::st_crs(terra::crs(field_data$covariates))
    coords <- sf::st_coordinates(sf::st_transform(places, raster_crs))[, 1:2, drop = FALSE]
    covariates <- terra::extract(field_data$covariates, coords)
    if (!all(vapply(covariates, is.numeric, logical(1)))) {
      stop(OptimizationError("Covariate maximin requires numeric raster layers"))
    }
    as.matrix(covariates)
  }
  features <- extract_features(points)
  finite <- rowSums(!is.finite(features)) == 0L
  points <- points[finite, , drop = FALSE]
  features <- features[finite, , drop = FALSE]
  if (nrow(points) < n) stop(OptimizationError("Not enough candidates with complete covariates"))
  spread <- apply(features, 2L, stats::sd)
  varying <- is.finite(spread) & spread > 0
  if (!any(varying)) {
    field_data$locations <- points
    return(select_spatial_design(field_data, existing_samples, n, "greedy"))
  }
  center <- colMeans(features)[varying]
  scale_features <- function(x) {
    sweep(sweep(x[, varying, drop = FALSE], 2L, center), 2L, spread[varying], "/")
  }
  features <- scale_features(features)
  distance <- function(v) rowSums(sweep(features, 2L, v)^2)
  baseline <- if (!is.null(existing)) {
    x <- scale_features(extract_features(existing))
    x[rowSums(!is.finite(x)) == 0L, , drop = FALSE]
  } else NULL
  has_previous <- !is.null(baseline) && nrow(baseline) > 0L
  current <- if (has_previous) {
    Reduce(pmin, lapply(seq_len(nrow(baseline)), function(i) distance(baseline[i, ])))
  } else -rowSums(features^2)
  selected <- integer(n)
  for (i in seq_len(n)) {
    selected[i] <- which.max(current)
    separation <- distance(features[selected[i], ])
    current <- if (i == 1L && !has_previous) separation else pmin(current, separation)
    current[selected[seq_len(i)]] <- -Inf
  }
  points[selected, , drop = FALSE]
}
