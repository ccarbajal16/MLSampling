make_spatial_design_field <- function() {
  shell <- cbind(c(0, 12, 12, 0, 0), c(0, 0, 12, 12, 0))
  boundary <- sf::st_sf(geometry = sf::st_sfc(sf::st_polygon(list(shell)), crs = 32618))
  positions <- expand.grid(x = c(2, 6, 10), y = c(2, 6, 10))
  list(boundary = boundary, locations = sf::st_as_sf(positions, coords = c("x", "y"), crs = 32618))
}

test_that("spatial search modes return unique, interior, unobserved locations", {
  field <- make_spatial_design_field()
  existing <- data.frame(x = 6, y = 6)
  for (method in c("random", "greedy", "genetic", "simulated_annealing")) {
    result <- select_spatial_design(field, existing, 3, method)
    expect_equal(nrow(result), 3L)
    expect_false(anyDuplicated(sf::st_coordinates(result)) > 0)
    expect_true(all(lengths(sf::st_within(result, field$boundary)) == 1L))
    expect_false(any(sf::st_coordinates(result)[, "X"] == 6 &
                     sf::st_coordinates(result)[, "Y"] == 6))
  }
  expect_error(select_spatial_design(field, existing, 10, "greedy"), class = "OptimizationError")
})

test_that("greedy design starts farthest from the previous point", {
  field <- make_spatial_design_field()
  result <- select_spatial_design(field, data.frame(x = 2, y = 2), 1, "greedy")
  expect_equal(unname(sf::st_coordinates(result)), matrix(c(10, 10), nrow = 1))
})
