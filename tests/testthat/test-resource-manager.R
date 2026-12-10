test_that("resource manager measures R heap in MiB", {
  manager <- create_resource_manager()
  before <- manager$check_memory()
  allocation <- numeric(2 * 1024^2)
  after <- manager$check_memory()

  expect_gt(after - before, 8)
  expect_length(allocation, 2 * 1024^2)
})

test_that("resource manager batches rows and one-dimensional inputs", {
  manager <- create_resource_manager()
  data <- data.frame(x = 1:5, y = 6:10)
  expect_equal(
    unname(manager$process_in_batches(data, rowSums, batch_size = 2, combine_fn = c)),
    rowSums(data)
  )
  expect_equal(
    manager$process_in_batches(1:5, sum, batch_size = 2, combine_fn = c),
    c(3, 7, 5)
  )
  expect_equal(
    manager$process_in_batches(as.list(1:3), length, batch_size = 2, combine_fn = c),
    c(2L, 1L)
  )
})

test_that("empty inputs never call the batch callback", {
  manager <- create_resource_manager()
  callback <- function(x) stop("should not be called")

  expect_identical(
    manager$process_in_batches(integer(), callback, combine_fn = NULL),
    list()
  )
  expect_identical(
    manager$process_in_batches(data.frame(x = integer()), callback),
    NULL
  )
})

test_that("NULL batch results are retained and malformed sizes are rejected", {
  manager <- create_resource_manager()
  expect_identical(
    manager$process_in_batches(1:3, function(x) NULL, batch_size = 2, combine_fn = NULL),
    list(NULL, NULL)
  )
  for (size in list(0, -1, 1.5, NA_real_, Inf, c(1, 2), "2")) {
    expect_error(
      manager$process_in_batches(1:3, identity, batch_size = size),
      "batch_size must be a positive whole number"
    )
  }
})
