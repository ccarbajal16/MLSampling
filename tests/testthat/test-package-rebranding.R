test_that("MLSampling exposes its current and backward-compatible constructors", {
  expect_identical(unname(getNamespaceName(asNamespace("MLSampling"))), "MLSampling")

  generator <- getExportedValue("MLSampling", "MLSampling")
  expect_s3_class(generator, "R6ClassGenerator")
  expect_identical(generator$classname, "MLSampling")
  expect_identical(getExportedValue("MLSampling", "SoilSamplingTool"), generator)

  expect_true(is.function(getExportedValue("MLSampling", "create_ml_sampling_tool")))
  expect_true(is.function(getExportedValue("MLSampling", "create_soil_sampling_tool")))
})

test_that("the legacy factory warns and still returns an MLSampling object", {
  factory <- getExportedValue("MLSampling", "create_soil_sampling_tool")
  expect_warning(tool <- factory(), "create_soil_sampling_tool\\(\\) is deprecated")
  expect_s3_class(tool, "MLSampling")
})
