test_that("model_parameters method for zoo is registered (#746)", {
  expect_false(is.null(utils::getS3method("model_parameters", "zoo", optional = TRUE)))
  out <- model_parameters(stats::arima(datasets::lh, order = c(1, 0, 0)))
  expect_s3_class(out, "parameters_model")
})
