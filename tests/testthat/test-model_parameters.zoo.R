test_that("model_parameters methods for zoo and Arima are registered (#746)", {
  expect_false(is.null(utils::getS3method("model_parameters", "zoo", optional = TRUE)))
  expect_false(is.null(utils::getS3method("model_parameters", "Arima", optional = TRUE)))
})
