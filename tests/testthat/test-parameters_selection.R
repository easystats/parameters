test_that("select_parameters", {
  model <- lm(mpg ~ ., data = mtcars)
  x <- select_parameters(model)
  expect_equal(n_parameters(model) - n_parameters(x), 7)
})

test_that("select_parameters, gamsel", {
  skip_if_not_installed("gamsel")

  set.seed(123)
  x <- matrix(rnorm(300 * 6), ncol = 6)
  y <- 2 * x[, 1] + sin(2 * x[, 2]) + x[, 3]^2 + rnorm(300, sd = 0.5)
  fit <- gamsel::gamsel(x, y)
  nms <- paste0("x", 1:6)

  # first point of the path: no predictor is selected
  out <- select_parameters(fit, index = 1)
  expect_identical(out$Parameter, paste0("V", 1:6))
  expect_identical(out$Type, rep("excluded", 6))

  # least penalized point: true predictors are selected, x2 and x3 nonlinear
  out <- select_parameters(fit, variable_names = nms)
  expect_identical(out$Parameter, nms)
  expect_identical(out$Type[2:3], c("nonlinear", "nonlinear"))
  expect_false(out$Type[1] == "excluded")
  expect_identical(attributes(out)$index, length(fit$lambdas))

  # "linear" type: only the linear component is non-zero
  types <- vapply(
    seq_along(fit$lambdas),
    function(i) paste(select_parameters(fit, index = i)$Type, collapse = ","),
    character(1)
  )
  expect_true(any(grepl("linear", types, fixed = TRUE)))
  expect_true(any(grepl("nonlinear", types, fixed = TRUE)))

  expect_error(select_parameters(fit, index = 1000), regex = "index")
  expect_error(select_parameters(fit, variable_names = "a"), regex = "variable_names")

  # cross-validated model
  cv_fit <- gamsel::cv.gamsel(x, y, nfolds = 5)
  out_1se <- select_parameters(cv_fit, variable_names = nms)
  expect_identical(attributes(out_1se)$lambda, cv_fit$lambda.1se)
  expect_identical(out_1se$Type[2:3], c("nonlinear", "nonlinear"))
  out_min <- select_parameters(cv_fit, lambda = "lambda.min")
  expect_identical(attributes(out_min)$lambda, cv_fit$lambda.min)
  expect_identical(
    out_min$Type,
    select_parameters(cv_fit$gamsel.fit, index = cv_fit$index.min)$Type
  )
  expect_error(select_parameters(cv_fit, lambda = "lambda"), regex = "lambda")
})
