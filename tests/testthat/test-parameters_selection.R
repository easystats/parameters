test_that("select_parameters", {
  model <- lm(mpg ~ ., data = mtcars)
  x <- select_parameters(model)
  expect_equal(n_parameters(model) - n_parameters(x), 7)
})

test_that("select_parameters works for stanreg models with projpred (#688)", {
  skip_on_cran()
  skip_if_not_installed("rstanarm")
  skip_if_not_installed("projpred")

  model <- suppressWarnings(rstanarm::stan_glm(
    mpg ~ wt + cyl + hp + qsec + drat,
    data = mtcars,
    chains = 2,
    iter = 500,
    seed = 123,
    refresh = 0
  ))

  # projection with projected posterior draws
  set.seed(123)
  projection <- select_parameters(model, method = "forward", refit = FALSE)
  expect_s3_class(projection, "projection")
  terms <- projpred::predictor_terms(projection)
  expect_true("wt" %in% terms)
  expect_lt(length(terms), 5)
  expect_gt(nrow(as.matrix(projection)), 1)

  # refitted model uses the selected terms
  set.seed(123)
  best <- select_parameters(model, method = "forward")
  expect_s3_class(best, "stanreg")
  expect_setequal(insight::find_terms(best)$conditional, terms)

  # cross-validated selection returns a model, too
  set.seed(123)
  best_cv <- suppressWarnings(select_parameters(
    model,
    method = "forward",
    cross_validation = TRUE
  ))
  expect_s3_class(best_cv, "stanreg")
})
