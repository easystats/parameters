test_that("tinyplot.parameters_model works", {
  skip_if_not_installed("tinyplot", minimum_version = "0.7.0")

  model <- lm(mpg ~ wt + cyl + gear, data = mtcars)
  result <- model_parameters(model)

  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())
  expect_no_error(tinyplot::tinyplot(result))
  expect_no_error(tinyplot::tinyplot(result, sort = TRUE, zero = FALSE, flip = FALSE))
  out <- withVisible(tinyplot::tinyplot(result))
  expect_false(out$visible)
  expect_identical(out$value, result)
})


test_that("tinyplot.parameters_model keeps random effects of mixed models", {
  skip_if_not_installed("tinyplot", minimum_version = "0.7.0")
  skip_if_not_installed("lme4")

  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())

  data("sleepstudy", package = "lme4")
  model <- lme4::lmer(Reaction ~ Days + (1 | Subject), data = sleepstudy)
  result <- model_parameters(model)

  # random effects have no standard errors, but they are no longer filtered
  # out - they are passed through to the plot, without any message
  expect_true(any(is.na(as.data.frame(result)$SE)))
  expect_no_message(tinyplot::tinyplot(result))
  expect_no_error(tinyplot::tinyplot(result))
})


test_that("tinyplot.parameters_model facets over components", {
  skip_if_not_installed("tinyplot", minimum_version = "0.7.0")
  skip_if_not_installed("MASS")

  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())

  data("housing", package = "MASS")
  model <- MASS::polr(Sat ~ Infl + Type + Cont, weights = Freq, data = housing, Hess = TRUE)
  result <- model_parameters(model)
  expect_setequal(as.data.frame(result)$Component, c("alpha", "beta"))

  # multiple components are faceted, not dropped, so no message is emitted
  expect_no_message(tinyplot::tinyplot(result))
  expect_no_error(tinyplot::tinyplot(result))

  # `component` restricts the plot to a single component, instead of faceting
  expect_no_error(tinyplot::tinyplot(result, component = "beta"))
  expect_no_error(tinyplot::tinyplot(result, component = "alpha"))
})


test_that("tinyplot.parameters_model facets over zero-inflation components", {
  skip_if_not_installed("tinyplot", minimum_version = "0.7.0")
  skip_if_not_installed("pscl")

  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())

  data("bioChemists", package = "pscl")
  model <- pscl::zeroinfl(art ~ fem + mar | kid5, data = bioChemists)
  result <- model_parameters(model)
  expect_no_message(tinyplot::tinyplot(result))
  expect_no_error(tinyplot::tinyplot(result))
  expect_no_error(tinyplot::tinyplot(result, component = "conditional"))
})


test_that("tinyplot.parameters_model show_intercept works", {
  skip_if_not_installed("tinyplot", minimum_version = "0.7.0")

  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())

  model <- lm(mpg ~ wt + cyl, data = mtcars)
  result <- model_parameters(model)
  expect_true("(Intercept)" %in% as.data.frame(result)$Parameter)
  # the intercept is dropped by default, but can be requested
  expect_no_error(tinyplot::tinyplot(result))
  expect_no_error(tinyplot::tinyplot(result, show_intercept = TRUE))
})


test_that("tinyplot.parameters_model handles exponentiated coefficients", {
  skip_if_not_installed("tinyplot", minimum_version = "0.7.0")

  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())

  model <- glm(am ~ wt + hp, data = mtcars, family = "binomial")
  result <- model_parameters(model, exponentiate = TRUE)
  # the reference line moves to one, and the axis is labelled accordingly
  expect_true(isTRUE(attr(result, "exponentiate")))
  expect_identical(attr(result, "coefficient_name"), "Odds Ratio")
  expect_no_error(tinyplot::tinyplot(result))
  expect_no_error(tinyplot::tinyplot(result, zero = FALSE))
})


test_that("tinyplot.parameters_model handles special models", {
  skip_if_not_installed("tinyplot", minimum_version = "0.7.0")
  skip_if_not_installed("nnet")
  skip_if_not_installed("MASS")

  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())

  # multinomial models have duplicated parameter names across response levels
  model <- nnet::multinom(Species ~ Sepal.Width, data = iris, trace = FALSE)
  result <- model_parameters(model)
  expect_no_error(tinyplot::tinyplot(result))

  # ordinal models have components, but no conditional component
  model <- MASS::polr(Species ~ Sepal.Width, data = iris, Hess = TRUE)
  result <- model_parameters(model)
  expect_no_error(tinyplot::tinyplot(result))
})


test_that("tinyplot.parameters_model ignores reserved arguments", {
  skip_if_not_installed("tinyplot", minimum_version = "0.7.0")

  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())

  model <- lm(mpg ~ wt + cyl, data = mtcars)
  result <- model_parameters(model)
  expect_message(tinyplot::tinyplot(result, ymin = 1), regexp = "were ignored")
  expect_message(tinyplot::tinyplot(result, data = mtcars), regexp = "were ignored")
})


test_that("tinyplot.parameters_model errors on unplottable objects", {
  skip_if_not_installed("tinyplot", minimum_version = "0.7.0")

  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())

  model <- lm(mpg ~ wt + cyl, data = mtcars)
  result <- model_parameters(model)

  # required columns are missing
  broken <- as.data.frame(result)
  broken$CI_low <- NULL
  class(broken) <- class(result)
  expect_error(tinyplot::tinyplot(broken), regexp = "columns are missing")

  # no non-missing coefficients are left to plot
  empty <- result
  empty$Coefficient <- NA_real_
  expect_error(tinyplot::tinyplot(empty), regexp = "coefficient or confidence interval")
})


test_that("tinyplot.parameters_simulate works", {
  skip_if_not_installed("tinyplot", minimum_version = "0.7.0.99")

  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())

  set.seed(123)
  model <- lm(mpg ~ wt + drat + factor(am), data = mtcars)
  result <- simulate_parameters(model)

  expect_no_error(tinyplot::tinyplot(result))
  out <- withVisible(tinyplot::tinyplot(result))
  expect_false(out$visible)
  expect_identical(out$value, result)
})


test_that("tinyplot.parameters_simulate supports all plot types", {
  skip_if_not_installed("tinyplot", minimum_version = "0.7.0.99")

  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())

  set.seed(123)
  model <- lm(mpg ~ wt + drat, data = mtcars)
  result <- simulate_parameters(model)

  for (plot_type in c("density", "ridge", "violin", "boxplot", "jitter")) {
    expect_no_error(tinyplot::tinyplot(result, type = plot_type))
  }

  # the functional equivalents of the type strings are also accepted
  expect_no_error(tinyplot::tinyplot(result, type = tinyplot::type_density()))
  expect_no_error(tinyplot::tinyplot(result, type = tinyplot::type_ridge(scale = 1)))
})


test_that("tinyplot.parameters_simulate arguments work", {
  skip_if_not_installed("tinyplot", minimum_version = "0.7.0.99")

  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())

  set.seed(123)
  model <- lm(mpg ~ wt + drat, data = mtcars)
  result <- simulate_parameters(model)

  expect_no_error(tinyplot::tinyplot(result, zero = TRUE))
  expect_no_error(tinyplot::tinyplot(result, show_intercept = TRUE))
  # the reference line is drawn on the other axis for flipped interval types
  expect_no_error(tinyplot::tinyplot(result, zero = TRUE, type = "violin", flip = TRUE))

  # the model can be passed explicitly, instead of being looked up
  expect_no_error(tinyplot::tinyplot(result, data = model))

  # reserved arguments are ignored, with a message
  expect_message(tinyplot::tinyplot(result, ymin = 1), regexp = "were ignored")
})


test_that("tinyplot.parameters_simulate errors when the model does not match", {
  skip_if_not_installed("tinyplot", minimum_version = "0.7.0.99")

  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())

  set.seed(123)
  model <- lm(mpg ~ wt + drat, data = mtcars)
  result <- simulate_parameters(model)

  # a model with a different number of parameters cannot supply the draws
  other_model <- lm(mpg ~ cyl, data = mtcars)
  expect_error(
    tinyplot::tinyplot(result, data = other_model),
    regexp = "does not match this object"
  )
})


test_that("tinyplot.parameters_simulate handles multiple components", {
  skip_if_not_installed("tinyplot", minimum_version = "0.7.0.99")
  skip_if_not_installed("glmmTMB")

  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())

  data("Salamanders", package = "glmmTMB")
  set.seed(123)
  model <- glmmTMB::glmmTMB(
    count ~ spp + mined + (1 | site),
    ziformula = ~mined,
    family = poisson(),
    data = Salamanders
  )
  result <- simulate_parameters(model)

  # zero-inflation parameters keep their suffix, so they stay distinguishable
  expect_true(any(grepl("_zi$", as.data.frame(result)$Parameter)))
  expect_no_error(tinyplot::tinyplot(result))
  expect_no_error(tinyplot::tinyplot(result, component = "zero_inflated"))
})


test_that("tinyplot.parameters_simulate handles multinomial models", {
  skip_if_not_installed("tinyplot", minimum_version = "0.7.0.99")
  skip_if_not_installed("nnet")

  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())

  set.seed(123)
  model <- nnet::multinom(Species ~ Sepal.Width, data = iris, trace = FALSE)
  result <- simulate_parameters(model)
  expect_no_error(tinyplot::tinyplot(result))
})


test_that("tinyplot.parameters_model snapshots", {
  skip_on_cran()
  skip_if_not_installed("tinyplot", minimum_version = "0.7.0")
  skip_if_not_installed("vdiffr")

  model <- lm(mpg ~ wt + cyl + gear, data = mtcars)
  result <- model_parameters(model)
  vdiffr::expect_doppelganger("tinyplot-forest 1", function() tinyplot::tinyplot(result))
  vdiffr::expect_doppelganger("tinyplot-forest 2", function() {
    tinyplot::tinyplot(result, sort = TRUE)
  })

  model <- glm(am ~ wt + hp, data = mtcars, family = "binomial")
  result <- model_parameters(model, exponentiate = TRUE)
  vdiffr::expect_doppelganger("tinyplot-forest exponentiated", function() {
    tinyplot::tinyplot(result)
  })
})


test_that("tinyplot.parameters_model snapshots for multiple components", {
  skip_on_cran()
  skip_if_not_installed("tinyplot", minimum_version = "0.7.0")
  skip_if_not_installed("vdiffr")
  skip_if_not_installed("MASS")

  data("housing", package = "MASS")
  result <- model_parameters(
    MASS::polr(Sat ~ Infl + Type + Cont, weights = Freq, data = housing, Hess = TRUE)
  )
  vdiffr::expect_doppelganger("tinyplot-forest facets", function() {
    tinyplot::tinyplot(result)
  })
})
