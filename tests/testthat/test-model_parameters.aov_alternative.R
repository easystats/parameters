test_that("ANOVA effect-size footnotes follow the computed interval", {
  skip_if_not_installed("effectsize")
  model <- aov(Sepal.Length ~ Species, data = iris)
  default <- model_parameters(model, es_type = "eta", ci = 0.9)
  greater <- model_parameters(model, es_type = "eta", ci = 0.9, alternative = "g")
  less <- model_parameters(model, es_type = "eta", ci = 0.9, alternative = "l")
  two_sided <- model_parameters(
    model,
    es_type = "eta",
    ci = 0.9,
    alternative = "two.sided"
  )
  no_interval <- model_parameters(model, es_type = "eta")

  expect_identical(
    attr(default, "text_alternative"),
    "One-sided CIs: upper bound fixed at [1.00]."
  )
  expect_identical(attr(default, "text_alternative"), attr(greater, "text_alternative"))
  expect_identical(default$Eta2_CI_high, greater$Eta2_CI_high)
  expect_match(attr(less, "text_alternative"), "lower bound fixed at", fixed = TRUE)
  expect_null(attr(two_sided, "text_alternative"))
  expect_null(attr(no_interval, "text_alternative"))
})

test_that("ANOVA footnotes account for different bounds and missing intervals", {
  skip_if_not_installed("effectsize")
  model <- aov(Sepal.Length ~ Species, data = iris)
  mixed <- model_parameters(model, es_type = c("eta", "f"), ci = 0.9)
  residuals_only <- model_parameters(model, es_type = "eta", ci = 0.9, keep = "Residuals")

  expect_identical(mixed$Eta2_CI_high, c(1, NA))
  expect_identical(mixed$Cohens_f_CI_high, c(Inf, NA))
  expect_identical(
    attr(mixed, "text_alternative"),
    "One-sided CIs have fixed upper bounds."
  )
  expect_null(attr(residuals_only, "text_alternative"))
})

test_that("wide ANOVA tables retain one-sided effect-size footnotes", {
  skip_if_not_installed("effectsize")
  model <- aov(wt ~ cyl + Error(gear), data = mtcars)
  result <- model_parameters(
    model,
    es_type = "eta",
    ci = 0.9,
    table_wide = TRUE,
    verbose = FALSE
  )
  expect_match(attr(result, "text_alternative"), "upper bound fixed at", fixed = TRUE)
})

test_that("afex ANOVA footnotes follow the requested interval direction", {
  skip_on_cran()
  skip_if_not_installed("effectsize")
  skip_if_not_installed("afex")
  model <- suppressMessages(afex::aov_car(
    value ~ treatment + Error(id / phase),
    data = afex::obk.long,
    fun_aggregate = mean
  ))
  result <- model_parameters(
    model,
    es_type = "eta",
    ci = 0.9,
    alternative = "l",
    verbose = FALSE
  )
  expect_match(attr(result, "text_alternative"), "lower bound fixed at", fixed = TRUE)
})
