skip_on_cran()
skip_if_not_installed("boot")

test_that("bootstrap summaries exponentiate estimates and intervals", {
  model <- glm(mpg ~ wt, data = mtcars, family = quasipoisson)
  set.seed(123)
  out <- bootstrap_parameters(model, iterations = 40, exponentiate = TRUE)
  draws <- attr(out, "boot_samples")
  raw <- bootstrap_parameters(draws)
  from_draws <- model_parameters(draws, exponentiate = TRUE)

  for (column in c("Coefficient", "CI_low", "CI_high")) {
    expect_identical(out[[column]], exp(raw[[column]]))
    expect_identical(from_draws[[column]], exp(raw[[column]]))
  }
  expect_identical(out$p, raw$p)
  expect_true(attr(out, "exponentiate"))
  expect_identical(attr(from_draws, "boot_samples"), draws)
})
