skip_if_not_installed("datawizard")

test_that("standardize_both keeps raw and adds standardized columns, basic", {
  m <- lm(mpg ~ disp * wt + gear, data = mtcars)
  raw <- model_parameters(m)
  out <- model_parameters(m, standardize = "basic", standardize_both = TRUE)
  std <- model_parameters(m, standardize = "basic")

  expect_identical(out$Parameter, raw$Parameter)
  expect_equal(out$Coefficient, raw$Coefficient, tolerance = 1e-8)
  expect_equal(out$SE, raw$SE, tolerance = 1e-8)
  expect_equal(out$CI_low, raw$CI_low, tolerance = 1e-8)
  expect_equal(out$CI_high, raw$CI_high, tolerance = 1e-8)
  expect_equal(out$p, raw$p, tolerance = 1e-8)
  expect_equal(out$Std_Coefficient, std$Std_Coefficient, tolerance = 1e-8)
  expect_equal(out$Std_CI_low, std$CI_low, tolerance = 1e-8)
  expect_equal(out$Std_CI_high, std$CI_high, tolerance = 1e-8)
  expect_identical(
    colnames(out)[(match("p", colnames(out)) + 1):ncol(out)],
    c("Std_Coefficient", "Std_CI_low", "Std_CI_high")
  )
})

test_that("standardize_both works with refit, and default output is unchanged", {
  m <- lm(mpg ~ disp + wt, data = mtcars)
  out <- model_parameters(m, standardize = "refit", standardize_both = TRUE)
  std <- model_parameters(m, standardize = "refit")
  expect_equal(out$Coefficient, model_parameters(m)$Coefficient, tolerance = 1e-8)
  expect_equal(out$Std_Coefficient, std$Coefficient, tolerance = 1e-8)
  expect_equal(out$Std_CI_low, std$CI_low, tolerance = 1e-8)

  expect_identical(
    colnames(model_parameters(m, standardize = "basic")),
    colnames(model_parameters(m, standardize = "basic", standardize_both = FALSE))
  )
  # without standardize, the argument has no effect
  expect_identical(
    colnames(model_parameters(m, standardize_both = TRUE)),
    colnames(model_parameters(m))
  )
})

test_that("standardize_both exponentiates raw and standardized coefficients", {
  m <- glm(am ~ disp + wt, data = mtcars, family = binomial())
  out <- model_parameters(
    m,
    standardize = "basic",
    standardize_both = TRUE,
    exponentiate = TRUE,
    ci_method = "wald"
  )
  # basic standardization by hand: slopes times SD of the predictors
  s <- c(1, sd(mtcars$disp), sd(mtcars$wt))
  b <- coef(summary(m))
  z <- stats::qnorm(0.975)
  expect_equal(out$Std_Coefficient[-1], unname(exp(b[, 1] * s))[-1], tolerance = 1e-6)
  expect_equal(out$Std_CI_low[-1], unname(exp((b[, 1] - z * b[, 2]) * s))[-1], tolerance = 1e-6)
  expect_equal(out$Std_CI_high[-1], unname(exp((b[, 1] + z * b[, 2]) * s))[-1], tolerance = 1e-6)
  expect_equal(out$Coefficient, exp(coef(m)), ignore_attr = TRUE, tolerance = 1e-8)
})

test_that("standardize_both keeps all intervals for several ci levels", {
  m <- lm(mpg ~ disp + wt, data = mtcars)
  out <- model_parameters(m, ci = c(0.8, 0.9), standardize = "refit", standardize_both = TRUE)
  d <- as.data.frame(scale(mtcars[c("mpg", "disp", "wt")]))
  ref <- lm(mpg ~ disp + wt, data = d)
  for (level in c(0.8, 0.9)) {
    ci <- stats::confint(ref, level = level)
    expect_equal(out[[paste0("Std_CI_low_", level)]], unname(ci[, 1]), tolerance = 1e-6)
    expect_equal(out[[paste0("Std_CI_high_", level)]], unname(ci[, 2]), tolerance = 1e-6)
  }
})

test_that("standardize_both prints raw and standardized columns", {
  m <- lm(mpg ~ disp + wt, data = mtcars)
  out <- model_parameters(m, standardize = "basic", standardize_both = TRUE)
  fmt <- format(out)
  expect_true(all(c("Coefficient", "Std. Coef.") %in% colnames(fmt)))
  expect_true(any(grepl("Std", colnames(fmt), fixed = TRUE) & grepl("CI", colnames(fmt), fixed = TRUE)))
})
