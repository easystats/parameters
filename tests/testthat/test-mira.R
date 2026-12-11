skip_if_not_installed("mice", minimum_version = "3.20.0")
data("nhanes2", package = "mice")
imp <- mice::mice(nhanes2, printFlag = FALSE)
fit <- with(data = imp, exp = lm(bmi ~ age + hyp + chl))

mp1 <- model_parameters(fit)
mp2 <- summary(mice::pool(fit))

test_that("param", {
  expect_identical(mp1$Parameter, as.vector(mp2$term))
})

test_that("coef", {
  expect_equal(mp1$Coefficient, mp2$estimate, tolerance = 1e-3)
})

test_that("se", {
  expect_equal(mp1$SE, mp2$std.error, tolerance = 1e-3)
})

test_that("model_parameters.mira ignores arguments that are set internally", {
  skip_if_not_installed("mice")
  imp <- mice::mice(mice::nhanes2, printFlag = FALSE, seed = 1)
  fit <- with(imp, lm(chl ~ age + bmi))
  mp <- model_parameters(fit)
  expect_no_error({
    mp2 <- model_parameters(fit, bootstrap = FALSE)
  })
  expect_equal(mp2$Coefficient, mp$Coefficient, tolerance = 1e-8)
  positional <- model_parameters(
    fit, 0.95, FALSE, NULL, NULL, NULL, TRUE, "all",
    bootstrap = FALSE
  )
  expect_identical(positional, model_parameters(fit, effects = "all"))
  expect_no_error(model_parameters(fit, iterations = 5, merge_by = "Parameter", standardize = NULL))
  expect_message(
    {
      mp3 <- model_parameters(fit, bootstrap = TRUE)
    },
    "Bootstrapping is not available",
    fixed = TRUE
  )
  expect_equal(mp3$Coefficient, mp$Coefficient, tolerance = 1e-8)
})
