skip_on_cran()
skip_if_not_installed("lme4")

test_that("dof_betwithin works for numeric random slopes", {
  data("sleepstudy", package = "lme4")
  model <- lme4::lmer(Reaction ~ Days + (1 + Days | Subject), data = sleepstudy)
  out <- dof_betwithin(model)
  expect_named(out, c("(Intercept)", "Days"))
  # Days varies within Subject: 180 - 18 - 1; intercept: 18 - 1
  expect_equal(out[["Days"]], 161, tolerance = 1e-8)
  expect_equal(out[["(Intercept)"]], 17, tolerance = 1e-8)
})

test_that("dof_betwithin uses within df for factor random slopes (#192)", {
  set.seed(1)
  d <- expand.grid(id = factor(1:20), f = factor(c("a", "b", "c")), rep = 1:3)
  d$x <- rnorm(nrow(d))
  d$y <- rnorm(nrow(d)) + as.integer(d$f) * 0.3
  model <- suppressMessages(lme4::lmer(y ~ f + x + (1 + f | id), data = d))
  out <- dof_betwithin(model)
  expect_named(out, c("(Intercept)", "fb", "fc", "x"))
  # 180 observations - 20 clusters - 3 within columns
  expect_equal(out[["fb"]], 157, tolerance = 1e-8)
  expect_equal(out[["fc"]], 157, tolerance = 1e-8)
  expect_equal(out[["x"]], 157, tolerance = 1e-8)
  expect_equal(out[["(Intercept)"]], 19, tolerance = 1e-8)
})

# Reference: SAS/STAT PROC MIXED, repeated measures example with the
# Potthoff and Roy (1964) growth data (nlme::Orthodont), model
# `y = Gender Age Gender*Age`, `repeated / type=cs subject=Person`, default
# DDFM=BETWITHIN. "Type 3 Tests of Fixed Effects": Gender den DF 25, Age 79,
# Age*Gender 79.
# https://support.sas.com/documentation/cdl/en/statug/63962/HTML/default/statug_mixed_sect034.htm
test_that("dof_betwithin matches SAS PROC MIXED (Potthoff and Roy data)", {
  skip_if_not_installed("nlme")
  d <- as.data.frame(nlme::Orthodont)
  d$Subject <- factor(as.character(d$Subject))
  model <- lme4::lmer(distance ~ Sex * age + (1 | Subject), data = d, REML = FALSE)
  out <- dof_betwithin(model)
  expect_equal(out[["SexFemale"]], 25, ignore_attr = TRUE)
  expect_equal(out[["age"]], 79, ignore_attr = TRUE)
  expect_equal(out[["SexFemale:age"]], 79, ignore_attr = TRUE)
  expect_equal(
    model_parameters(model, ci_method = "betwithin", effects = "fixed")$df[2:4],
    c(25, 79, 79),
    ignore_attr = TRUE
  )
  # nlme containment df agree for the same model
  model_nlme <- nlme::lme(distance ~ Sex * age, random = ~ 1 | Subject, data = d, method = "ML")
  expect_equal(
    dof_betwithin(model)[-1],
    model_nlme$fixDF$X[-1],
    ignore_attr = TRUE
  )
})
