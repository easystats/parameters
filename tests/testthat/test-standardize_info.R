test_that("standardize_info", {
  skip_if_not_installed("datawizard")
  skip_if_not_installed("nlme")
  skip_if_not_installed("lme4")
  fm1 <- nlme::lme(mpg ~ cyl, mtcars, random = ~ 1 | gear)
  fm2 <- nlme::gls(mpg ~ cyl, mtcars)

  i1 <- standardize_info(fm1)
  i2 <- standardize_info(fm2)
  expect_equal(i1$Deviation_Response_Basic, c(sd(mtcars$mpg), sd(mtcars$mpg)), tolerance = 1e-3)
  expect_equal(i2$Deviation_Response_Basic, c(sd(mtcars$mpg), sd(mtcars$mpg)), tolerance = 1e-3)
  expect_equal(i1$Deviation_Basic, c(0, sd(mtcars$cyl)), tolerance = 1e-3)
  expect_equal(i2$Deviation_Basic, c(0, sd(mtcars$cyl)), tolerance = 1e-3)
})

test_that("standardize_info, smart response deviation for two factors", {
  data(mtcars)
  d <- mtcars
  d$gear <- factor(d$gear)
  d$carb <- factor(d$carb)
  d$w <- d$qsec / 10
  m <- lm(mpg ~ gear + wt + carb, data = d)
  out <- standardize_info(m)
  at_gear <- d$mpg[d$gear == "3"]
  at_carb <- d$mpg[d$carb == "1"]
  expect_equal(
    out$Deviation_Response_Smart,
    c(sd(d$mpg), rep(sd(at_gear), 2), sd(d$mpg), rep(sd(at_carb), 5)),
    tolerance = 1e-6
  )

  # robust, with weights
  m <- lm(mpg ~ gear + wt + carb, data = d, weights = w)
  out <- standardize_info(m, robust = TRUE)
  expect_equal(
    out$Deviation_Response_Smart[c(2, 3, 5, 9)],
    rep(
      c(
        datawizard::weighted_mad(at_gear, d$w[d$gear == "3"]),
        datawizard::weighted_mad(at_carb, d$w[d$carb == "1"])
      ),
      each = 2
    ),
    tolerance = 1e-6
  )
})
