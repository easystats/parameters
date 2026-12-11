skip_on_cran()
skip_if_not_installed("lme4")

test_that("dof_betwithin works for numeric random slopes", {
  data("sleepstudy", package = "lme4")
  model <- lme4::lmer(Reaction ~ Days + (1 + Days | Subject), data = sleepstudy)
  out <- dof_betwithin(model)
  expect_named(out, c("(Intercept)", "Days"))
  # 18 clusters - 2 parameters - 1 intercept
  expect_equal(out[["Days"]], 15, tolerance = 1e-8)
  expect_equal(out[["(Intercept)"]], 180 - 18 - 2 - 1, tolerance = 1e-8)
})

test_that("dof_betwithin uses within df for factor random slopes (#192)", {
  set.seed(1)
  d <- expand.grid(id = factor(1:20), f = factor(c("a", "b", "c")), rep = 1:3)
  d$x <- rnorm(nrow(d))
  d$y <- rnorm(nrow(d)) + as.integer(d$f) * 0.3
  model <- suppressMessages(lme4::lmer(y ~ f + x + (1 + f | id), data = d))
  out <- dof_betwithin(model)
  expect_named(out, c("(Intercept)", "fb", "fc", "x"))
  # 20 clusters - 4 parameters - 1 intercept for the within effect
  expect_equal(out[["fb"]], 15, tolerance = 1e-8)
  expect_equal(out[["fc"]], 15, tolerance = 1e-8)
  expect_equal(out[["x"]], nrow(d) - 20 - 4 - 1, tolerance = 1e-8)
  expect_equal(out[["(Intercept)"]], nrow(d) - 20 - 4 - 1, tolerance = 1e-8)
})
