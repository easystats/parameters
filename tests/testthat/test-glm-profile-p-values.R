test_that("GLM profile intervals retain the appropriate test p-values", {
  d <- mtcars[1:12, ]
  models <- list(
    glm(mpg ~ hp + qsec, data = d, family = gaussian()),
    glm(mpg ~ hp + qsec, data = d, family = Gamma("log")),
    glm(carb ~ hp + qsec, data = d, family = quasipoisson()),
    glm(carb ~ hp + qsec, data = d, family = poisson()),
    glm(vs ~ wt, data = mtcars, family = binomial())
  )
  for (model in models) {
    expected <- unname(summary(model)$coefficients[, 4])
    expect_equal(p_value(model, method = "profile")$p, expected, tolerance = 1e-8)
    expect_equal(model_parameters(model)$p, expected, tolerance = 1e-8)
  }
})
