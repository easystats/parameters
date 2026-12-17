skip_if_not_installed("nlme")
skip_if_not_installed("lme4")

data("sleepstudy", package = "lme4")

model <- nlme::lme(Reaction ~ Days,
  random = ~ 1 + Days | Subject,
  data = sleepstudy
)

test_that("model_parameters.lme", {
  params <- model_parameters(model, effects = "fixed")
  expect_equal(params$SE, c(6.8245, 1.5458), tolerance = 1e-3)
  expect_equal(
    colnames(params),
    c("Parameter", "Coefficient", "SE", "CI", "CI_low", "CI_high", "t", "df_error", "p", "Effects")
  )
})

test_that("model_parameters.lme", {
  params <- model_parameters(model, effects = "all")
  expect_equal(params$Coefficient, c(251.4051, 10.46729, 24.74024, 5.9221, 0.066, 25.59184), tolerance = 1e-3)
  expect_equal(params$SE, c(6.82452, 1.54578, NA, NA, NA, NA), tolerance = 1e-3)
  expect_equal(
    colnames(params),
    c(
      "Parameter", "Coefficient", "SE", "CI", "CI_low", "CI_high", "t",
      "df_error", "p", "Effects", "Group"
    )
  )
})

test_that("model_parameters.lme, random effect correlation and group-level estimates", {
  # correlation of random effects is not rounded
  params <- model_parameters(model, effects = "random")
  expect_equal(
    params$Coefficient[params$Parameter == "Cor (Intercept~Days)"],
    stats::cov2cor(nlme::getVarCov(model))[2, 1],
    tolerance = 1e-6,
    ignore_attr = TRUE
  )

  # group-level estimates, without standard errors
  params <- model_parameters(model, effects = "random", group_level = TRUE)
  re <- nlme::ranef(model)
  expect_identical(nrow(params), 36L)
  expect_identical(params$Parameter, rep(c("(Intercept)", "Days"), each = 18))
  expect_identical(params$Level, rep(rownames(re), 2))
  expect_equal(params$Coefficient, c(re[["(Intercept)"]], re$Days), tolerance = 1e-8, ignore_attr = TRUE)
  expect_true(all(is.na(params$SE)))

  # nested grouping factors
  m_nested <- nlme::lme(distance ~ age, random = ~ 1 | Sex / Subject, data = nlme::Orthodont)
  params <- model_parameters(m_nested, effects = "random", group_level = TRUE)
  expect_identical(as.vector(table(params$Group)[c("Sex", "Subject")]), c(2L, 27L))
})

test_that("model_parameters.lme omits group-level confidence intervals when ci is NULL", {
  params <- model_parameters(model, effects = "all", group_level = TRUE, ci = NULL)

  expect_identical(as.vector(table(params$Effects)[c("fixed", "random")]), c(2L, 36L))
  expect_false(any(startsWith(names(params), "CI")))
})
