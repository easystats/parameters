skip_on_cran()
skip_if_not_installed("spaMM")
skip_if_not_installed("lme4")

test_that("model_parameters.HLfit, random effects", {
  m <- spaMM::fitme(Reaction ~ Days + (Days | Subject), data = lme4::sleepstudy)
  out <- model_parameters(m, effects = "random")
  expect_identical(
    out$Parameter,
    c("SD (Intercept)", "SD (Days)", "Cor (Intercept~Days)", "SD (Observations)")
  )
  expect_equal(out$Coefficient, c(23.7806, 5.7168, 0.0813, 25.5918), tolerance = 1e-3)
  expect_identical(out$Group, c("Subject", "Subject", "Subject", "Residual"))

  out <- model_parameters(m, effects = "all")
  expect_identical(unique(out$Effects), c("fixed", "random"))
  expect_identical(nrow(out), 6L)
  expect_identical(nrow(model_parameters(m)), 2L)
})
