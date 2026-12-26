skip_if_not_installed("bife")

test_that("model_parameters.bifeAPEs() returns Wald confidence intervals", {
  data("psid", package = "bife")
  mod <- bife::bife(LFP ~ AGE + I(INCH / 1000) + KID1 + KID2 + KID3 | ID, data = psid)
  apes <- bife::get_APEs(mod)

  out <- model_parameters(apes)
  expect_true(all(c("CI", "CI_low", "CI_high") %in% colnames(out)))
  est <- apes$delta
  se <- sqrt(diag(apes$vcov))
  expect_equal(out$CI_low, unname(est - stats::qnorm(0.975) * se), tolerance = 1e-8)
  expect_equal(out$CI_high, unname(est + stats::qnorm(0.975) * se), tolerance = 1e-8)
  expect_equal(unique(out$CI), 0.95)

  out90 <- model_parameters(apes, ci = 0.9)
  expect_equal(out90$CI_low, unname(est - stats::qnorm(0.95) * se), tolerance = 1e-8)

  out_noci <- model_parameters(apes, ci = NULL)
  expect_false("CI_low" %in% colnames(out_noci))
})

test_that("model_parameters.summary.bifeAPEs() matches model_parameters.bifeAPEs()", {
  data("psid", package = "bife")
  mod <- bife::bife(LFP ~ AGE + I(INCH / 1000) + KID1 + KID2 + KID3 | ID, data = psid)
  apes <- bife::get_APEs(mod)

  out <- model_parameters(summary(apes))
  expect_equal(out, model_parameters(apes), tolerance = 1e-8)
  expect_true(all(c("CI", "CI_low", "CI_high") %in% colnames(out)))

  out90 <- model_parameters(summary(apes), ci = 0.9)
  expect_equal(out90, model_parameters(apes, ci = 0.9), tolerance = 1e-8)
  expect_false("CI_low" %in% colnames(model_parameters(summary(apes), ci = NULL)))
})
