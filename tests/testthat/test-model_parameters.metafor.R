test_that("model_parameters.metafor", {
  skip_if_not_installed("metafor")
  test <- data.frame(
    estimate = c(0.111, 0.245, 0.8, 1.1, 0.03),
    std.error = c(0.05, 0.111, 0.001, 0.2, 0.01)
  )
  mydat <<- test
  model <- metafor::rma(yi = estimate, sei = std.error, data = mydat)
  params <- model_parameters(model)

  expect_identical(
    params$Parameter,
    c("Study 1", "Study 2", "Study 3", "Study 4", "Study 5", "Overall", "tau2", "tau", "I2", "H2")
  )
  expect_identical(
    colnames(params),
    c(
      "Parameter",
      "Coefficient",
      "SE",
      "CI",
      "CI_low",
      "CI_high",
      "z",
      "p",
      "Weight",
      "Effects",
      "Group",
      "Method"
    )
  )
  expect_equal(
    params$Coefficient,
    c(0.111, 0.245, 0.8, 1.1, 0.03, 0.43769, model$tau2, sqrt(model$tau2), model$I2, model$H2),
    tolerance = 1e-3
  )
  expect_equal(params$Weight, c(400, 81.16224, 1e+06, 25, 10000, NA, NA, NA, NA, NA), tolerance = 1e-3)
  # test message on unsupported arguments
  expect_warning(model_parameters(model, vcov = "vcovHC"), regex = "is not supported")
  # test standardize
  params <- model_parameters(model, standardize = "refit")
  expect_equal(
    params$Coefficient,
    c(0.111, 0.245, 0.8, 1.1, 0.03, -0.5613041),
    tolerance = 1e-3
  )
})

test_that("model_parameters.metafor, heterogeneity", {
  skip_if_not_installed("metafor")
  skip_if_not_installed("metadat")
  dat <- metafor::escalc(
    measure = "RR",
    ai = tpos,
    bi = tneg,
    ci = cpos,
    di = cneg,
    data = metadat::dat.bcg
  )
  dat$alloc <- ifelse(dat$alloc == "random", "random", "other")
  dat$allocation_indicator <- as.integer(dat$alloc == "random")
  d <<- dat
  het <- c("tau2", "tau", "I2", "H2")

  # no moderators, Q-profile confidence intervals (default for REML)
  model <- metafor::rma(yi, vi, data = d)
  params <- model_parameters(model, include_studies = FALSE)
  ci_ref <- stats::confint(model)$random
  expect_identical(params$Parameter, c("Overall", het))
  expect_identical(params$Effects, c("fixed", rep("random", 4)))
  expect_equal(
    params$Coefficient[-1],
    c(model$tau2, sqrt(model$tau2), model$I2, model$H2),
    tolerance = 1e-6,
    ignore_attr = TRUE
  )
  expect_equal(params$CI_low[-1], unname(ci_ref[, "ci.lb"]), tolerance = 1e-6)
  expect_equal(params$CI_high[-1], unname(ci_ref[, "ci.ub"]), tolerance = 1e-6)
  expect_true(all(is.na(params$SE[-1])))
  expect_true(all(is.na(params$p[-1])))

  # study rows are unchanged
  all_params <- model_parameters(model)
  expect_identical(nrow(all_params), model$k + 1L + 4L)
  expect_identical(all_params$Parameter[seq_len(model$k)], as.character(sprintf("Study %i", seq_len(model$k))))

  # other confidence level
  params <- model_parameters(model, ci = 0.9, include_studies = FALSE)
  ci_ref <- stats::confint(model, level = 90)$random
  expect_equal(params$CI_low[-1], unname(ci_ref[, "ci.lb"]), tolerance = 1e-6)

  # moderators, residual heterogeneity
  model <- metafor::rma(yi, vi, mods = ~ablat, data = d)
  params <- model_parameters(model, include_studies = FALSE)
  ci_ref <- stats::confint(model)$random
  expect_identical(params$Parameter, c("Overall", "ablat", het))
  expect_identical(params$Effects, c("fixed", "fixed", rep("random", 4)))
  expect_equal(params$Coefficient[params$Effects == "fixed"], unname(stats::coef(model)), tolerance = 1e-6)
  expect_equal(
    params$Coefficient[params$Effects == "random"],
    c(model$tau2, sqrt(model$tau2), model$I2, model$H2),
    tolerance = 1e-6
  )
  expect_equal(params$CI_low[params$Effects == "random"], unname(ci_ref[, "ci.lb"]), tolerance = 1e-6)
  expect_equal(params$CI_high[params$Effects == "random"], unname(ci_ref[, "ci.ub"]), tolerance = 1e-6)

  # format() and print() show the heterogeneity in a separate table
  out <- format(params)
  expect_named(out, c("fixed", "random"))
  expect_identical(out$random$Parameter, het)
  expect_output(print(params), "Random Effects")

  # A two-value numeric moderator still represents a contrast.
  model <- metafor::rma(yi, vi, mods = ~allocation_indicator, data = d)
  params <- model_parameters(model, include_studies = FALSE)
  expect_identical(params$Parameter, c("Overall", "allocation_indicator", het))
  expect_null(params$Subgroup)
  expect_equal(params$Coefficient[params$Effects == "fixed"], unname(stats::coef(model)), tolerance = 1e-6)

  # subgroups are printed separately, heterogeneity has an own table
  model <- metafor::rma(yi, vi, mods = ~alloc, data = d)
  params <- model_parameters(model, include_studies = FALSE)
  expect_identical(params$Parameter, c("Overall", "Overall", het))
  expect_equal(params$Coefficient[3:6], c(model$tau2, sqrt(model$tau2), model$I2, model$H2), tolerance = 1e-6)
  expect_identical(format(params)$random.Heterogeneity$Parameter, het)

  # other estimators
  model <- metafor::rma(yi, vi, data = d, method = "DL")
  params <- model_parameters(model, include_studies = FALSE)
  expect_equal(params$Coefficient[2], model$tau2, tolerance = 1e-6)
  expect_equal(params$CI_low[-1], unname(stats::confint(model)$random[, "ci.lb"]), tolerance = 1e-6)

  # no heterogeneity for fixed-effects models and standardized coefficients
  for (method in c("FE", "EE", "CE")) {
    model <- metafor::rma(yi, vi, data = d, method = method)
    params <- model_parameters(model, include_studies = FALSE)
    expect_identical(params$Parameter, "Overall")
    expect_null(params$Effects)
  }
  model <- metafor::rma(yi, vi, data = d)
  params <- model_parameters(model, standardize = "refit", include_studies = FALSE)
  expect_identical(params$Parameter, "Overall")
})
