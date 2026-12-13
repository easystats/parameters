skip_on_cran()
skip_if_not_installed("INLA")
skip_if(is.null(utils::getS3method(
  "get_parameters",
  "inla",
  optional = TRUE,
  envir = asNamespace("insight")
)))

withr::local_options(list(INLA.silent = TRUE))

m_gauss <- INLA::inla(
  extra ~ group,
  data = sleep,
  control.fixed = list(mean = 0, prec = 1 / 9),
  control.compute = list(config = TRUE)
)
m_binom <- INLA::inla(
  am ~ wt,
  data = mtcars,
  family = "binomial",
  control.compute = list(config = TRUE)
)


test_that("model_parameters.inla, Gaussian", {
  set.seed(123)
  out <- model_parameters(m_gauss)
  expect_identical(out$Parameter, c("(Intercept)", "group2"))
  expect_true(all(c("Median", "CI", "CI_low", "CI_high", "pd") %in% colnames(out)))
  expect_identical(out$Prior_Distribution, c("uniform", "normal"))
  expect_identical(out$Prior_Scale, c(NA, 3))

  # compare with the summary of INLA
  ref <- m_gauss$summary.fixed
  expect_lt(max(abs(out$CI_low - ref[["0.025quant"]])), 0.15)
  expect_lt(max(abs(out$CI_high - ref[["0.975quant"]])), 0.15)
  expect_lt(max(abs(out$Median - ref[["0.5quant"]])), 0.15)

  out <- model_parameters(m_gauss, priors = FALSE)
  expect_false(any(grepl("Prior", colnames(out), fixed = TRUE)))
  expect_output(print(model_parameters(m_gauss, test = "pd")), "Normal [(]0 [+]- 3[)]")
})


test_that("model_parameters.inla, arguments", {
  set.seed(123)
  out <- model_parameters(
    m_gauss,
    centrality = "mean",
    dispersion = TRUE,
    ci = c(0.8, 0.95),
    ci_method = "hdi",
    test = c("pd", "rope"),
    rope_range = c(-0.5, 0.5)
  )
  expect_true(all(c("Mean", "SD", "CI_low_0.8", "CI_high_0.95", "pd", "ROPE_Percentage") %in% colnames(out)))
  expect_lt(max(abs(out$Mean - m_gauss$summary.fixed$mean)), 0.15)
  expect_lt(max(abs(out$SD - m_gauss$summary.fixed$sd)), 0.1)

  # default ROPE is 0.1 * SD of the response
  out <- model_parameters(m_gauss, test = "rope", ci = NULL, verbose = FALSE)
  expect_true("ROPE_Percentage" %in% colnames(out))
  out2 <- model_parameters(
    m_gauss,
    test = "rope",
    ci = NULL,
    rope_range = 0.1 * sd(sleep$extra) * c(-1, 1),
    verbose = FALSE
  )
  expect_lt(max(abs(out$ROPE_Percentage - out2$ROPE_Percentage)), 0.03)

  out <- model_parameters(m_gauss, centrality = "all", test = NULL, ci = 0.9)
  expect_true(all(c("Median", "Mean", "MAP", "CI_low", "CI_high") %in% colnames(out)))
  expect_identical(unique(out$CI), 0.9)

  out <- model_parameters(m_gauss, drop = "Intercept", test = NULL)
  expect_identical(out$Parameter, "group2")
})


test_that("model_parameters.inla, binomial", {
  set.seed(123)
  out <- model_parameters(m_binom, test = c("pd", "rope"))
  expect_identical(out$Parameter, c("(Intercept)", "wt"))
  expect_lt(max(abs(out$Median - m_binom$summary.fixed[["0.5quant"]])), 0.5)
  expect_equal(out$Prior_Scale[2], 1 / sqrt(0.001), tolerance = 1e-4)

  out_exp <- model_parameters(m_binom, exponentiate = TRUE, test = "pd")
  expect_lt(max(abs(log(out_exp$Median) - out$Median)), 0.5)

  # logit link: default ROPE is 0.1 * pi / sqrt(3)
  out <- model_parameters(m_binom, test = "rope", ci = NULL)
  ref <- bayestestR::rope(
    insight::get_parameters(m_binom, verbose = FALSE),
    range = bayestestR::rope_range(m_binom),
    ci = 1
  )
  expect_lt(max(abs(out$ROPE_Percentage - ref$ROPE_Percentage)), 0.03)
})


test_that("model_parameters.inla, Bayes factors need bayestestR support", {
  has_bf <- !is.null(utils::getS3method(
    "bayesfactor_parameters",
    "inla",
    optional = TRUE,
    envir = asNamespace("bayestestR")
  ))
  set.seed(123)
  if (has_bf) {
    out <- model_parameters(m_gauss, test = "bf", verbose = FALSE)
    expect_true("BF" %in% colnames(out))
    expect_true(is.na(out$BF[1]))
  } else {
    expect_warning(model_parameters(m_gauss, test = "bf"), regex = "newer version")
    out <- suppressWarnings(model_parameters(m_gauss, test = "bf"))
    expect_false("BF" %in% colnames(out))
  }
})


test_that("standard_error.inla and p_value.inla", {
  set.seed(123)
  out <- standard_error(m_gauss)
  expect_identical(out$Parameter, c("(Intercept)", "group2"))
  expect_equal(out$SE, m_gauss$summary.fixed$sd, tolerance = 1e-8)

  out <- p_value(m_gauss)
  expect_identical(out$Parameter, c("(Intercept)", "group2"))
  pd <- 1 - INLA::inla.pmarginal(0, m_gauss$marginals.fixed[["group2"]])
  expect_lt(abs(out$p[2] - 2 * (1 - pd)), 0.03)
})
