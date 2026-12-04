skip_on_cran()
skip_if_not_installed("rstanarm")
skip_if_not_installed("posterior")
skip_if_not_installed("curl")
skip_if_offline()
skip_if_not_installed("httr2")

test_that("model_parameters.stanreg, random effect SDs and correlations", {
  m <- insight::download_model("stanreg_merMod_6")
  skip_if(is.null(m))

  draws <- as.data.frame(m)
  sd_int <- sqrt(draws[["Sigma[Subject:(Intercept),(Intercept)]"]])
  sd_days <- sqrt(draws[["Sigma[Subject:Days,Days]"]])
  cor_int_days <- draws[["Sigma[Subject:Days,(Intercept)]"]] / (sd_int * sd_days)

  out <- model_parameters(m, effects = "all")
  expect_identical(
    out$Parameter,
    c("(Intercept)", "Days", "SD (Intercept)", "SD (Days)", "Cor (Intercept~Days)")
  )
  expect_identical(out$Effects, c("fixed", "fixed", "random", "random", "random"))
  expect_identical(out$Group, c("", "", "Subject", "Subject", "Subject"))
  expect_equal(
    out$Median[3:5],
    c(stats::median(sd_int), stats::median(sd_days), stats::median(cor_int_days)),
    tolerance = 1e-8
  )
  expect_equal(
    out$CI_low[3:5],
    c(
      bayestestR::eti(sd_int)$CI_low,
      bayestestR::eti(sd_days)$CI_low,
      bayestestR::eti(cor_int_days)$CI_low
    ),
    tolerance = 1e-8
  )
  expect_false(anyNA(out$Rhat))
  expect_false(anyNA(out$ESS_tail))

  printed <- utils::capture.output(print(out))
  expect_true(any(grepl("SD (Intercept: Subject)", printed, fixed = TRUE)))
  expect_true(any(grepl("SD (Days: Subject)", printed, fixed = TRUE)))
  expect_true(any(grepl("Cor (Intercept~Days: Subject)", printed, fixed = TRUE)))

  # effects = "random" returns the SD and Cor rows only, and prints
  out <- model_parameters(m, effects = "random")
  expect_identical(
    out$Parameter,
    c("SD (Intercept)", "SD (Days)", "Cor (Intercept~Days)")
  )
  expect_identical(out$Group, c("Subject", "Subject", "Subject"))
  expect_no_error(utils::capture.output(print(out)))

  out <- model_parameters(m, effects = "random_variance")
  expect_identical(
    out$Parameter,
    c("SD (Intercept)", "SD (Days)", "Cor (Intercept~Days)")
  )

  # group-level estimates and the fixed-effects default are unchanged
  out <- model_parameters(m, effects = "random", group_level = TRUE)
  expect_identical(nrow(out), 36L)
  expect_true(all(startsWith(out$Parameter, "b[")))
  out <- model_parameters(m)
  expect_identical(out$Parameter, c("(Intercept)", "Days"))
})


test_that("model_parameters.stanreg, exponentiate leaves random effect SDs alone", {
  m <- insight::download_model("stanreg_merMod_1")
  skip_if(is.null(m))
  out1 <- model_parameters(m, effects = "all")
  out2 <- model_parameters(m, effects = "all", exponentiate = TRUE)
  expect_equal(out2$Median, c(exp(out1$Median[1:2]), out1$Median[3]), tolerance = 1e-8)
})


test_that("model_parameters.stanreg, SDs for more than one group", {
  set.seed(123)
  m <- suppressWarnings(rstanarm::stan_glmer(
    mpg ~ wt + (1 | cyl) + (1 | cyl:gear),
    data = mtcars,
    refresh = 0,
    seed = 123,
    chains = 2,
    iter = 500
  ))
  draws <- as.data.frame(m)

  out <- model_parameters(m, effects = "random")
  expect_identical(out$Parameter, c("SD (Intercept)", "SD (Intercept)"))
  expect_identical(out$Group, c("cyl:gear", "cyl"))
  expect_equal(
    out$Median,
    c(
      stats::median(sqrt(draws[["Sigma[cyl:gear:(Intercept),(Intercept)]"]])),
      stats::median(sqrt(draws[["Sigma[cyl:(Intercept),(Intercept)]"]]))
    ),
    tolerance = 1e-8
  )
})


test_that("model_parameters.stanreg, random effect SDs with other arguments", {
  m <- insight::download_model("stanreg_merMod_6")
  skip_if(is.null(m))

  # keep and drop filter fixed and random rows together
  out <- model_parameters(m, effects = "all", keep = "^Days$", verbose = FALSE)
  expect_identical(out$Parameter, "Days")
  out <- model_parameters(m, effects = "all", drop = "^SD", verbose = FALSE)
  expect_identical(out$Parameter, c("(Intercept)", "Days", "Cor (Intercept~Days)"))

  # one ROPE range per parameter, in the order of the fixed effects and Sigma[]
  out <- model_parameters(
    m,
    effects = "all",
    test = "rope",
    rope_range = list(c(-1, 1), c(-1, 1), c(-1, 1), c(-1, 1), c(-30, 30)),
    verbose = FALSE
  )
  draws <- as.data.frame(m)
  sd_days <- sqrt(draws[["Sigma[Subject:Days,Days]"]])
  expect_equal(
    out$ROPE_Percentage[4],
    bayestestR::rope(sd_days, range = c(-30, 30), ci = 0.95)$ROPE_Percentage,
    tolerance = 1e-8
  )
})


test_that("model_parameters.stanreg, random effect SDs for models not fit with MCMC", {
  set.seed(123)
  m <- suppressWarnings(rstanarm::stan_glmer(
    Reaction ~ Days + (Days | Subject),
    data = lme4::sleepstudy,
    algorithm = "meanfield",
    refresh = 0,
    seed = 123
  ))
  out <- model_parameters(m, effects = "random")
  expect_identical(
    out$Parameter,
    c("SD (Intercept)", "SD (Days)", "Cor (Intercept~Days)")
  )
  expect_equal(
    out$Median[2],
    stats::median(sqrt(as.data.frame(m)[["Sigma[Subject:Days,Days]"]])),
    tolerance = 1e-8
  )
})
