skip_if_not_installed("lme4")
skip_on_cran()

data(mtcars)
m1 <- lme4::lmer(wt ~ cyl + (1 | gear), data = mtcars)
m2 <- lme4::glmer(vs ~ cyl + (1 | gear), data = mtcars, family = "binomial")
m3 <- lme4::lmer(wt ~ cyl + mpg + (1 | gear), data = mtcars)

test_that("model_parameters.mixed", {
  params <- model_parameters(m3, keep = "^cyl", effects = "fixed")
  expect_identical(dim(params), c(1L, 10L))
  expect_message({
    params <- model_parameters(m3, keep = "^abc", effects = "fixed")
  }, regexp = "pattern defined")
  expect_identical(dim(params), c(3L, 10L))

  params <- model_parameters(m1, ci_method = "normal", effects = "fixed")
  expect_identical(c(nrow(params), ncol(params)), c(2L, 10L))
  expect_equal(params$CI_high, c(1.6373105660317, 0.554067677205595), tolerance = 1e-3)

  params <- model_parameters(m1, ci_method = "wald", effects = "fixed")
  expect_identical(c(nrow(params), ncol(params)), c(2L, 10L))
  expect_equal(params$CI_high, c(1.68181, 0.56083), tolerance = 1e-3)

  params <- model_parameters(
    m1,
    ci = c(0.8, 0.9),
    ci_method = "normal",
    effects = "fixed"
  )
  expect_identical(c(nrow(params), ncol(params)), c(2L, 11L))
  expect_equal(
    params$CI_high_0.8,
    c(1.29595665381331, 0.502185700948862),
    tolerance = 1e-3
  )
  expect_equal(
    params$CI_high_0.9,
    c(1.47875781798108, 0.529969433080186),
    tolerance = 1e-3
  )

  params <- model_parameters(m1, ci_method = "normal", effects = "fixed")
  lme4_ci <- na.omit(as.data.frame(confint(m1, method = "Wald")))
  expect_equal(params$CI_low, lme4_ci$`2.5 %`, tolerance = 1e-4)

  params <- model_parameters(m1, ci = c(0.8, 0.9), ci_method = "wald", effects = "fixed")
  expect_identical(c(nrow(params), ncol(params)), c(2L, 11L))
  expect_equal(params$CI_high_0.8, c(1.31154, 0.50455), tolerance = 1e-3)
  expect_equal(params$CI_high_0.9, c(1.50707, 0.53427), tolerance = 1e-3)

  params <- model_parameters(m2, effects = "fixed")
  expect_identical(c(nrow(params), ncol(params)), c(2L, 10L))

  model <- lme4::glmer(vs ~ drat + cyl + (1 | gear), data = mtcars, family = "binomial")
  params <- model_parameters(model, effects = "fixed")
  cs <- coef(summary(model))
  expect_identical(c(nrow(params), ncol(params)), c(3L, 10L))
  expect_named(
    params,
    c(
      "Parameter",
      "Coefficient",
      "SE",
      "CI",
      "CI_low",
      "CI_high",
      "z",
      "df_error",
      "p",
      "Effects"
    )
  )
  expect_identical(params$Parameter, rownames(cs))
})


test_that("model_parameters.mixed bootstrap", {
  skip_on_os("mac")
  skip_on_cran()
  set.seed(123)
  suppressWarnings(expect_message(
    {
      params <- model_parameters(m1, bootstrap = TRUE, iterations = 100)
    },
    regex = "only returns"
  ))
  expect_equal(params$Coefficient, c(0.60496, 0.41412), tolerance = 1e-3)
})


test_that("model_parameters.mixed-random", {
  params <- model_parameters(m1, effects = "random", group_level = TRUE)
  expect_identical(c(nrow(params), ncol(params)), c(3L, 9L))
  expect_identical(
    as.vector(params$Parameter),
    c("(Intercept)", "(Intercept)", "(Intercept)")
  )
  expect_identical(as.vector(params$Level), c("3", "4", "5"))
  expect_equal(params$Coefficient, c(0.1692, 0.0566, -0.2259), tolerance = 1e-2)
})

test_that("model_parameters.mixed-random, grouplevel", {
  params <- model_parameters(m1, effects = "grouplevel")
  expect_identical(c(nrow(params), ncol(params)), c(3L, 9L))
  expect_identical(
    as.vector(params$Parameter),
    c("(Intercept)", "(Intercept)", "(Intercept)")
  )
  expect_identical(as.vector(params$Level), c("3", "4", "5"))
  expect_equal(params$Coefficient, c(0.1692, 0.0566, -0.2259), tolerance = 1e-2)
})

test_that("model_parameters.mixed-random, grouplevel factor labels", {
  dat <- transform(lme4::sleepstudy, treatment = factor(ifelse(Days > 4, "1", "0")))
  model <- lme4::lmer(Reaction ~ treatment + (1 + treatment | Subject), data = dat)
  params <- model_parameters(model, effects = "grouplevel")
  pretty_labels <- attr(params, "pretty_labels")
  treatment_labels <- pretty_labels[grepl("^treatment", names(pretty_labels))]

  expect_length(treatment_labels, length(unique(dat$Subject)))
  expect_identical(
    as.character(treatment_labels),
    rep("treatment [1]", length(treatment_labels))
  )
})

test_that("model_parameters.mixed-ran_pars", {
  params <- model_parameters(m1, effects = "random")
  expect_identical(c(nrow(params), ncol(params)), c(2L, 8L))
  expect_identical(as.vector(params$Parameter), c("SD (Intercept)", "SD (Observations)"))
  expect_equal(params$Coefficient, c(0.27049, 0.59385), tolerance = 1e-2)
})

test_that("model_parameters.mixed-all", {
  params <- model_parameters(m1, effects = "all")
  expect_identical(c(nrow(params), ncol(params)), c(4L, 11L))
  expect_identical(
    as.vector(params$Parameter),
    c("(Intercept)", "cyl", "SD (Intercept)", "SD (Observations)")
  )
  expect_equal(
    params$Coefficient,
    c(0.65112, 0.40418, 0.27049, 0.59385),
    tolerance = 1e-2
  )
})

test_that("model_parameters.mixed-all_pars", {
  params <- model_parameters(m1, effects = "all", group_level = TRUE)
  expect_identical(c(nrow(params), ncol(params)), c(5L, 12L))
  expect_identical(
    as.vector(params$Parameter),
    c("(Intercept)", "cyl", "(Intercept)", "(Intercept)", "(Intercept)")
  )
  expect_equal(as.vector(params$Level), c(NA, NA, "3", "4", "5"), ignore_attr = TRUE)
  expect_equal(
    params$Coefficient,
    c(0.65112, 0.40418, 0.16923, 0.05663, -0.22586),
    tolerance = 1e-2
  )
})


data("qol_cancer")
qol_cancer <- cbind(qol_cancer, demean(qol_cancer, select = c("phq4", "QoL"), by = "ID"))
model <- lme4::lmer(QoL ~ time + phq4_within + phq4_between + (1 | ID), data = qol_cancer)

withr::with_options(
  list(.suggest_satterthwaite_for_lmerMod = TRUE),
  test_that("model_parameters.mixed", {
    expect_message(
      {
        mp <- model_parameters(model, effects = "fixed", wb_component = TRUE)
      },
      regex = "`ci_method = \"satterthwaite\"`",
      fixed = TRUE
    )
    mp2 <- model_parameters(model, effects = "fixed", wb_component = FALSE)
    expect_identical(
      mp$Component,
      c("rewb-contextual", "rewb-contextual", "within", "between")
    )
    expect_null(mp2$Component)

    # check that satterthwaite is not default
    expect_equal(
      mp2$t,
      coef(summary(model))[, "t value"],
      ignore_attr = TRUE,
      tolerance = 1e-4
    )

    expect_snapshot(
      print(model_parameters(model, effects = "fixed", ci_method = "satterthwaite")),
      variant = snapshot_variant()
    )
  })
)


test_that("print-model_parameters-1", {
  expect_snapshot(
    model_parameters(model, effects = "fixed", wb_component = TRUE),
    variant = snapshot_variant()
  )
  expect_snapshot(
    model_parameters(model, effects = "fixed", wb_component = FALSE),
    variant = snapshot_variant()
  )
})

test_that("print-model_parameters-2", {
  skip_if_not_installed("merDeriv")
  expect_snapshot(
    model_parameters(m1, effects = "all", wb_component = TRUE),
    variant = snapshot_variant()
  )
  expect_snapshot(
    model_parameters(m1, effects = "all", wb_component = FALSE),
    variant = snapshot_variant()
  )

  expect_snapshot(
    model_parameters(m1, effects = "fixed", include_info = TRUE, wb_component = TRUE),
    variant = snapshot_variant()
  )
  expect_snapshot(
    model_parameters(m1, effects = "fixed", include_info = TRUE, wb_component = FALSE),
    variant = snapshot_variant()
  )
})


test_that("model_parameters.mixed-vcov-dpoMatrix", {
  skip_if_not_installed("Matrix")
  V <- new(
    "dpoMatrix",
    Dim = c(2L, 2L),
    Dimnames = list(c("(Intercept)", "cyl"), c("(Intercept)", "cyl")),
    x = c(0.624032495462007, 0, -0.0754659378026634, 0.0248470215836204),
    uplo = "U",
    factors = list()
  )
  params <- model_parameters(m1, vcov = V)
  expect_equal(params$SE, c(0.79, 0.1576, 0.2404, 0.0794), tolerance = 1e-2)
})


test_that("model_parameters.mixed-boot-iterations", {
  set.seed(123)
  out <- ci(m1, method = "boot", iterations = 20)
  set.seed(123)
  params <- suppressMessages(suppressWarnings(model_parameters(
    m1,
    ci_method = "boot",
    iterations = 20,
    effects = "fixed"
  )))
  expect_equal(params$CI_low, out$CI_low, tolerance = 1e-5)

  set.seed(123)
  out <- suppressMessages(suppressWarnings(lme4::confint.merMod(
    m1,
    parm = "theta_",
    method = "boot",
    nsim = 20,
    oldNames = FALSE
  )))
  set.seed(123)
  params <- suppressMessages(suppressWarnings(model_parameters(
    m1,
    ci_method = "boot",
    iterations = 20,
    effects = "random"
  )))
  expect_equal(params$CI_low, unname(out[, 1]), tolerance = 1e-5)
})


test_that("model_parameters.glmer, Wald CIs of random effects, #890", {
  skip_if_not_installed("merDeriv")
  # supported family: CIs equal the delta-method CIs from merDeriv
  m_bin <- lme4::glmer(
    cbind(incidence, size - incidence) ~ period + (1 | herd),
    data = lme4::cbpp,
    family = binomial()
  )
  out <- model_parameters(m_bin, effects = "random", ci_random = TRUE, ci_method = "wald")
  vv <- suppressMessages(stats::vcov(m_bin, full = TRUE, ranpar = "sd"))
  est <- as.data.frame(lme4::VarCorr(m_bin))$sdcor
  se <- sqrt(vv[grep("^cov_", colnames(vv)), grep("^cov_", colnames(vv))])
  z <- stats::qnorm(0.975)
  expect_equal(out$CI_low, exp(log(est) - z * se / est), tolerance = 1e-4, ignore_attr = TRUE)
  expect_equal(out$CI_high, exp(log(est) + z * se / est), tolerance = 1e-4, ignore_attr = TRUE)

  # unsupported family: no CIs, but an informative message
  dat <- data.frame(
    y = c(
      1.2, 1.4, 1.1, 2.3, 2.1, 2.6, 3.4, 3.1, 3.9, 1.8, 1.7, 2.2,
      2.9, 3.3, 2.7, 1.5, 1.9, 1.3
    ),
    g = gl(6, 3)
  )
  m_gam <- suppressWarnings(
    lme4::glmer(y ~ 1 + (1 | g), data = dat, family = Gamma(link = "log"))
  )
  expect_message(
    model_parameters(m_gam, effects = "random", ci_random = TRUE, ci_method = "wald"),
    regexp = "binomial and Poisson"
  )
})
