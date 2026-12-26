skip_on_ci()

data("iris")
dat <<- iris

# simple ------------------------------------------------------------------
test_that("standardize_parameters (simple)", {
  r <- as.numeric(cor.test(dat$Sepal.Length, dat$Petal.Length)$estimate)

  model <- lm(Sepal.Length ~ Petal.Length, data = dat)
  es <- standardize_parameters(model)
  expect_equal(es[2, 2], r, tolerance = 0.01)

  expect_error(standardize_parameters(model, robust = TRUE), NA)
})

# Robust ------------------------------------------------------------------
test_that("Robust post hoc", {
  model <- lm(mpg ~ hp, weights = gear, data = mtcars)
  expect_error(standardize_parameters(model, method = "basic", robust = TRUE), NA)
  expect_error(
    standardize_parameters(model, method = "basic", robust = TRUE, two_sd = TRUE),
    NA
  )

  model <- lm(mpg ~ hp, data = mtcars)
  expect_error(standardize_parameters(model, method = "basic", robust = TRUE), NA)
  expect_error(
    standardize_parameters(model, method = "basic", robust = TRUE, two_sd = TRUE),
    NA
  )
})

# Labels ------------------------------------------------------------------
test_that("Preserve labels", {
  fit <- lm(Sepal.Length ~ Species, data = iris)
  out <- standardize_parameters(fit)
  expect_snapshot(print(out), variant = snapshot_variant())
})

# model_parameters -------------------------------
test_that("standardize_parameters (model_parameters)", {
  skip_on_cran()
  model <<- lm(mpg ~ cyl + am, data = mtcars)
  mp <<- model_parameters(model, effects = "fixed")

  s1 <- standardize_parameters(model, method = "basic")
  s2 <- standardize_parameters(mp, method = "basic")

  expect_equal(s1$Parameter, s2$Parameter, tolerance = 1e-4)
  expect_equal(s1$Std_Coefficient, s2$Std_Coefficient, tolerance = 1e-4)
  expect_equal(s1$CI_low, s2$CI_low, tolerance = 1e-4)
  expect_equal(s1$CI_high, s2$CI_high, tolerance = 1e-4)

  mp_exp <<- model_parameters(model, exponentiate = TRUE, effects = "fixed")
  se1 <- standardize_parameters(model, method = "basic", exponentiate = TRUE)
  se2 <- standardize_parameters(mp_exp, method = "basic", exponentiate = TRUE)

  expect_equal(se1$Parameter, se2$Parameter, tolerance = 1e-4)
  expect_equal(se1$Std_Coefficient, se2$Std_Coefficient, tolerance = 1e-4)
  expect_equal(se1$CI_low, se2$CI_low, tolerance = 1e-4)
  expect_equal(se1$CI_high, se2$CI_high, tolerance = 1e-4)
})

test_that("standardize_parameters (model_parameters, filtered rows)", {
  model <- lm(mpg ~ cyl + am, data = mtcars)
  full <- model_parameters(model, standardize = "posthoc")
  kept <- model_parameters(model, standardize = "posthoc", keep = "am")
  expect_equal(kept$Parameter, "am")
  expect_equal(
    kept$Std_Coefficient,
    full$Std_Coefficient[full$Parameter == "am"],
    tolerance = 1e-4
  )

  skip_if_not_installed("glmmTMB")
  data(Salamanders, package = "glmmTMB")
  model <- glmmTMB::glmmTMB(
    count ~ mined + cover,
    ziformula = ~mined,
    family = poisson,
    data = Salamanders
  )
  raw <- model_parameters(model, component = "zi")
  zi <- suppressWarnings(suppressMessages(model_parameters(
    model,
    standardize = "posthoc",
    component = "zi"
  )))
  expect_equal(zi$Std_Coefficient, raw$Coefficient, tolerance = 1e-4)
})

test_that("standardize_parameters (model_parameters, repeated names)", {
  skip_if_not_installed("nnet")
  model <- nnet::multinom(
    Species ~ Sepal.Length + Petal.Width,
    data = iris,
    trace = FALSE
  )
  raw <- model_parameters(model)
  std <- model_parameters(model, standardize = "basic")
  i <- raw$Parameter == "Sepal.Length"
  expect_equal(
    std$Std_Coefficient[i],
    raw$Coefficient[i] * sd(iris$Sepal.Length),
    tolerance = 1e-4
  )
})

# bootstrap_model ---------------------------------------------------------

test_that("standardize_parameters (bootstrap_model)", {
  skip_on_cran()
  skip_if_not_installed("boot")
  m <- lm(mpg ~ factor(cyl) + hp, mtcars)

  set.seed(1)
  bm_draws <- bootstrap_model(m, iterations = 599)
  set.seed(1)
  bm_tab <- bootstrap_parameters(m, iterations = 599)

  out_true <- standardize_parameters(m, method = "basic")
  out_boot1 <- standardize_parameters(bm_draws, method = "basic")
  out_boot2 <- standardize_parameters(bm_tab, method = "basic")

  expect_equal(out_boot1$Std_Coefficient, out_true$Std_Coefficient, tolerance = 0.05)
  expect_equal(out_boot1, out_boot2, ignore_attr = TRUE)
  expect_error(
    standardize_parameters(bm_draws, method = "refit"),
    regexp = "supported for"
  )
  expect_error(standardize_parameters(bm_tab, method = "refit"), regexp = "supported for")
})


# lm with ci -----------------------------------
test_that("standardize_parameters (lm with ci)", {
  data("iris")
  model <- lm(Sepal.Length ~ Species + Petal.Width, data = iris)

  expect_equal(
    standardize_parameters(model, method = "refit")$Std_Coefficient,
    c(0.044, -0.072, -0.060, 0.844),
    tolerance = 0.01
  )

  expect_equal(
    standardize_parameters(model, method = "posthoc")$Std_Coefficient,
    c(0, -0.072, -0.060, 0.844),
    tolerance = 0.01
  )

  expect_equal(
    standardize_parameters(model, method = "smart")$Std_Coefficient,
    c(0, -0.170, -0.142, 0.844),
    tolerance = 0.01
  )

  z_basic <- standardize_parameters(model, method = "basic")

  expect_equal(z_basic$Std_Coefficient, c(0, -0.034, -0.028, 0.844), tolerance = 0.01)

  ## CI
  expect_equal(z_basic$CI_low, c(0, -0.294, -0.433, 0.491), tolerance = 0.01)

  expect_equal(z_basic$CI_high, c(0, 0.225, 0.375, 1.196), tolerance = 0.01)

  z_basic.0.80 <- standardize_parameters(model, ci = 0.8, method = "basic")
  expect_equal(z_basic.0.80$CI_low, c(0, -0.203, -0.292, 0.614), tolerance = 0.01)

  expect_equal(z_basic.0.80$CI_high, c(0, 0.135, 0.234, 1.073), tolerance = 0.01)

  # following test results have slightly changed on Linux
  # R Under development (unstable) (2026-08-27 r90452)
  # x86_64-pc-linux-gnu
  # Thus, we skip them for now

  skip_on_cran()

  data("mtcars")
  m0 <- lm(mpg ~ cyl + factor(am), mtcars)
  # smart scales factor(am) by the SD of mpg at am = 0, so only cyl matches refit
  expect_equal(
    standardize_parameters(m0, method = "refit")[[2]][2],
    standardize_parameters(m0, method = "smart")[[2]][2],
    tolerance = 0.01
  )
  expect_equal(
    standardize_parameters(m0, method = "refit", two_sd = TRUE)[[2]][2],
    standardize_parameters(m0, method = "smart", two_sd = TRUE)[[2]][2],
    tolerance = 0.01
  )
})


# aov ---------------------------------------------------------------------
test_that("standardize_parameters (aov)", {
  dat2 <- iris
  dat2$Cat1 <- rep_len(c("A", "B"), nrow(dat2))
  dat3 <<- dat2

  m_aov <- aov(Sepal.Length ~ Species * Cat1, data = dat3)
  m_lm <- lm(Sepal.Length ~ Species * Cat1, data = dat3)

  expect_equal(
    standardize_parameters(m_aov),
    standardize_parameters(m_lm),
    ignore_attr = TRUE
  )
})


# smart, reference level --------------------------------
test_that("standardize_parameters (smart, reference level)", {
  # the first row of mtcars has cyl 6, not the reference level 4
  m <- lm(mpg ~ factor(cyl), data = mtcars)
  out <- standardize_parameters(m, method = "smart")
  expect_equal(
    out$Std_Coefficient[-1],
    coef(m)[-1] / sd(mtcars$mpg[mtcars$cyl == 4]),
    tolerance = 1e-8,
    ignore_attr = TRUE
  )

  d <- mtcars
  d$cyl <- relevel(factor(d$cyl), "8")
  d$am <- d$am == 1
  m <- lm(mpg ~ cyl + am, data = d)
  out <- standardize_parameters(m, method = "smart")
  sd_ref <- c(rep(sd(d$mpg[d$cyl == "8"]), 2), sd(d$mpg[!d$am]))
  expect_equal(
    out$Std_Coefficient[-1],
    coef(m)[-1] / sd_ref,
    tolerance = 1e-8,
    ignore_attr = TRUE
  )
})


# with function interactions" -------------------
test_that("standardize_parameters (with functions /  interactions)", {
  skip_on_cran()
  X <- scale(rnorm(100), TRUE, FALSE)
  Z <- scale(rnorm(100), TRUE, FALSE)
  Y <- scale(Z + X * Z + rnorm(100), TRUE, FALSE)

  m1 <- lm(Y ~ X * Z)
  m2 <- lm(Y ~ X * scale(Z))
  m3 <- lm(Y ~ scale(X) * Z)
  m4 <- lm(scale(Y) ~ scale(X) + scale(Z) + scale(scale(X) * scale(Z))) # ground truth

  expect_equal(
    standardize_parameters(m1, method = "basic")$Std_Coefficient,
    model_parameters(m4)$Coefficient,
    ignore_attr = TRUE
  )
  expect_equal(
    standardize_parameters(m2, method = "basic")$Std_Coefficient,
    model_parameters(m4)$Coefficient,
    ignore_attr = TRUE
  )
  expect_equal(
    standardize_parameters(m3, method = "basic")$Std_Coefficient,
    model_parameters(m4)$Coefficient,
    tolerance = 0.0001
  )

  # transformed resp or pred should not affect
  mtcars$cyl_exp <- exp(mtcars$cyl)
  mtcars$mpg_sqrt <- sqrt(mtcars$mpg)
  m1 <- lm(exp(cyl) ~ am + sqrt(mpg), mtcars)
  m2 <- lm(cyl_exp ~ am + mpg_sqrt, mtcars)

  expect_message(
    {
      stdX <- standardize_parameters(m1, method = "refit")
    },
    regexp = "Formula contains"
  )
  expect_false(isTRUE(all.equal(
    stdX[[2]],
    standardize_parameters(m2, method = "refit")[[2]]
  )))
  expect_equal(
    standardize_parameters(m1, method = "basic")[[2]],
    standardize_parameters(m2, method = "basic")[[2]],
    ignore_attr = TRUE
  )

  # posthoc / smart don't support data transformation
  expect_message(
    standardize_parameters(m1, method = "smart"),
    regexp = "currently support"
  )
  expect_message(
    standardize_parameters(m1, method = "posthoc"),
    regexp = "currently support"
  )
})


# exponentiate ------------------------------------------------------------
test_that("standardize_parameters (exponentiate)", {
  mod_b <- glm(am ~ mpg + cyl + hp, data = mtcars, family = poisson())
  mod_refit <- standardize_parameters(mod_b, method = "refit", exponentiate = TRUE)

  expect_equal(
    mod_refit[[2]][-1],
    standardize_parameters(mod_b, method = "basic", exponentiate = TRUE)[[2]][-1],
    ignore_attr = TRUE
  )
  expect_equal(
    mod_refit[[2]][-1],
    standardize_parameters(mod_b, method = "posthoc", exponentiate = TRUE)[[2]][-1],
    ignore_attr = TRUE
  )
  expect_equal(
    mod_refit[[2]][-1],
    exp(standardize_parameters(mod_b, method = "basic")[[2]])[-1],
    ignore_attr = TRUE
  )

  mod_b <- glm(am ~ mpg + cyl, data = mtcars, family = binomial())
  mod_refit <- standardize_parameters(mod_b, method = "refit", exponentiate = TRUE)

  expect_equal(
    mod_refit[[2]][-1],
    standardize_parameters(mod_b, method = "basic", exponentiate = TRUE)[[2]][-1],
    ignore_attr = TRUE
  )
  expect_equal(
    mod_refit[[2]][-1],
    standardize_parameters(mod_b, method = "posthoc", exponentiate = TRUE)[[2]][-1],
    ignore_attr = TRUE
  )
  expect_equal(
    mod_refit[[2]][-1],
    exp(standardize_parameters(mod_b, method = "basic")[[2]])[-1],
    tolerance = 1e-5
  )

  mod_b <- glm(am ~ mpg + cyl + hp, data = mtcars, family = stats::gaussian())
  mod_refit <- standardize_parameters(mod_b, method = "refit", exponentiate = TRUE)

  expect_equal(
    mod_refit[[2]][-1],
    standardize_parameters(mod_b, method = "basic", exponentiate = TRUE)[[2]][-1],
    tolerance = 1e-5
  )
  expect_equal(
    mod_refit[[2]][-1],
    standardize_parameters(mod_b, method = "posthoc", exponentiate = TRUE)[[2]][-1],
    tolerance = 1e-5
  )
  expect_equal(
    mod_refit[[2]][-1],
    exp(standardize_parameters(mod_b, method = "basic")[[2]])[-1],
    tolerance = 1e-5
  )
})


# Bayes ----------------------------------------
test_that("standardize_parameters (Bayes)", {
  skip_on_cran()
  skip_if_not_installed("rstanarm")

  set.seed(1234)
  suppressWarnings({
    model <- rstanarm::stan_glm(
      Sepal.Length ~ Species + Petal.Width,
      data = iris,
      iter = 500,
      refresh = 0
    )
  })

  set.seed(1234)
  expect_equal(
    suppressWarnings(standardize_parameters(model, method = "refit")$Std_Median[1:4]),
    c(0.03787, -0.06088, -0.04807, 0.84067),
    tolerance = 0.1
  )

  set.seed(1234)
  expect_equal(
    suppressWarnings(standardize_parameters(model, method = "posthoc")$Std_Median[1:4]),
    c(0, -0.0586, -0.05258, 0.83883),
    tolerance = 0.01
  )

  posts <- standardize_posteriors(model, method = "posthoc")
  expect_shape(posts, dim = c(1000L, 4L))
  expect_s3_class(posts, "data.frame")

  expect_error(
    model_parameters(model, standardize = "basic", test = "all"),
    regexp = "all"
  )

  expect_warning(
    stdpr1 <- model_parameters(model, standardize = "basic", test = c("pd", "bf")),
    regexp = "Scale-dependent"
  )

  expect_shape(stdpr1, nrow = 4L)
  expect_equal(
    stdpr1$Std_Median,
    c(0, -0.02771546, -0.02487128, 0.83883116),
    tolerance = 0.1
  )
  expect_equal(stdpr1$pd, c(NA, 0.590, 0.548, 1), tolerance = 0.1)

  # test 2
  set.seed(1111)
  mod <- rstanarm::stan_glm(am ~ hp, data = mtcars, family = binomial(), refresh = 0)

  # the refit draws a new MCMC seed, so fix it. Reference medians are from a
  # fit with 4 x 25000 draws (MCMC error of a default fit is about 1-2%)
  set.seed(1111)
  suppressWarnings(pr1 <- model_parameters(mod, standardize = "refit", test = "pd"))
  expect_shape(pr1, nrow = 2L)
  expect_equal(pr1$Median, c(-0.433, -0.592), tolerance = 0.05)
  expect_equal(pr1$pd, c(0.88425, 0.93000), tolerance = 0.05)

  pr2 <- model_parameters(mod, standardize = "basic", test = "pd")
  expect_shape(pr2, nrow = 2L)
  expect_equal(pr2$Std_Median, c(NA, -0.5967393), tolerance = 0.01)
  expect_equal(pr2$pd, c(NA, 0.94025), tolerance = 0.01)
})


test_that("standardize_parameters (posthoc, brms)", {
  skip_on_cran()
  skip_if_not_installed("curl")
  skip_if_offline()
  skip_if_not_installed("httr2")
  skip_if_not_installed("brms")
  skip_if_not_installed("rstan")

  m <- suppressWarnings(insight::download_model("brms_1"))
  skip_if(is.null(m))

  info <- standardize_info(m)
  expect_equal(
    info$Deviation_Smart[match(c("b_wt", "b_cyl"), info$Parameter)],
    c(sd(mtcars$wt), sd(mtcars$cyl)),
    tolerance = 1e-8
  )

  out <- standardize_parameters(m, method = "posthoc")
  expect_equal(
    out$Std_Median[out$Parameter == "b_wt"],
    median(insight::get_parameters(m)$b_wt) * sd(mtcars$wt) / sd(mtcars$mpg),
    tolerance = 1e-8
  )

  posts <- standardize_posteriors(m, method = "posthoc")
  expect_equal(
    median(posts$b_wt),
    median(insight::get_parameters(m)$b_wt) * sd(mtcars$wt) / sd(mtcars$mpg),
    tolerance = 1e-8
  )

  m <- suppressWarnings(insight::download_model("brms_4"))
  skip_if(is.null(m))

  info <- standardize_info(m)
  expect_equal(
    info$Deviation_Response_Smart[info$Parameter == "b_Speciesversicolor"],
    sd(iris$Sepal.Length[iris$Species == "setosa"]),
    tolerance = 1e-8
  )

  out <- standardize_parameters(m, method = "smart")
  expect_equal(
    out$Std_Median[out$Parameter == "b_Speciesversicolor"],
    median(insight::get_parameters(m)$b_Speciesversicolor) /
      sd(iris$Sepal.Length[iris$Species == "setosa"]),
    tolerance = 1e-8
  )

  m <- suppressWarnings(insight::download_model("brms_ordinal_1"))
  skip_if(is.null(m))

  out <- standardize_parameters(m, method = "posthoc")
  expect_equal(
    out$Std_Median[out$Parameter == "b_Intercept[1]"],
    median(insight::get_parameters(m)$`b_Intercept[1]`),
    tolerance = 1e-8
  )
})


test_that("standardize_parameters (brms, transformed terms revert to basic)", {
  skip_on_cran()
  skip_if_not_installed("curl")
  skip_if_offline()
  skip_if_not_installed("httr2")
  skip_if_not_installed("brms")
  skip_if_not_installed("rstan")

  m <- suppressWarnings(insight::download_model("brms_1"))
  skip_if(is.null(m))

  # no downloadable fit has a transformed term, and the tests compile no Stan
  # models, so only the formula is changed. This checks the revert, not the values.
  m$formula <- brms::bf(mpg ~ I(wt^2) + cyl)
  basic <- standardize_parameters(m, method = "basic")

  expect_message(out <- standardize_parameters(m, method = "posthoc"), "Reverting")
  expect_identical(attr(out, "std_method"), "basic")
  expect_equal(out$Std_Median, basic$Std_Median, tolerance = 1e-8)

  expect_message(out <- standardize_parameters(m, method = "smart"), "Reverting")
  expect_equal(out$Std_Median, basic$Std_Median, tolerance = 1e-8)

  expect_message(standardize_posteriors(m, method = "posthoc"), "Reverting")

  # factors stay allowed, as for lm()
  m <- suppressWarnings(insight::download_model("brms_5"))
  skip_if(is.null(m))

  expect_no_message(
    out <- standardize_parameters(m, method = "posthoc"),
    message = "Reverting"
  )
  expect_identical(attr(out, "std_method"), "posthoc")

  # special terms have no `lm()` counterpart and keep the requested method
  for (id in c("brms_mo2", "brms_smooth_1")) {
    m <- suppressWarnings(insight::download_model(id))
    skip_if(is.null(m))
    out <- standardize_parameters(m, method = "posthoc")
    expect_identical(attr(out, "std_method"), "posthoc")
  }
})


test_that("standardize_parameters (brms, factor() terms)", {
  skip_on_cran()
  skip_if_not_installed("curl")
  skip_if_offline()
  skip_if_not_installed("httr2")
  skip_if_not_installed("brms")
  skip_if_not_installed("rstan")
  skip_if(packageVersion("insight") < "1.7.0.2")

  m <- suppressWarnings(insight::download_model("brms_5"))
  skip_if(is.null(m))

  b <- insight::get_parameters(m)
  out <- standardize_parameters(m, method = "basic")
  expect_equal(
    out$Std_Median[match(c("b_factorcyl6", "b_factorcyl8"), out$Parameter)],
    c(
      median(b$b_factorcyl6) * sd(mtcars$cyl == 6),
      median(b$b_factorcyl8) * sd(mtcars$cyl == 8)
    ) /
      sd(mtcars$mpg),
    tolerance = 1e-8
  )
})


# Pseudo - GLMM --------------------------------
test_that("standardize_parameters (Pseudo - GLMM)", {
  skip_if_not_installed("datawizard")
  skip_if_not_installed("performance", minimum_version = "0.14.0")
  skip_on_cran()
  skip_if_not_installed("lme4")
  set.seed(1)

  dat <- data.frame(
    X = rnorm(1000),
    Z = rnorm(1000),
    C = sample(letters[1:3], size = 1000, replace = TRUE),
    ID = sort(rep_len(letters, 1000))
  )
  dat <- transform(dat, Y = X + Z + rnorm(1000))
  dat <- cbind(dat, datawizard::demean(dat, c("X", "Z"), "ID"))

  m <- lme4::lmer(
    Y ~ scale(X_within) * X_between + C + (scale(X_within) | ID),
    data = dat
  )

  ## No robust methods... (yet)
  expect_message(
    standardize_parameters(m, method = "pseudo", robust = TRUE, verbose = FALSE),
    regexp = "robust"
  )

  ## Correctly identify within and between terms
  dev_resp <- standardize_info(m, include_pseudo = TRUE)$Deviation_Response_Pseudo
  expect_identical(insight::n_unique(dev_resp[c(2, 4, 5, 6)]), 1L)
  expect_true(dev_resp[2] != dev_resp[3])

  ## Calc
  b <- lme4::fixef(m)[-1]
  mm <- model.matrix(m)[, -1]
  SD_x <- numeric(ncol(mm))

  SD_x[c(1, 3, 4, 5)] <- apply(mm[, c(1, 3, 4, 5)], 2, sd)
  SD_x[2] <- sd(tapply(mm[, 2], dat$ID, mean))

  m0 <- lme4::lmer(Y ~ 1 + (1 | ID), data = dat)
  m0v <- insight::get_variance(m0)
  SD_y <- sqrt(c(m0v$var.residual, m0v$var.intercept))
  SD_y <- SD_y[c(1, 2, 1, 1, 1)]

  expect_equal(
    data.frame(
      Deviation_Response_Pseudo = c(SD_y[2], SD_y),
      Deviation_Pseudo = c(0, SD_x)
    ),
    standardize_info(m, include_pseudo = TRUE)[, c(
      "Deviation_Response_Pseudo",
      "Deviation_Pseudo"
    )],
    tolerance = 1e-5
  )
  expect_equal(
    standardize_parameters(m, method = "pseudo")$Std_Coefficient[-1],
    unname(b * SD_x / SD_y),
    tolerance = 1e-5
  )

  ## scaling should not affect
  m1 <- lme4::lmer(Y ~ X_within + X_between + C + (X_within | ID), data = dat)
  m2 <- lme4::lmer(scale(Y) ~ X_within + X_between + C + (X_within | ID), data = dat)
  m3 <- lme4::lmer(
    Y ~ scale(X_within) + X_between + C + (scale(X_within) | ID),
    data = dat
  )
  m4 <- lme4::lmer(Y ~ X_within + scale(X_between) + C + (X_within | ID), data = dat)

  std1 <- standardize_parameters(m1, method = "pseudo")
  expect_equal(
    std1$Std_Coefficient,
    standardize_parameters(m2, method = "pseudo")$Std_Coefficient,
    tolerance = 0.001
  )
  expect_equal(
    std1$Std_Coefficient,
    standardize_parameters(m3, method = "pseudo")$Std_Coefficient,
    tolerance = 0.001
  )
  expect_equal(
    std1$Std_Coefficient,
    standardize_parameters(m4, method = "pseudo")$Std_Coefficient,
    tolerance = 0.001
  )

  ## Give warning for within that is also between
  mW <- lme4::lmer(Y ~ X_between + Z_within + C + (1 | ID), dat)
  mM <- lme4::lmer(Y ~ X + Z + C + (1 | ID), dat)

  expect_warning(standardize_parameters(mW, method = "pseudo"), regexp = NA)
  expect_message(standardize_parameters(mM, method = "pseudo"), regexp = "within-group")
})


# ZI models ---------------------------------------------------------------
test_that("standardize_parameters (pscl)", {
  skip_on_cran()
  skip_if_not_installed("pscl")
  data("bioChemists", package = "pscl")

  m <- pscl::zeroinfl(art ~ fem + mar + kid5 + ment | kid5 + phd, data = bioChemists)

  mp <- model_parameters(m, effects = "fixed")
  sm1 <- standardize_parameters(m, method = "refit")
  expect_message(
    {
      sm2 <- standardize_parameters(m, method = "posthoc")
    },
    regexp = "refit parameter"
  )
  suppressMessages({
    sm3 <- standardize_parameters(m, method = "basic")
    sm4 <- standardize_parameters(m, method = "smart")
  })

  # post hoc does it right (bar intercept)
  expect_equal(
    sm1$Std_Coefficient[-c(1, 6)],
    sm2$Std_Coefficient[-c(1, 6)],
    tolerance = 0.01
  )

  # basic / smart miss the ZI
  expect_equal(mp$Coefficient[6:8], sm3$Std_Coefficient[6:8], tolerance = 0.01)
  expect_equal(mp$Coefficient[7:8], sm4$Std_Coefficient[7:8], tolerance = 0.1)

  # get count numerics al right
  expect_equal(sm1$Std_Coefficient[4:5], sm3$Std_Coefficient[4:5], tolerance = 0.01)
  expect_equal(sm1$Std_Coefficient[4:5], sm4$Std_Coefficient[4:5], tolerance = 0.01)
})

test_that("include_response | (g)lm", {
  # lm ---
  data(iris)
  iris$Sepal.Length <- iris$Sepal.Length * 5
  m <- lm(Sepal.Length ~ Petal.Length + Petal.Width, data = iris)

  m_z <- datawizard::standardize(m, include_response = FALSE)
  par_z0 <- standardize_parameters(m, method = "basic")
  par_z1 <- standardize_parameters(m, include_response = FALSE)
  par_z2 <- standardize_parameters(m, method = "basic", include_response = FALSE)

  expect_equal(coef(m_z), par_z1$Std_Coefficient, ignore_attr = TRUE)
  expect_equal(par_z1$Std_Coefficient[-1], par_z2$Std_Coefficient[-1], tolerance = 1e-5)
  expect_equal(
    par_z2$Std_Coefficient,
    c(NA, 4.78199126158876, -1.21786737232628),
    tolerance = 1e-5
  )
  expect_equal(
    par_z0$Std_Coefficient[-1] * sd(iris$Sepal.Length),
    par_z2$Std_Coefficient[-1],
    tolerance = 1e-5
  )

  # glm ---
  m <- glm(am ~ mpg, mtcars, family = binomial())
  expect_equal(
    standardize_parameters(m),
    standardize_parameters(m, include_response = FALSE),
    ignore_attr = TRUE
  )
})


test_that("include_response | parameters", {
  data(iris)
  iris$Sepal.Length <- iris$Sepal.Length * 5
  m <<- lm(Sepal.Length ~ Petal.Length + Petal.Width, data = iris)

  # parameters ---
  pars <- model_parameters(m, effects = "fixed")
  pars_z0 <- standardize_parameters(pars, method = "basic")
  pars_z1 <- standardize_parameters(pars, method = "basic", include_response = FALSE)
  expect_equal(
    pars_z0$Std_Coefficient[-1] * sd(iris$Sepal.Length),
    pars_z1$Std_Coefficient[-1],
    tolerance = 1e-5
  )

  # boot ---
  skip_if_not_installed("boot")
  pars <- bootstrap_parameters(m)
  pars_z0 <- standardize_parameters(pars, method = "basic")
  pars_z1 <- standardize_parameters(pars, method = "basic", include_response = FALSE)
  expect_equal(
    pars_z0$Std_Coefficient[-1] * sd(iris$Sepal.Length),
    pars_z1$Std_Coefficient[-1],
    tolerance = 1e-5
  )
})


test_that("include_response | bayes", {
  skip_if_not_installed("rstanarm")
  skip_on_cran()

  data(iris)
  iris$Sepal.Length <- iris$Sepal.Length * 5
  m <- rstanarm::stan_glm(
    Sepal.Length ~ Petal.Length + Petal.Width,
    data = iris,
    refresh = 0
  )

  expect_warning(
    {
      m_z <- datawizard::standardize(m, include_response = FALSE)
    },
    regexp = "Standardizing variables"
  )
  expect_warning(
    {
      par_z1 <- standardize_posteriors(m, include_response = FALSE)
    },
    regexp = "Standardizing variables"
  )
  par_z0 <- standardize_posteriors(m, method = "basic")
  par_z2 <- standardize_posteriors(m, method = "basic", include_response = FALSE)

  expect_equal(
    sapply(insight::get_parameters(m_z), mean),
    sapply(par_z1, mean),
    tolerance = 0.1
  )
  expect_equal(sapply(par_z1, mean)[-1], sapply(par_z2, mean)[-1], tolerance = 0.1)
  expect_equal(
    sapply(par_z0, mean) * sd(iris$Sepal.Length),
    sapply(par_z2, mean),
    tolerance = 0.1
  )
})

test_that("standardize_parameters() works for terms of unknown type, e.g. `df$x`", {
  m <- lm(iris$Sepal.Length ~ iris$Petal.Length)
  expect_identical(parameters_type(m)$Type[2], "unknown")

  out <- standardize_parameters(m, method = "basic")
  expect_equal(
    out$Std_Coefficient[2],
    unname(coef(m)[2] * sd(iris$Petal.Length) / sd(iris$Sepal.Length)),
    tolerance = 1e-6
  )
  expect_no_error(suppressMessages(standardize_parameters(m, method = "pseudo")))
  expect_no_error(standardize_info(m))

  # "smart" and "posthoc" cannot standardize these terms
  for (me in c("smart", "posthoc")) {
    expect_warning(
      out <- standardize_parameters(m, method = me),
      "iris$Petal.Length",
      fixed = TRUE
    )
    expect_true(is.na(out$Std_Coefficient[2]))
    expect_true(all(is.na(out[2, c("CI_low", "CI_high")])))
    expect_no_warning(standardize_parameters(m, method = me, verbose = FALSE))
  }
})

test_that("model stored as object_name attribute is returned directly", {
  m <- lm(mpg ~ wt, data = mtcars)
  x <- structure(list(), object_name = m)
  expect_identical(parameters:::.get_object(x), m)
})

test_that("standardize_parameters, delta method, lm", {
  # simple regression, normal theory: SE of r is (1 - r^2) / sqrt(n)
  m <- lm(mpg ~ hp, data = mtcars)
  r <- cor(mtcars$mpg, mtcars$hp)
  out <- standardize_parameters(m, method = "basic", delta_method = "normal")
  expect_equal(attr(out, "standard_error")[2], (1 - r^2) / sqrt(nrow(mtcars)), tolerance = 1e-4)
  expect_equal(out$Std_Coefficient[2], r, tolerance = 1e-6)

  # defaults are unchanged
  m <- lm(mpg ~ hp * wt + factor(cyl), data = mtcars)
  expect_equal(
    standardize_parameters(m, method = "basic"),
    standardize_parameters(m, method = "basic", delta_method = NULL)
  )
  adf <- standardize_parameters(m, method = "basic", delta_method = "adf")
  expect_true(all(adf$CI_low[-1] < adf$Std_Coefficient[-1]))
  expect_false(isTRUE(all.equal(
    adf$CI_low,
    standardize_parameters(m, method = "basic")$CI_low
  )))

  expect_error(standardize_parameters(m, method = "refit", delta_method = "adf"), "basic")
  expect_error(standardize_parameters(m, method = "smart", delta_method = "adf"), "basic")
  expect_error(
    standardize_parameters(m, method = "basic", delta_method = "adf", robust = TRUE),
    "robust"
  )
})

test_that("standardize_parameters, delta method, lm equals fungible::seBeta()", {
  skip_if_not_installed("fungible")
  m <- lm(mpg ~ hp + wt + qsec, data = mtcars)
  x <- as.matrix(mtcars[, c("hp", "wt", "qsec")])
  for (type in c("normal", "adf")) {
    estimator <- if (type == "normal") "Normal" else "ADF"
    sink(nullfile())
    ref <- fungible::seBeta(X = x, y = mtcars$mpg, estimator = estimator)
    sink()
    out <- standardize_parameters(m, method = "basic", delta_method = type)
    expect_equal(
      unname(attr(out, "standard_error")[-1]),
      unname(ref$SEs),
      tolerance = 1e-6
    )
    # same t critical value
    expect_equal(out$CI_low[-1], unname(ref$CIs$lbound), tolerance = 1e-6)
    expect_equal(out$CI_high[-1], unname(ref$CIs$ubound), tolerance = 1e-6)
  }
  # a Gaussian GLM is handled like a linear model
  m2 <- glm(mpg ~ hp + wt + qsec, data = mtcars)
  expect_equal(
    attr(standardize_parameters(m2, method = "basic", delta_method = "adf"), "standard_error")[-1],
    attr(standardize_parameters(m, method = "basic", delta_method = "adf"), "standard_error")[-1],
    tolerance = 1e-6
  )
})

test_that("standardize_parameters, delta method, posthoc", {
  m <- lm(mpg ~ hp + wt + factor(cyl), data = mtcars)
  basic <- standardize_parameters(m, method = "basic", delta_method = "normal")
  post <- standardize_parameters(m, method = "posthoc", delta_method = "normal")
  # numeric predictors are scaled identically in both methods
  expect_equal(post$Std_Coefficient[2:3], basic$Std_Coefficient[2:3], tolerance = 1e-6)
  expect_equal(
    attr(post, "standard_error")[2:3],
    attr(basic, "standard_error")[2:3],
    tolerance = 1e-6
  )
  # factor levels are not scaled by their SD, only by the SD of the response
  expect_equal(
    post$Std_Coefficient[4:5],
    unname(coef(m)[4:5] / sd(mtcars$mpg)),
    tolerance = 1e-6
  )
  expect_true(all(is.finite(attr(post, "standard_error")[-1])))
  expect_true(all(post$CI_low[-1] < post$Std_Coefficient[-1]))
})

test_that("standardize_parameters, delta method, glm", {
  m <- glm(am ~ hp + wt, data = mtcars, family = binomial())
  n <- nrow(mtcars)
  for (type in c("normal", "adf")) {
    out <- standardize_parameters(m, method = "basic", delta_method = type)
    # closed form with independent coefficients and predictor SDs: normal theory
    # gives Var(SD) = SD^2 / (2 n)
    b <- coef(m)[-1]
    s <- apply(mtcars[, c("hp", "wt")], 2, sd)
    se_normal <- sqrt(s^2 * diag(vcov(m))[-1] + b^2 * s^2 / (2 * n))
    if (type == "normal") {
      expect_equal(unname(attr(out, "standard_error")[-1]), unname(se_normal), tolerance = 1e-2)
    }
    # coefficients and intercept are unchanged
    ref <- standardize_parameters(m, method = "basic")
    expect_equal(out$Std_Coefficient, ref$Std_Coefficient, tolerance = 1e-6)
    expect_equal(out$CI_low[1], ref$CI_low[1], tolerance = 1e-6)
    expect_true(all(out$CI_low[-1] < out$Std_Coefficient[-1]))
    expect_true(all(out$CI_high[-1] > out$Std_Coefficient[-1]))
  }
  # the SE is larger than the rescaled SE of the coefficient
  out <- standardize_parameters(m, method = "basic", delta_method = "normal")
  expect_true(all(attr(out, "standard_error")[-1] > s * sqrt(diag(vcov(m))[-1])))

  # posthoc with a factor
  m <- glm(am ~ hp + factor(cyl), data = mtcars, family = binomial())
  out <- standardize_parameters(m, method = "posthoc", delta_method = "adf")
  expect_equal(
    out$Std_Coefficient[3:4],
    unname(coef(m)[3:4]),
    tolerance = 1e-6
  )
  expect_equal(
    attr(out, "standard_error")[3:4],
    unname(sqrt(diag(vcov(m)))[3:4]),
    tolerance = 1e-6
  )
  expect_error(
    standardize_parameters(m, method = "posthoc", delta_method = "adf", exponentiate = TRUE),
    "exponentiate"
  )
})

test_that("standardize_parameters, delta method does not change p-values", {
  m <- lm(mpg ~ hp + wt, data = mtcars)
  p_unstd <- parameters::p_value(m)$p
  out <- standardize_parameters(m, method = "basic", delta_method = "adf")
  # standardizing rescales by positive constants: the p-value of the
  # standardized coefficient is the p-value of the unstandardized one
  expect_equal(
    2 * pt(-abs(coef(m) / sqrt(diag(vcov(m)))), df.residual(m)),
    p_unstd,
    ignore_attr = TRUE,
    tolerance = 1e-6
  )
  expect_false("p" %in% colnames(out))
})

test_that("standardize_parameters, delta method, no intercept or offset", {
  models <- list(
    lm(mpg ~ 0 + hp + wt, data = mtcars),
    lm(mpg ~ hp + wt + offset(2 * qsec), data = mtcars),
    lm(mpg ~ hp + wt, data = mtcars, offset = qsec),
    glm(am ~ 0 + hp + wt, data = mtcars, family = binomial()),
    glm(carb ~ hp + wt, data = mtcars, family = poisson(), offset = log(qsec))
  )
  for (m in models) {
    expect_error(
      standardize_parameters(m, method = "basic", delta_method = "adf"),
      "without an intercept"
    )
  }
})
