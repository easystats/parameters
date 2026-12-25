skip_if_not_installed("withr")
skip_if_not_installed("survey")

withr::with_environment(
  new.env(),
  test_that("model_parameters svytable", {
    # svychisq is called in model_parameters
    svychisq <<- survey::svychisq

    data(api, package = "survey")
    dclus1 <<- survey::svydesign(id = ~dnum, weights = ~pw, data = apiclus1, fpc = ~fpc)
    m <- survey::svytable(~ sch.wide + stype, dclus1)
    mp <- model_parameters(m)
    expect_named(mp, c("F", "df", "df_error", "p", "Method"))
    expect_equal(mp$p, 0.02174746, tolerance = 1e-3)
  })
)

test_that("bootstrap_model and model_parameters, bootstrap svyglm", {
  skip_if_not_installed("boot")
  data(api, package = "survey")
  dstrat <- survey::svydesign(
    id = ~1,
    strata = ~stype,
    weights = ~pw,
    data = apistrat,
    fpc = ~fpc
  )
  m <- survey::svyglm(api00 ~ ell + meals + mobility, design = dstrat)
  n_boot <- 1000L

  # replicates are the ones of the replicate-weights design
  set.seed(123)
  boot <- bootstrap_model(m, iterations = n_boot)
  set.seed(123)
  rep_design <- survey::as.svrepdesign(
    dstrat,
    type = "bootstrap",
    replicates = n_boot,
    mse = FALSE
  )
  rep_fit <- survey::svyglm(
    api00 ~ ell + meals + mobility,
    design = rep_design,
    return.replicates = TRUE
  )
  expect_s3_class(boot, "bootstrap_model")
  expect_shape(boot, dim = c(n_boot, 4L))
  expect_named(boot, c("(Intercept)", "ell", "meals", "mobility"))
  expect_equal(
    colMeans(boot),
    colMeans(rep_fit$replicates),
    ignore_attr = TRUE,
    tolerance = 1e-8
  )
  # the covariance of the returned values is the replicate variance of survey
  expect_equal(
    stats::cov(boot),
    stats::vcov(rep_fit),
    ignore_attr = TRUE,
    tolerance = 1e-8
  )

  # two sampling units per stratum, the scale factor is 2 / (R - 1)
  set.seed(2)
  d <- data.frame(h = rep(1:20, each = 20), psu = rep(1:40, each = 10), w = 1)
  d$x <- rnorm(400)
  d$y <- d$x + rnorm(40)[d$psu] + rnorm(400)
  des <- survey::svydesign(id = ~psu, strata = ~h, weights = ~w, data = d)
  m2 <- survey::svyglm(y ~ x, design = des)
  set.seed(1)
  rep2 <- survey::svyglm(
    y ~ x,
    design = survey::as.svrepdesign(des, type = "bootstrap", replicates = 500)
  )
  set.seed(1)
  boot2 <- bootstrap_model(m2, iterations = 500)
  expect_equal(
    vapply(boot2, stats::sd, numeric(1)),
    survey::SE(rep2),
    ignore_attr = TRUE,
    tolerance = 1e-8
  )

  # model_parameters() summarizes the replicates and is close to the Wald CIs
  set.seed(123)
  out <- model_parameters(m, bootstrap = TRUE, iterations = n_boot)
  set.seed(123)
  expect_equal(out$Coefficient, unname(apply(boot, 2, stats::median)), tolerance = 1e-8)
  expect_equal(
    out$CI_low,
    unname(apply(boot, 2, stats::quantile, probs = 0.025)),
    tolerance = 1e-8
  )
  expect_true(attributes(out)$bootstrap)
  wald <- model_parameters(m)
  width <- wald$CI_high - wald$CI_low
  expect_lt(max(abs(out$CI_low - wald$CI_low) / width), 0.2)
  expect_lt(max(abs(out$CI_high - wald$CI_high) / width), 0.2)
  expect_identical(out$p < 0.05, wald$p < 0.05)

  # other CI methods and centrality
  set.seed(123)
  out2 <- model_parameters(
    m,
    bootstrap = TRUE,
    iterations = 200,
    ci_method = "hdi",
    centrality = "mean"
  )
  expect_identical(out2$Parameter, wald$Parameter)

  # binomial models
  mb <- suppressWarnings(survey::svyglm(
    sch.wide ~ ell + meals + mobility,
    design = dstrat,
    family = binomial(link = "logit")
  ))
  set.seed(1)
  out3 <- model_parameters(mb, bootstrap = TRUE, iterations = 100)
  expect_shape(out3, nrow = 4L)
  expect_false(anyNA(out3$Coefficient))
})

test_that("bootstrap_model svyglm with replicate weights", {
  data(api, package = "survey")
  dstrat <- survey::svydesign(
    id = ~1,
    strata = ~stype,
    weights = ~pw,
    data = apistrat,
    fpc = ~fpc
  )
  set.seed(1)
  rep_design <- survey::as.svrepdesign(dstrat, type = "bootstrap", replicates = 50)
  m <- survey::svyglm(api00 ~ ell + meals, design = rep_design)
  boot <- bootstrap_model(m, iterations = 1000)
  expect_shape(boot, nrow = 50L)
  expect_equal(
    vapply(boot, stats::sd, numeric(1)),
    survey::SE(m),
    ignore_attr = TRUE,
    tolerance = 1e-8
  )

  # jackknife replicates are no bootstrap samples
  for (type in c("JKn", "BRR")) {
    des <- suppressWarnings(survey::as.svrepdesign(
      survey::svydesign(
        id = ~psu,
        strata = ~h,
        weights = ~w,
        data = data.frame(h = rep(1:4, each = 4), psu = rep(1:8, each = 2), w = 1)
      ),
      type = type
    ))
    des <- stats::update(des, x = seq_len(16), y = sin(seq_len(16)))
    m_jk <- survey::svyglm(y ~ x, design = des)
    expect_error(
      model_parameters(m_jk, bootstrap = TRUE),
      "not available for replicate-weights designs"
    )
  }
})

test_that("bootstrap svyglm, formula in a variable and footer", {
  data(api, package = "survey")
  dstrat <- survey::svydesign(
    id = ~1,
    strata = ~stype,
    weights = ~pw,
    data = apistrat,
    fpc = ~fpc
  )
  f <- api00 ~ ell + meals
  m <- survey::svyglm(f, design = dstrat)
  set.seed(1)
  boot <- bootstrap_model(m, iterations = 50)
  expect_shape(boot, dim = c(50L, 3L))
  set.seed(1)
  out <- model_parameters(m, bootstrap = TRUE, iterations = 50)
  # the footer is printed as a message
  printed <- capture.output({
    msgs <- capture.output(print(out), type = "message")
  })
  footer <- paste(c(printed, msgs), collapse = "\n")
  expect_match(footer, "design-based bootstrap", fixed = TRUE)
  expect_false(grepl("naive bootstrap", footer, fixed = TRUE))
})
