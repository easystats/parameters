skip_on_cran()

skip_if_not_installed("MASS")
skip_if_not_installed("survey")

test_that("robust-se polr", {
  data(api, package = "survey")
  dclus1 <- survey::svydesign(id = ~dnum, weights = ~pw, data = apiclus1, fpc = ~fpc)
  dclus1 <- update(dclus1, mealcat = cut(meals, c(0, 25, 50, 75, 100)))

  m <- survey::svyolr(mealcat ~ avg.ed + mobility + stype, design = dclus1)
  out <- model_parameters(m)
  expect_identical(attributes(out)$coefficient_name, "Log-Odds")
  expect_identical(
    out$Component,
    c("alpha", "alpha", "alpha", "beta", "beta", "beta", "beta")
  )
  expect_identical(
    out$Parameter,
    c(
      "(0,25]|(25,50]",
      "(25,50]|(50,75]",
      "(50,75]|(75,100]",
      "avg.ed",
      "mobility",
      "stypeH",
      "stypeM"
    )
  )
  expect_named(
    out,
    c(
      "Parameter",
      "Coefficient",
      "SE",
      "CI",
      "CI_low",
      "CI_high",
      "t",
      "df_error",
      "p",
      "Component"
    )
  )
})

test_that("bootstrap svyolr uses the survey design", {
  data(api, package = "survey")
  dstrat <- survey::svydesign(
    id = ~1,
    strata = ~stype,
    weights = ~pw,
    data = apistrat,
    fpc = ~fpc
  )
  dstrat <- update(
    dstrat,
    apicat = cut(api00, c(0, 600, 700, 1000), ordered_result = TRUE)
  )
  m <- survey::svyolr(apicat ~ ell + meals, design = dstrat)

  set.seed(1)
  boot <- bootstrap_model(m, iterations = 100)
  set.seed(1)
  rep_fit <- survey::svyolr(
    apicat ~ ell + meals,
    design = survey::as.svrepdesign(
      dstrat,
      type = "bootstrap",
      replicates = 100,
      mse = FALSE
    ),
    return.replicates = TRUE
  )
  expect_shape(boot, dim = c(100L, 4L))
  expect_equal(
    colMeans(boot),
    colMeans(rep_fit$replicates)[c(3, 4, 1, 2)],
    ignore_attr = TRUE,
    tolerance = 1e-8
  )
  expect_equal(
    stats::cov(boot),
    stats::vcov(rep_fit)[c(3, 4, 1, 2), c(3, 4, 1, 2)],
    ignore_attr = TRUE,
    tolerance = 1e-8
  )

  set.seed(1)
  out <- model_parameters(m, bootstrap = TRUE, iterations = 100)
  wald <- model_parameters(m)
  expect_shape(out, nrow = 4L)
  expect_equal(out$Coefficient, wald$Coefficient, tolerance = 0.2)
  expect_identical(out$Parameter, insight::get_parameters(m)$Parameter)
})
