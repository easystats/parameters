skip_on_cran()

test_that("IJ adjusted draws have the IJ covariance", {
  set.seed(1)
  theta <- matrix(rnorm(2000 * 3), ncol = 3, dimnames = list(NULL, c("a", "b", "c")))
  theta[, 2] <- theta[, 2] + 0.5 * theta[, 1]
  ll <- matrix(rnorm(2000 * 40), ncol = 40) + theta %*% matrix(rnorm(3 * 40), nrow = 3)
  out <- parameters:::.ij_adjust(theta, ll)
  expect_equal(unname(stats::cov(out$theta_adj)), unname(out$vcov), tolerance = 1e-8)
  expect_equal(colMeans(out$theta_adj), colMeans(theta), tolerance = 1e-8)
  # closed form of the IJ covariance
  contrib <- stats::cov(theta, ll)
  contrib <- contrib - rowMeans(contrib)
  expect_equal(unname(out$vcov), unname(tcrossprod(contrib)), tolerance = 1e-8)
  # clusters: contributions are summed within clusters first
  cl <- rep(1:8, each = 5)
  out_cl <- parameters:::.ij_adjust(theta, ll, cluster = cl)
  contrib <- t(rowsum(t(stats::cov(theta, ll)), cl))
  contrib <- contrib - rowMeans(contrib)
  expect_equal(unname(out_cl$vcov), unname(tcrossprod(contrib)), tolerance = 1e-8)
  expect_equal(unname(stats::cov(out_cl$theta_adj)), unname(out_cl$vcov), tolerance = 1e-8)
})

test_that("vcov = 'IJ' for stanreg models matches the HC0 sandwich", {
  skip_if_not_installed("rstanarm")
  skip_if_not_installed("sandwich")
  skip_if_not_installed("rstantools")

  set.seed(615)
  n <- 300
  g <- rep(1:30, each = 10)
  x <- rnorm(n)
  y <- 1 + 0.5 * x + rnorm(30, sd = 0.7)[g] + rnorm(n, sd = exp(0.5 * x))
  d <- data.frame(y, x, g)
  m <- suppressWarnings(rstanarm::stan_glm(
    y ~ x,
    data = d,
    prior = NULL,
    prior_intercept = NULL,
    prior_aux = NULL,
    chains = 2,
    iter = 2000,
    refresh = 0,
    seed = 1
  ))
  fit <- lm(y ~ x, data = d)

  out <- model_parameters(m, vcov = "IJ", centrality = "mean", dispersion = TRUE, verbose = FALSE)
  ref <- sqrt(diag(sandwich::vcovHC(fit, type = "HC0")))
  # Monte Carlo error of the SE ratio is about 0.02 for 4000 draws and the IJ
  # differs from HC0 by terms of order 1 / n
  expect_equal(out$SD, unname(ref), tolerance = 0.15)
  expect_identical(attr(out, "vcov_type"), "IJ")
  expect_match(paste(attr(out, "footer_text"), collapse = " "), "infinitesimal jackknife", fixed = TRUE)
  # unadjusted output keeps the posterior summaries and has no footer
  out0 <- model_parameters(m, centrality = "mean", dispersion = TRUE, verbose = FALSE)
  expect_null(attr(out0, "footer_text"))
  expect_identical(out$ESS, out0$ESS)

  # clustered
  out_cl <- model_parameters(
    m,
    vcov = "IJ",
    vcov_args = list(cluster = ~g),
    centrality = "mean", dispersion = TRUE,
    verbose = FALSE
  )
  ref_cl <- sqrt(diag(sandwich::vcovCL(fit, cluster = ~g, type = "HC0", cadjust = FALSE)))
  expect_equal(out_cl$SD, unname(ref_cl), tolerance = 0.15)
  out_cl2 <- model_parameters(
    m,
    vcov = "IJ",
    vcov_args = list(cluster = d$g),
    centrality = "mean", dispersion = TRUE,
    verbose = FALSE
  )
  expect_equal(out_cl$SD, out_cl2$SD, tolerance = 1e-8)

  # the adjusted draws have the IJ covariance
  th <- as.matrix(insight::get_parameters(m, effects = "fixed", component = "conditional"))
  ij <- parameters:::.ij_adjust(th, as.matrix(rstantools::log_lik(m)))
  expect_equal(unname(stats::cov(ij$theta_adj)), unname(ij$vcov), tolerance = 1e-8)
  expect_equal(out$SD, unname(sqrt(diag(ij$vcov))), tolerance = 0.01)

  # messages and errors
  expect_error(model_parameters(m, vcov = "HC3"), regex = "must be")
  expect_error(model_parameters(m, vcov_args = list(cluster = ~g)), regex = "requires")
  expect_error(model_parameters(m, vcov = "IJ", standardize = "refit"), regex = "standardize")
  expect_error(model_parameters(m, vcov = "IJ", test = "all"), regex = "Bayes factors")
  expect_error(model_parameters(m, vcov = "IJ", vcov_args = list(cluster = 1:3)), regex = "one value per")
})

test_that("vcov = 'IJ' for brms models", {
  skip_if_not_installed("brms")
  skip_if_not_installed("rstan")
  skip_if_not_installed("rstantools")
  skip_if_not_installed("curl")
  skip_if_offline()
  skip_if_not_installed("httr2")

  m <- suppressWarnings(insight::download_model("brms_1"))
  skip_if(is.null(m))
  skip_if(inherits(try(rstantools::log_lik(m), silent = TRUE), "try-error"))
  args <- list(m, effects = "fixed", component = "conditional", centrality = "mean", dispersion = TRUE)
  out0 <- do.call(model_parameters, args)
  out <- do.call(model_parameters, c(args, list(vcov = "IJ")))
  expect_identical(out$Parameter, out0$Parameter)
  expect_false(isTRUE(all.equal(out$SD, out0$SD)))
  expect_identical(attr(out, "vcov_type"), "IJ")
  expect_error(model_parameters(m, vcov = "HC0"), regex = "must be")
})

test_that("vcov = 'IJ' accepts a cluster variable that is not in the model", {
  skip_if_not_installed("rstanarm")
  d <- mtcars
  d$wt[c(2, 7)] <- NA
  m <- suppressWarnings(rstanarm::stan_glm(
    mpg ~ wt,
    data = d,
    subset = carb < 8,
    refresh = 0,
    chains = 1,
    iter = 1000,
    seed = 1
  ))
  out <- model_parameters(m, vcov = "IJ", vcov_args = list(cluster = ~gear), verbose = FALSE)
  used <- !is.na(d$wt) & d$carb < 8
  ref <- model_parameters(m, vcov = "IJ", vcov_args = list(cluster = d$gear[used]), verbose = FALSE)
  expect_identical(attr(out, "ij_vcov"), attr(ref, "ij_vcov"))
  expect_error(
    model_parameters(m, vcov = "IJ", vcov_args = list(cluster = ~nothing)),
    "Could not evaluate"
  )
})
