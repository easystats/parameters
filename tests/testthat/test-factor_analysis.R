test_that("factor_analysis", {
  skip_on_cran()
  skip_if_not_installed("GPArotation")
  skip_if_not_installed("psych")
  skip_if_not_installed("discovr")
  skip_if_not_installed("knitr")

  raq_items <- as.data.frame(discovr::raq)
  raq_items$id <- NULL

  set.seed(333)
  out <- factor_analysis(
    raq_items,
    n = 4,
    scores = "tenBerge",
    cor = "poly",
    rotation = "oblimin",
    threshold = 0.4,
    standardize = FALSE
  )
  set.seed(333)
  raq_fa <- psych::fa(
    r = raq_items,
    nfactors = 4,
    scores = "tenBerge",
    cor = "poly",
    rotate = "oblimin"
  )

  expect_equal(out$MR1, raq_fa$loadings[, "MR1"], tolerance = 1e-3, ignore_attr = TRUE)

  # format returns a data frame only
  expect_identical(class(format(out)), "data.frame")
  # format removes thresholds
  expect_equal(sum(is.na(format(out, threshold = 0.3)$MR4)), 15)

  s <- summary(out)
  expect_equal(
    as.matrix(as.data.frame(s)[2, -1]),
    raq_fa$Vaccounted[2, ],
    tolerance = 1e-3,
    ignore_attr = TRUE
  )

  # include factor correlations
  data(mtcars)
  out <- factor_analysis(
    mtcars[, 1:7],
    n = 2,
    rotation = "oblimin",
    threshold = "max",
    standardize = TRUE,
    sort = TRUE
  )
  expect_snapshot(print(summary(out)), variant = snapshot_variant())
  expect_snapshot(print_md(summary(out)), variant = snapshot_variant())

  # check factor scores
  fc <- factor_scores(out)
  expect_identical(dim(fc), c(32L, 2L))

  # works with correlation matrix
  skip_if_not_installed("correlation")
  skip_on_cran() # takes too long on CRAN

  raq_poly <- correlation::correlation(raq_items, method = "polychoric")
  raq_poly_mtx <- as.matrix(raq_poly) # store correlation matrix

  # needs n_obs
  expect_error(
    factor_analysis(raq_poly_mtx, n = 4),
    regex = "You provided a square matrix"
  )

  set.seed(333)
  out1 <- factor_analysis(raq_poly_mtx, n = 4, n_obs = 2571)
  expect_identical(dim(out1), c(23L, 7L))
  expect_named(
    out1,
    c("Variable", "MR4", "MR1", "MR3", "MR2", "Complexity", "Uniqueness")
  )

  set.seed(333)
  out2 <- factor_analysis(as.matrix(raq_items), n = 4)
  expect_identical(dim(out2), c(23L, 7L))
  expect_named(
    out2,
    c("Variable", "MR1", "MR2", "MR4", "MR3", "Complexity", "Uniqueness")
  )

  out3 <- factor_analysis(as.matrix(raq_items), n = 4, sort = FALSE)
  expect_named(
    out3,
    c("Variable", "MR2", "MR1", "MR3", "MR4", "Complexity", "Uniqueness")
  )

  # roughly equal results
  expect_equal(out1$MR4, out2$MR1, tolerance = 1e-1)

  # text matrix n_obs
  williams <- as.data.frame(discovr::williams)
  williams$ID <- NULL
  n <- 28
  r <- correlation::correlation(williams[1:n])

  # create r-matrix
  r_mat <- matrix(0, nrow = n, ncol = n)
  diag(r_mat) <- 1
  r_mat[lower.tri(r_mat)] <- r$r
  r_mat[upper.tri(r_mat)] <- r$r

  # create n-matrix
  n_mat <- matrix(0, nrow = n, ncol = n)
  diag(n_mat) <- 1
  n_mat[lower.tri(n_mat)] <- r$n_Obs
  n_mat[upper.tri(n_mat)] <- r$n_Obs

  out <- suppressWarnings(factor_analysis(r_mat, n_obs = n_mat, n = 2))
  expect_identical(dim(out), c(28L, 5L))
  expect_named(out, c("Variable", "MR2", "MR1", "Complexity", "Uniqueness"))

  n_mat <- matrix(0, nrow = n - 2, ncol = n - 2)
  diag(n_mat) <- 1
  n_mat[lower.tri(n_mat)] <- r$n_Obs[1:325]
  n_mat[upper.tri(n_mat)] <- r$n_Obs[1:325]

  # matrix dimensions do not match
  expect_error(
    suppressWarnings(factor_analysis(r_mat, n_obs = n_mat, n = 2)),
    regex = "The provided"
  )
})


test_that("omega", {
  skip_on_cran()
  skip_if_not_installed("GPArotation")
  skip_if_not_installed("psych")

  model <- psych::omega(mtcars, nfactors = 3, plot = FALSE)
  out <- model_parameters(model)
  expect_snapshot(print(out), variant = snapshot_variant())
  expect_snapshot(print_md(out), variant = snapshot_variant())

  expect_snapshot(print(summary(out)), variant = snapshot_variant())
  expect_snapshot(print_md(summary(out)), variant = snapshot_variant())
})


test_that("factor_analysis keeps the best rotation of several starts (#489)", {
  skip_on_cran()
  skip_if_not_installed("GPArotation")
  skip_if_not_installed("psych")

  # criterion of the rotated pattern loadings, computed independently of the
  # rotation call
  geomin_criterion <- function(x) {
    loadings <- as.matrix(x[, grep("^MR", names(x))])
    utils::getFromNamespace("vgQ.geomin", "GPArotation")(loadings)$f
  }

  # 5-factor solution of the Harman74 data has local minima for "geominQ"
  r <- datasets::Harman74.cor$cov
  args <- list(r, n = 5, rotation = "geominQ", n_obs = 145, verbose = FALSE)
  default <- do.call(factor_analysis, c(args, list(n.rotations = 1)))
  set.seed(2)
  best <- do.call(factor_analysis, c(args, list(rotation_starts = 30)))

  # best of the starts has a lower criterion than the default start
  expect_lt(geomin_criterion(best), geomin_criterion(default) - 1e-4)

  # the selected start is the minimum of the criterion over all starts
  set.seed(2)
  unrotated <- suppressWarnings(psych::fa(r, nfactors = 5, n.obs = 145, rotate = "none"))
  starts <- parameters:::.rotation_best_start(unrotated$loadings, "geominQ", 30)
  expect_length(starts$criterion, 30)
  expect_equal(min(starts$criterion), geomin_criterion(best), tolerance = 1e-4)
  expect_lt(min(starts$criterion), starts$criterion[1] - 1e-4)

  # default stays the same without the argument
  expect_equal(
    do.call(factor_analysis, c(args, list(n.rotations = 1, rotation_starts = 1))),
    default,
    ignore_attr = TRUE
  )
})


test_that("rotation_starts checks its input (#489)", {
  skip_on_cran()
  skip_if_not_installed("GPArotation")
  skip_if_not_installed("psych")
  expect_error(
    factor_analysis(mtcars[, 1:7], n = 2, rotation = "promax", rotation_starts = 5),
    regexp = "only available"
  )
  expect_error(
    factor_analysis(mtcars[, 1:7], n = 2, rotation = "oblimin", rotation_starts = 0),
    regexp = "rotation_starts"
  )
})
