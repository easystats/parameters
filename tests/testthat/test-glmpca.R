skip_on_cran()
skip_if_not_installed("glmpca")

test_that("model_parameters.glmpca", {
  set.seed(1)
  y <- matrix(
    rpois(8 * 30, 5),
    nrow = 8,
    dimnames = list(paste0("g", 1:8), paste0("s", 1:30))
  )
  m <- glmpca::glmpca(y, L = 3, fam = "poi")
  out <- model_parameters(m)

  expect_s3_class(out, "parameters_pca")
  expect_named(out, c("Variable", "PC1", "PC2", "PC3", "Complexity"))
  expect_identical(out$Variable, paste0("g", 1:8))

  # loadings and scores reconstruct the latent term U V' on the link scale
  n_obs <- 30
  scores <- as.matrix(attributes(out)$scores)
  d <- sqrt(colSums(scores^2))
  reconstructed <- (as.matrix(out[, 2:4]) * sqrt(n_obs)) %*% t(sweep(scores, 2, d, "/")) # nolint
  expect_equal(
    unname(reconstructed),
    unname(as.matrix(m$loadings) %*% t(as.matrix(m$factors))),
    tolerance = 1e-8
  )

  # components are orthogonal and ordered by variance
  expect_equal(crossprod(scores)[upper.tri(diag(3))], rep(0, 3), tolerance = 1e-8)
  smry <- summary(out)
  expect_identical(attributes(out)$summary$Component, c("PC1", "PC2", "PC3"))
  expect_true(all(diff(attributes(out)$summary$Eigenvalues) < 0))
  expect_equal(max(attributes(out)$summary$Variance_Cumulative), 1, tolerance = 1e-8)
  expect_s3_class(smry, "parameters_pca_summary")
  expect_output(print(out), "variance of the latent term", fixed = TRUE)

  # invertible transformation of loadings and factors does not change the result
  q <- matrix(c(2, 1, 0, 0, 1, 1, 1, 0, 3), 3)
  m2 <- m
  m2$loadings <- as.data.frame(as.matrix(m$loadings) %*% q)
  m2$factors <- as.data.frame(as.matrix(m$factors) %*% t(solve(q)))
  out2 <- model_parameters(m2)
  expect_equal(
    attributes(out2)$summary$Eigenvalues,
    attributes(out)$summary$Eigenvalues,
    tolerance = 1e-8
  )
  expect_equal(abs(as.matrix(out2[, 2:4])), abs(as.matrix(out[, 2:4])), tolerance = 1e-8)

  # arguments
  out3 <- model_parameters(m, sort = TRUE, threshold = 0.3, labels = letters[1:8])
  expect_named(out3, c("Variable", "Label", "PC1", "PC2", "PC3", "Complexity"))
  expect_identical(nrow(out3), 8L)
})

test_that("model_parameters.glmpca, unnamed data", {
  set.seed(2)
  m <- glmpca::glmpca(matrix(rpois(6 * 20, 3), nrow = 6), L = 2, fam = "poi")
  out <- model_parameters(m)
  expect_named(out, c("Variable", "PC1", "PC2", "Complexity"))
  expect_identical(nrow(out), 6L)
})
