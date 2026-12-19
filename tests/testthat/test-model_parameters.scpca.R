skip_on_cran()
skip_if_not_installed("scPCA")

test_that("model_parameters.scpca", {
  data("toy_df", package = "scPCA")
  data("background_df", package = "scPCA")
  set.seed(1)
  fit <- scPCA::scPCA(
    target = as.matrix(toy_df[, 1:10]),
    background = as.matrix(background_df[, 1:10]),
    n_centers = 2,
    contrasts = c(1, 10),
    penalties = c(0.1, 0.5),
    n_eigen = 2
  )

  out <- model_parameters(fit)
  expect_s3_class(out, "parameters_pca")
  expect_named(out, c("Variable", "PC1", "PC2", "Complexity"))
  expect_identical(out$Variable, rownames(fit$rotation))
  expect_equal(as.matrix(out[c("PC1", "PC2")]), unname(fit$rotation), ignore_attr = TRUE)
  expect_identical(attributes(out)$contrast, fit$contrast)
  expect_identical(attributes(out)$penalty, fit$penalty)
  expect_identical(attributes(out)$type, "scpca")

  # summary
  s <- attributes(out)$summary
  expect_equal(s$Eigenvalues, unname(apply(fit$x, 2, stats::var)), tolerance = 1e-8)
  expect_equal(sum(s$Variance_Proportion), 1, tolerance = 1e-8)
  expect_s3_class(summary(out), "parameters_pca_summary")

  # complexity is NA for variables with zero loadings on all components
  zero_rows <- rowSums(abs(fit$rotation)) == 0
  expect_true(any(zero_rows))
  expect_true(all(is.na(out$Complexity[zero_rows])))
  expect_false(anyNA(out$Complexity[!zero_rows]))

  # predict
  expect_equal(as.matrix(predict(out)), unname(fit$x), ignore_attr = TRUE)
  expect_error(predict(out, newdata = toy_df[, 1:10]), regex = "newdata")

  # sort, threshold, labels
  expect_identical(nrow(model_parameters(fit, sort = TRUE)), 10L)
  thr <- model_parameters(fit, threshold = 0.2)
  expect_true(all(is.na(thr$PC1) | abs(thr$PC1) >= 0.2))
  lab <- model_parameters(fit, labels = letters[1:10])
  expect_named(lab, c("Variable", "Label", "PC1", "PC2", "Complexity"))

  # print
  expect_output(print(out), "Sparse contrastive PCA with contrast")
  expect_output(print(out, labels = letters[1:10]), "Loadings from Principal Component Analysis")
})
