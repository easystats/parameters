test_that("model_parameters.scpca", {
  # Rounded result of `scPCA::scPCA()` for the first ten columns of
  # `scPCA::toy_df` and `scPCA::background_df`, with five rows of the scores.
  # The package is not in Suggests, because its dependency {BiocParallel}
  # (1.46.0) does not compile on the Linux runners with the release version of R.
  fit <- structure(
    list(
      rotation = matrix(
        c(
          0,
          0,
          0.2858,
          -0.504,
          0,
          0,
          0.5771,
          0.173,
          -0.549,
          0,
          0,
          0,
          0.01777,
          0,
          -0.2102,
          0,
          0.1005,
          0,
          0.1014,
          -0.967
        ),
        ncol = 2,
        dimnames = list(paste0("V", 1:10), c("V1", "V2"))
      ),
      x = matrix(
        c(-16.13, 25.96, -4.085, 7.792, -13.83, -11.35, -7.826, -18.17, -1.4, 13.85),
        ncol = 2,
        dimnames = list(NULL, c("V1", "V2"))
      ),
      contrast = 1,
      penalty = 0.1,
      center = TRUE,
      scale = FALSE
    ),
    class = "scpca"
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
  expect_false(any(is.nan(out$Complexity)))
  expect_false(anyNA(out$Complexity[!zero_rows]))

  # predict
  expect_equal(as.matrix(predict(out)), unname(fit$x), ignore_attr = TRUE)
  expect_error(predict(out, newdata = as.data.frame(fit$rotation)), regex = "newdata")

  # sort, threshold, labels
  expect_identical(nrow(model_parameters(fit, sort = TRUE)), 10L)
  thr <- model_parameters(fit, threshold = 0.2)
  expect_true(all(is.na(thr$PC1) | abs(thr$PC1) >= 0.2))
  lab <- model_parameters(fit, labels = letters[1:10])
  expect_named(lab, c("Variable", "Label", "PC1", "PC2", "Complexity"))

  # print
  expect_output(print(out), "contrast = 1 and penalty = 0.1", fixed = TRUE)
  expect_output(
    print(out, labels = letters[1:10]),
    "Loadings from Principal Component Analysis"
  )
})
