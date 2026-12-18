test_that("format_order", {
  expect_identical(format_order(2), "second")
  expect_identical(format_order(45), "forty fifth")
  expect_identical(format_order(2, textual = FALSE), "2nd")
  expect_identical(format_order(45, textual = FALSE), "45th")
})

test_that("format() keeps columns listed in the idvars attribute", {
  m <- lm(mpg ~ factor(cyl) + wt, data = mtcars)
  out <- model_parameters(m)
  out$Xval <- seq_len(nrow(out))
  out$method <- "ols"

  fmt <- format(out, select = "minimal")
  expect_false(any(c("Xval", "method") %in% colnames(fmt)))

  attr(out, "idvars") <- "Xval"
  fmt <- format(out, select = "minimal")
  expect_true("Xval" %in% colnames(fmt))
  expect_false("method" %in% colnames(fmt))

  # idvars columns without any non-missing value are kept
  out$Xval <- NA_real_
  fmt <- format(out, select = "minimal")
  expect_true("Xval" %in% colnames(fmt))
})
