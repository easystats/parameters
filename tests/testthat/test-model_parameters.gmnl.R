skip_if_not_installed("gmnl")
skip_if_not_installed("mlogit")
skip_if_not_installed("insight", minimum_version = "1.7.0.20")

test_that("model_parameters.gmnl keeps alternative-specific constants", {
  data("Electricity", package = "mlogit")
  electr <- mlogit::mlogit.data(
    Electricity,
    id.var = "id",
    choice = "choice",
    varying = 3:26,
    shape = "wide",
    sep = ""
  )
  void <- capture.output(
    m <- gmnl::gmnl( # nolint: implicit_assignment_linter.
      choice ~ pf + cl + loc + wk + tod + seas,
      data = electr,
      model = "mnl"
    )
  )
  ct <- summary(m)$CoefTable
  out <- model_parameters(m)
  expect_identical(nrow(out), 9L)
  expect_identical(out$Parameter, rownames(ct))
  expect_equal(out$Coefficient, unname(ct[, 1]), tolerance = 1e-4)
  expect_equal(out$SE, unname(ct[, 2]), tolerance = 1e-4)
  expect_equal(out$p, unname(ct[, 4]), tolerance = 1e-4)
  expect_equal(out$z, unname(ct[, 3]), tolerance = 1e-4)
  expect_false(anyNA(out$CI_low))
  expect_identical(nrow(model_parameters(m, ci = NULL)), 9L)
})
