skip_if_not_installed("gmnl")
skip_if_not_installed("mlogit")
skip_if_not_installed("insight", minimum_version = "1.7.0.20")

test_that("model_parameters.gmnl keeps alternative-specific constants", {
  # formula.tools registers an as.character() method that changes how gmnl
  # handles formulas. Fit the fixture in a clean session.
  m <- callr::r(
    function() {
      data("Electricity", package = "mlogit")
      electr <- mlogit::mlogit.data(
        Electricity,
        id.var = "id",
        choice = "choice",
        varying = 3:26,
        shape = "wide",
        sep = ""
      )
      gmnl::gmnl(choice ~ pf + cl + loc + wk + tod + seas, data = electr, model = "mnl")
    },
    user_profile = FALSE
  )
  ct <- summary(m)$CoefTable
  out <- model_parameters(m)
  expect_shape(out, nrow = 9L)
  expect_identical(out$Parameter, rownames(ct))
  expect_equal(out$Coefficient, unname(ct[, 1]), tolerance = 1e-4)
  expect_equal(out$SE, unname(ct[, 2]), tolerance = 1e-4)
  expect_equal(out$p, unname(ct[, 4]), tolerance = 1e-4)
  expect_equal(out$z, unname(ct[, 3]), tolerance = 1e-4)
  expect_false(anyNA(out$CI_low))
  expect_shape(model_parameters(m, ci = NULL), nrow = 9L)
})
