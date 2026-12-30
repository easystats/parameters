skip_on_cran()

skip_if_not_installed("mclogit")
skip_if_not_installed("withr")
skip_if_not(packageVersion("insight") > "0.19.1")

withr::with_options(list(parameters_exponentiate = FALSE), {
  data(Transport, package = "mclogit")
  invisible(capture.output({
    m1 <- mclogit::mclogit(cbind(resp, suburb) ~ distance + cost, data = Transport)
  }))

  data(housing, package = "MASS")
  invisible(capture.output({
    m2 <- mclogit::mblogit(Sat ~ Infl + Type + Cont, weights = Freq, data = housing)
  }))

  test_that("model_parameters.mclogit", {
    params <- model_parameters(m1)
    expect_snapshot(params, variant = snapshot_variant())
  })
  test_that("model_parameters.mblogit", {
    params <- model_parameters(m2)
    expect_snapshot(params, variant = snapshot_variant())
  })

  skip_on_os("mac")
  test_that("simulate_parameters.mblogit", {
    set.seed(1234)
    params <- simulate_parameters(m2)
    ref <- model_parameters(m2)
    expect_identical(params$Parameter, ref$Parameter)
    expect_identical(params$Response, ref$Response)
    # simulated draws differ between platforms
    expect_equal(params$Coefficient, ref$Coefficient, tolerance = 0.1)
    expect_equal(params$CI_low, ref$CI_low, tolerance = 0.1)
    expect_equal(params$CI_high, ref$CI_high, tolerance = 0.1)
  })
})
