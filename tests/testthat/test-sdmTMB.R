skip_on_cran()
skip_if_not_installed("sdmTMB")

dat <- subset(sdmTMB::pcod, year == 2011)
m <- sdmTMB::sdmTMB(
  present ~ depth_scaled,
  data = dat,
  family = binomial(),
  spatial = "off"
)
m3 <- sdmTMB::sdmTMB(
  density ~ depth_scaled,
  data = dat,
  family = sdmTMB::delta_gamma(),
  spatial = "off"
)
tidy1 <- suppressMessages(sdmTMB::tidy(m3, model = 1))
tidy2 <- suppressMessages(sdmTMB::tidy(m3, model = 2))
tidy0 <- suppressMessages(sdmTMB::tidy(m))
# delta models need the get_varcov() method of insight that returns both components
delta_varcov_ok <- nrow(insight::get_varcov(m3)) == 4L

test_that("standard_error, sdmTMB", {
  expect_silent(se <- standard_error(m))
  expect_named(se, c("Parameter", "SE", "Component"))
  expect_equal(se$SE, tidy0$std.error, tolerance = 1e-4)

  skip_if_not(delta_varcov_ok)
  expect_silent(se <- standard_error(m3, component = "all"))
  expect_named(se, c("Parameter", "SE", "Component"))
  expect_identical(se$Component, rep(c("conditional", "delta"), each = 2))
  expect_equal(se$SE[1:2], tidy1$std.error, tolerance = 1e-4)
  expect_equal(se$SE[3:4], tidy2$std.error, tolerance = 1e-4)
  expect_equal(
    standard_error(m3, component = "delta")$SE,
    tidy2$std.error,
    tolerance = 1e-4
  )
})

test_that("model_parameters, sdmTMB", {
  expect_no_warning(out <- model_parameters(m))
  expect_identical(
    colnames(out),
    c("Parameter", "Coefficient", "SE", "CI", "CI_low", "CI_high", "z", "df_error", "p")
  )
  expect_equal(out$Coefficient, tidy0$estimate, tolerance = 1e-4)
  expect_equal(out$SE, tidy0$std.error, tolerance = 1e-4)
  expect_length(capture.output(invisible(model_parameters(m))), 0)
})

test_that("model_parameters, sdmTMB delta model", {
  skip_if_not(delta_varcov_ok)
  expect_no_warning(out <- model_parameters(m3))
  expect_length(capture.output(invisible(model_parameters(m3))), 0)
  expect_identical(nrow(out), 4L)
  expect_identical(out$Component, rep(c("conditional", "delta"), each = 2))
  expect_equal(out$Coefficient[1:2], tidy1$estimate, tolerance = 1e-4)
  expect_equal(out$Coefficient[3:4], tidy2$estimate, tolerance = 1e-4)
  expect_equal(out$SE[1:2], tidy1$std.error, tolerance = 1e-4)
  expect_equal(out$SE[3:4], tidy2$std.error, tolerance = 1e-4)

  out2 <- model_parameters(m3, component = "delta")
  expect_identical(nrow(out2), 2L)
  expect_equal(out2$SE, tidy2$std.error, tolerance = 1e-4)

  txt <- capture.output(print(out))
  expect_true(any(grepl("delta", txt, fixed = TRUE)))
})

test_that("model_parameters, sdmTMB, vcov is not supported", {
  expect_warning(
    model_parameters(m, vcov = "HC3"),
    regexp = "not supported",
    fixed = TRUE
  )
})
