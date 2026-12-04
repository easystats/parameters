skip_if_not_installed("circular")

angles <- circular::circular(c(0, 35, 60, 90, 120, 150, 185, 270), units = "degrees")

test_that("model_parameters supports the circular Rayleigh test", {
  result <- circular::rayleigh.test(angles)
  params <- model_parameters(result)

  expect_s3_class(params, "parameters_model")
  expect_named(params, c("Statistic", "p"))
  expect_identical(params$Statistic, result$statistic)
  expect_identical(params$p, result$p.value)
  expect_output(print(params), "Statistic", fixed = TRUE)
})

circular_tests <- list(
  Kuiper = circular::kuiper.test,
  Watson = circular::watson.test,
  `Rao spacing` = circular::rao.spacing.test
)

for (test_name in names(circular_tests)) {
  test_that(paste("model_parameters supports the circular", test_name, "test"), {
    result <- circular_tests[[test_name]](angles, alpha = 0.05)
    params <- model_parameters(result)

    expect_s3_class(params, "parameters_model")
    expect_named(params, "Statistic")
    expect_identical(params$Statistic, result$statistic)
    expect_output(print(params), "Statistic", fixed = TRUE)
  })
}
