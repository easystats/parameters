skip_on_cran()
skip_if(getRversion() < "4.2.0")

test_that("labelled works", {
  data(efc, package = "datawizard")
  model <- lm(neg_c_7 ~ e42dep + c172code, data = efc)

  # default printing
  expect_identical(
    capture.output(print(model_parameters(model), table_width = Inf)),
    c(
      "Parameter   | Coefficient |   SE |         95% CI | t(80) |     p",
      "-----------------------------------------------------------------",
      "(Intercept) |        8.72 | 3.56 | [ 1.63, 15.80] |  2.45 | 0.017",
      "e42dep [2]  |       -1.00 | 3.72 | [-8.41,  6.41] | -0.27 | 0.789",
      "e42dep [3]  |        2.68 | 3.16 | [-3.60,  8.96] |  0.85 | 0.398",
      "e42dep [4]  |        3.88 | 3.10 | [-2.29, 10.04] |  1.25 | 0.214",
      "c172code    |        1.14 | 0.93 | [-0.70,  2.99] |  1.23 | 0.221"
    )
  )

  # `pretty_names` in call to `model_parameters()` skips cleaning
  expect_identical(
    capture.output(print(
      model_parameters(model, pretty_names = FALSE),
      table_width = Inf
    )),
    c(
      "Parameter   | Coefficient |   SE |         95% CI | t(80) |     p",
      "-----------------------------------------------------------------",
      "(Intercept) |        8.72 | 3.56 | [ 1.63, 15.80] |  2.45 | 0.017",
      "e42dep2     |       -1.00 | 3.72 | [-8.41,  6.41] | -0.27 | 0.789",
      "e42dep3     |        2.68 | 3.16 | [-3.60,  8.96] |  0.85 | 0.398",
      "e42dep4     |        3.88 | 3.10 | [-2.29, 10.04] |  1.25 | 0.214",
      "c172code    |        1.14 | 0.93 | [-0.70,  2.99] |  1.23 | 0.221"
    )
  )

  # else, by default, we have pretty names and value labels. to print
  # value labels, need to tell this in print method
  expect_identical(
    capture.output(print(
      model_parameters(model),
      pretty_names = "labels",
      table_width = Inf
    )),
    c(
      "Parameter                                 | Coefficient |   SE |         95% CI | t(80) |     p",
      "-----------------------------------------------------------------------------------------------",
      "(Intercept)                               |        8.72 | 3.56 | [ 1.63, 15.80] |  2.45 | 0.017",
      "elder's dependency [slightly dependent]   |       -1.00 | 3.72 | [-8.41,  6.41] | -0.27 | 0.789",
      "elder's dependency [moderately dependent] |        2.68 | 3.16 | [-3.60,  8.96] |  0.85 | 0.398",
      "elder's dependency [severely dependent]   |        3.88 | 3.10 | [-2.29, 10.04] |  1.25 | 0.214",
      "carer's level of education                |        1.14 | 0.93 | [-0.70,  2.99] |  1.23 | 0.221"
    )
  )
})


test_that("random-effect group labels are available at print time", {
  skip_if_not_installed("glmmTMB")
  withr::local_options(list(parameters_labels = FALSE))
  dat <- mtcars
  dat$gear <- factor(dat$gear)
  attr(dat$gear, "label") <- "Number of forward gears"
  attr(dat$mpg, "label") <- "Miles per gallon"
  model <- glmmTMB::glmmTMB(cyl ~ mpg + (1 | gear), data = dat)
  params <- model_parameters(model, effects = "all", ci_random = FALSE)

  output <- paste(capture.output(print(params, pretty_names = "labels")), collapse = "\n")
  expect_match(output, "SD (Intercept: Number of forward gears)", fixed = TRUE)
  expect_match(output, "Miles per gallon", fixed = TRUE)
  expect_match(output, "SD (Residual)", fixed = TRUE)

  output <- paste(capture.output(print(params)), collapse = "\n")
  expect_match(output, "SD (Intercept: gear)", fixed = TRUE)
})

for (engine in c("glmmTMB", "lme4", "nlme")) {
  test_that(paste(engine, "distinguishes a Residual grouping variable from the residual SD"), {
    skip_if_not_installed(engine)
    if (engine == "nlme") {
      skip_if_not_installed("lme4")
    }
    dat <- mtcars
    dat$Residual <- factor(dat$gear)
    attr(dat$Residual, "label") <- "Gear group label"
    model <- switch(
      engine,
      glmmTMB = glmmTMB::glmmTMB(cyl ~ mpg + (1 | Residual), data = dat),
      lme4 = lme4::lmer(cyl ~ mpg + (1 | Residual), data = dat),
      nlme = nlme::lme(cyl ~ mpg, random = ~1 | Residual, data = dat)
    )
    params <- model_parameters(
      model,
      effects = "random",
      pretty_names = "labels",
      ci_random = FALSE,
      verbose = FALSE
    )

    expect_identical(params$Group[params$Parameter == "SD (Intercept)"], "Gear group label")
    expect_identical(params$Group[params$Parameter == "SD (Observations)"], "Residual")
  })
}
