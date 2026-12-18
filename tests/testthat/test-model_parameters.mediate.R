skip_on_cran()
skip_if_not_installed("mediation")
skip_if_not_installed("MASS")

data(jobs, package = "mediation")
b <- lm(job_seek ~ treat + econ_hard + sex + age, data = jobs)
c <- lm(depress2 ~ treat + job_seek + econ_hard + sex + age, data = jobs)
set.seed(1234)
m1 <- mediation::mediate(b, c, sims = 50, treat = "treat", mediator = "job_seek")

b2 <- lm(job_seek ~ educ + sex, data = jobs)
c2 <- lm(depress2 ~ educ + job_seek + sex, data = jobs)
set.seed(1234)
m2 <- mediation::mediate(
  b2,
  c2,
  treat = "educ",
  mediator = "job_seek",
  sims = 50,
  control.value = "gradwk",
  treat.value = "somcol"
)

test_that("model_parameters.mediate-1", {
  params <- model_parameters(m1)
  expect_equal(
    params$Estimate,
    c(-0.01488, -0.04753, -0.06242, 0.16635),
    tolerance = 1e-2
  )
  expect_equal(params$Parameter, c("ACME", "ADE", "Total Effect", "Prop. Mediated"))
})

test_that("model_parameters.mediate-2", {
  params <- model_parameters(m2)
  expect_equal(
    params$Estimate,
    c(0.02484, -0.05793, -0.03309, -0.27914),
    tolerance = 1e-2
  )
  expect_equal(params$Parameter, c("ACME", "ADE", "Total Effect", "Prop. Mediated"))
})


test_that("model_parameters.mediate-3", {
  skip_on_cran()

  ## FIXME: bug in the latest CRAN version of the mediation package
  # maintainer contacted on 13. June 2025
  skip_if(TRUE)

  jobs$job_disc <- as.factor(jobs$job_disc)
  b.ord <- MASS::polr(
    job_disc ~ treat + econ_hard + sex + age,
    data = jobs,
    method = "probit",
    Hess = TRUE
  )
  d.bin <- glm(
    work1 ~ treat + job_disc + econ_hard + sex + age,
    data = jobs,
    family = binomial(link = "probit")
  )
  set.seed(1234)
  m3 <- mediation::mediate(
    b.ord,
    d.bin,
    sims = 50,
    treat = "treat",
    mediator = "job_disc"
  )

  params <- model_parameters(m3)

  expect_equal(
    params$Estimate,
    c(
      0.00216,
      0.00231,
      0.0486,
      0.04875,
      0.05091,
      0.03981,
      0.04829,
      0.00223,
      0.04868,
      0.04405
    ),
    tolerance = 1e-2
  )
  expect_equal(
    params$Parameter,
    c(
      "ACME (control)",
      "ACME (treated)",
      "ADE (control)",
      "ADE (treated)",
      "Total Effect",
      "Prop. Mediated (control)",
      "Prop. Mediated (treated)",
      "ACME (average)",
      "ADE (average)",
      "Prop. Mediated (average)"
    )
  )
  expect_equal(
    params$Component,
    c(
      "control",
      "treated",
      "control",
      "treated",
      "Total Effect",
      "control",
      "treated",
      "average",
      "average",
      "average"
    )
  )
})


test_that("model_parameters.mediate, note for proportion mediated outside 0-100%", {
  note <- "outside 0% to 100%"
  printed <- function(x) paste(capture.output(print(model_parameters(x))), collapse = " ")
  # direct effect of x on y: direct; effect of x on m: 1; effect of m on y: 1
  fit <- function(direct) {
    x <- rep(0:1, each = 1000)
    m <- x + rnorm(2000)
    d <- data.frame(x = factor(x), m = m, y = direct * x + m + rnorm(2000))
    mediation::mediate(
      lm(m ~ x, d),
      lm(y ~ x + m, d),
      treat = "x",
      mediator = "m",
      sims = 100
    )
  }
  set.seed(111)

  # proportion mediated 0.5, narrow interval
  m_in <- fit(1)
  expect_equal(model_parameters(m_in)$Estimate[4], 0.5, tolerance = 0.1)
  expect_no_match(printed(m_in), note, fixed = TRUE)

  # suppression: indirect effect 1, direct effect -0.5, proportion mediated 2
  m_sup <- fit(-0.5)
  expect_gt(model_parameters(m_sup)$Estimate[4], 1)
  expect_match(printed(m_sup), note, fixed = TRUE)

  # estimate within 0-100%, interval outside
  expect_gt(model_parameters(m1)$Estimate[4], 0)
  expect_lt(model_parameters(m1)$Estimate[4], 1)
  expect_true(model_parameters(m1)$CI_low[4] < 0)
  expect_match(printed(m1), note, fixed = TRUE)
})
