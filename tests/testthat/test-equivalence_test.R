skip_if_not_installed("bayestestR")

test_that("equivalence_test", {
  data(mtcars)
  m <- lm(mpg ~ gear + wt + cyl + hp, data = mtcars)
  x <- equivalence_test(m)
  expect_identical(c(nrow(x), ncol(x)), c(5L, 9L))

  expect_type(capture.output(equivalence_test(m)), "character")
  expect_snapshot(print(x), variant = snapshot_variant())
})

test_that("equivalence_test, robust", {
  skip_if_not_installed("sandwich")
  data(mtcars)
  m <- lm(mpg ~ gear + wt + cyl + hp, data = mtcars)
  x <- equivalence_test(m, vcov = "HC3")
  expect_snapshot(print(x), variant = snapshot_variant())
})

test_that("equivalence_test, robust", {
  skip_on_cran()
  skip_if_not_installed("glmmTMB")

  set.seed(123)
  sim_data <- data.frame(
    x = rbeta(100, 2, 5),
    y = sample(0:1, 100, replace = TRUE),
    z = rnorm(100),
    dataset = rep(1:10, each = 10)
  )

  mod <- glmmTMB::glmmTMB(
    x ~ y * z + (1 | dataset),
    data = sim_data,
    family = glmmTMB::beta_family(link = "logit")
  )
  out <- equivalence_test(mod)
  expect_identical(dim(out), c(4L, 10L))
  expect_identical(
    out$ROPE_Equivalence,
    c("Rejected", "Undecided", "Accepted", "Undecided")
  )
  expect_equal(out$SGPV, c(0, 0.802, 0.939, 0.631), tolerance = 1e-3)
})

test_that("equivalence_test, SGPV does not depend on the rule", {
  data(qol_cancer)
  m <- lm(QoL ~ time + age + education, data = qol_cancer)
  sgpv <- lapply(
    c("bayes", "classic", "cet"),
    function(r) equivalence_test(m, rule = r)$SGPV
  )
  expect_equal(sgpv[[2]], sgpv[[1]], tolerance = 0.01)
  expect_equal(sgpv[[3]], sgpv[[1]], tolerance = 0.01)
  expect_equal(sgpv[[1]][2], 0.863, tolerance = 0.01)
  expect_equal(sgpv[[2]][2], 0.863, tolerance = 0.01)
})

test_that("equivalence_test, unequal rope-range", {
  data(iris)
  m <- lm(Sepal.Length ~ Species, data = iris)
  rez <- equivalence_test(m, range = c(-Inf, 0.1))
  expect_identical(rez$ROPE_Equivalence, c("Rejected", "Rejected", "Rejected"))
  expect_identical(rez$ROPE_low, c(-Inf, -Inf, -Inf))

  rez <- equivalence_test(m, range = c(-99, 0.1))
  expect_identical(rez$ROPE_Equivalence, c("Rejected", "Rejected", "Rejected"))
  expect_identical(rez$ROPE_low, c(-99, -99, -99))

  data(mtcars)
  mtcars[c("gear", "cyl")] <- lapply(mtcars[c("gear", "cyl")], as.factor)
  m <- lm(mpg ~ hp + gear + cyl, data = mtcars)

  rez <- equivalence_test(m, range = c(-Inf, 0.5))
  expect_identical(
    rez$ROPE_Equivalence,
    c("Rejected", "Accepted", "Undecided", "Rejected", "Accepted", "Undecided")
  )

  # validate that range of CI equals approximated normal distribution
  diff_ci <- abs(diff(c(rez$CI_low[3], rez$CI_high[3])))
  set.seed(123)
  out <- bayestestR::distribution_normal(
    n = 1000,
    mean = rez$CI_high[3] - (diff_ci / 2),
    sd = (diff_ci / 2) / 3.290525
  )
  expect_equal(range(out)[1], rez$CI_low[3], tolerance = 1e-4)
  expect_equal(range(out)[2], rez$CI_high[3], tolerance = 1e-4)
  # need procedure for SGP here...
  diff_ci <- abs(diff(c(rez$CI_low[3], rez$CI_high[3])))
  # default rule "classic" uses a 90% interval for a 95% `ci`
  z_value <- stats::qnorm((1 + 0.9) / 2)
  sd_dist <- diff_ci / diff(c(-1 * z_value, z_value))
  set.seed(123)
  out <- bayestestR::distribution_normal(
    n = 10000,
    mean = rez$CI_high[3] - (diff_ci / 2),
    sd = sd_dist
  )
  expect_equal(
    rez$SGPV[3],
    bayestestR::rope(out, range = c(-Inf, 0.5), ci = 1)$ROPE_Percentage,
    tolerance = 1e-4
  )

  rez <- equivalence_test(m, range = c(-0.5, 0.5))
  expect_identical(
    rez$ROPE_Equivalence,
    c("Rejected", "Accepted", "Undecided", "Rejected", "Rejected", "Undecided")
  )

  rez <- equivalence_test(m, range = c(-2, 2))
  expect_identical(
    rez$ROPE_Equivalence,
    c("Rejected", "Accepted", "Undecided", "Rejected", "Rejected", "Undecided")
  )
})

test_that("equivalence_test, unequal rope-range, plots", {
  skip_on_cran()
  skip_if_not_installed("see")
  skip_if_not_installed("vdiffr")
  data(iris)
  m <- lm(Sepal.Length ~ Species, data = iris)
  rez <- equivalence_test(m, range = c(-Inf, 0.1))
  vdiffr::expect_doppelganger(
    "Equivalence-Test 1",
    plot(rez),
    variant = snapshot_variant()
  )

  rez <- equivalence_test(m, range = c(-99, 0.1))
  vdiffr::expect_doppelganger(
    "Equivalence-Test 2",
    plot(rez),
    variant = snapshot_variant()
  )

  data(mtcars)
  mtcars[c("gear", "cyl")] <- lapply(mtcars[c("gear", "cyl")], as.factor)
  m <- lm(mpg ~ hp + gear + cyl, data = mtcars)

  rez <- equivalence_test(m, range = c(-Inf, 0.5))
  vdiffr::expect_doppelganger(
    "Equivalence-Test 3",
    plot(rez),
    variant = snapshot_variant()
  )

  rez <- equivalence_test(m, range = c(-0.5, 0.5))
  vdiffr::expect_doppelganger(
    "Equivalence-Test 4",
    plot(rez),
    variant = snapshot_variant()
  )

  rez <- equivalence_test(m, range = c(-2, 2))
  vdiffr::expect_doppelganger(
    "Equivalence-Test 5",
    plot(rez),
    variant = snapshot_variant()
  )
})

test_that("equivalence_test.estimate_means() keeps idvars columns", {
  skip_if_not_installed("modelbased")
  skip_if_not_installed("emmeans")

  # the call is re-evaluated by equivalence_test(), so the model must be global
  m_idvars <- lm(mpg ~ factor(cyl) * am + wt, data = mtcars)
  assign("m_idvars", m_idvars, envir = globalenv())
  withr::defer(rm("m_idvars", envir = globalenv()))
  em <- modelbased::estimate_means(m_idvars, by = c("cyl", "am"), backend = "emmeans")

  # without idvars, only the first focal term identifies rows
  out <- equivalence_test(em)
  expect_null(attr(out, "idvars"))
  expect_false("am" %in% colnames(out))

  # modelbased and bayestestR set the attribute for Bayesian models
  attr(em, "idvars") <- c("cyl", "am")
  out <- equivalence_test(em)
  expect_identical(attr(out, "idvars"), c("cyl", "am"))
  expect_identical(colnames(out)[1:2], c("cyl", "am"))
  expect_identical(out$am, as.data.frame(em)$am)
  expect_length(out$am, nrow(em))

  # attribute survives formatting
  fmt <- format(out)
  expect_true(all(c("cyl", "am") %in% colnames(fmt)))
  expect_output(print(out), "cyl | am", fixed = TRUE)
})
