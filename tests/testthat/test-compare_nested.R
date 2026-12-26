test_that("compare_nested() matches drop1() for lm and glm", {
  d <- mtcars
  d$cyl <- factor(d$cyl)

  m <- lm(mpg ~ cyl + wt, data = d)
  out <- compare_nested(m)
  ref <- stats::drop1(m, test = "Chisq")
  expect_identical(out$Term, c("cyl", "wt"))
  expect_identical(colnames(out), c("Term", "Chi2", "df", "p"))
  expect_equal(out$df, ref$Df[-1], ignore_attr = TRUE)
  expect_equal(out$p, ref[["Pr(>Chi)"]][-1], tolerance = 1e-6, ignore_attr = TRUE)

  g <- glm(am ~ cyl + wt, family = binomial(), data = d)
  out <- compare_nested(g)
  ref <- stats::drop1(g, test = "LRT")
  expect_equal(out$Chi2, ref$LRT[-1], tolerance = 1e-6, ignore_attr = TRUE)
  expect_equal(out$p, ref[["Pr(>Chi)"]][-1], tolerance = 1e-6, ignore_attr = TRUE)
})

test_that("compare_nested() by parameter and with intercept", {
  d <- mtcars
  d$cyl <- factor(d$cyl)
  m <- lm(mpg ~ cyl + wt, data = d)
  out <- compare_nested(m, by = "parameter")
  expect_identical(out$Parameter, c("cyl6", "cyl8", "wt"))
  expect_true(all(out$df == 1))
  # for a single df, the LRT is close to the Wald test
  expect_lt(abs(out$p[3] - model_parameters(m)$p[4]), 1e-3)

  out <- compare_nested(m, intercept = TRUE)
  expect_identical(out$Term, c("Intercept", "cyl", "wt"))
})

test_that("compare_nested() with custom functions", {
  m <- lm(mpg ~ wt + hp, data = mtcars)
  out <- compare_nested(m, fn = function(full, reduced) AIC(reduced) - AIC(full))
  expect_named(out, c("wt", "hp"))
  expect_equal(
    out$wt,
    AIC(lm(mpg ~ hp, data = mtcars)) - AIC(m),
    tolerance = 1e-8
  )
  out <- compare_nested(
    m,
    fn = list(aic = function(full, reduced) AIC(reduced), bic = function(full, reduced) BIC(reduced))
  )
  expect_named(out$wt, c("aic", "bic"))
  expect_error(compare_nested(m, fn = "a"), "must be")
})

test_that("compare_nested() for mixed models", {
  skip_if_not_installed("lme4")
  m <- lme4::lmer(Reaction ~ Days + (1 | Subject), data = lme4::sleepstudy)
  out <- compare_nested(m)
  ref <- stats::drop1(m, test = "Chisq")
  expect_equal(out$Chi2, ref$LRT[-1], tolerance = 1e-4, ignore_attr = TRUE)
})

test_that("compare_nested() compares ML fits of REML models", {
  skip_if_not_installed("lme4")
  set.seed(3)
  d <- data.frame(g = gl(6, 5), x = rnorm(30))
  d$z <- ave(rnorm(30), d$g)
  d$y <- 0.3 * d$x + rnorm(6, 0, 2)[d$g] + rnorm(30) + d$z
  m <- lme4::lmer(y ~ x + z + (1 | g), data = d)
  ref <- suppressMessages(anova(m, update(m, . ~ . - z)))
  out <- compare_nested(m)
  expect_equal(out$Chi2[out$Term == "z"], ref$Chisq[2], tolerance = 1e-6)

  skip_if_not_installed("glmmTMB")
  m <- glmmTMB::glmmTMB(y ~ x + z + (1 | g), data = d, REML = TRUE)
  ref <- anova(update(m, REML = FALSE), update(m, . ~ . - z, REML = FALSE))
  out <- compare_nested(m)
  expect_equal(out$Chi2[out$Term == "z"], ref$Chisq[2], tolerance = 1e-6)
})

test_that("compare_nested() keeps offsets", {
  m1 <- glm(carb ~ wt + am + offset(log(qsec)), family = poisson, data = mtcars)
  m2 <- glm(carb ~ wt + am, family = poisson, data = mtcars, offset = log(qsec))
  ref <- stats::drop1(m1, test = "Chisq")$LRT[-1]
  expect_equal(compare_nested(m1)$Chi2, ref, tolerance = 1e-6)
  expect_equal(compare_nested(m2)$Chi2, ref, tolerance = 1e-6)

  m <- lm(mpg ~ wt + am, data = mtcars, offset = qsec / 10)
  ref <- stats::drop1(m, test = "Chisq")[["Pr(>Chi)"]][-1]
  expect_equal(compare_nested(m)$p, ref, tolerance = 1e-6)

  skip_if_not_installed("lme4")
  m <- lme4::lmer(mpg ~ wt + am + (1 | cyl), data = mtcars, offset = qsec / 10)
  ref <- suppressMessages(anova(m, update(m, . ~ . - wt)))
  expect_equal(compare_nested(m)$Chi2[1], ref$Chisq[2], tolerance = 1e-6)
})

test_that("compare_nested() handles column names with spaces", {
  d <- mtcars
  names(d)[names(d) == "wt"] <- "w t"
  m <- lm(mpg ~ `w t` + hp, data = d)
  ref <- stats::drop1(m, test = "Chisq")[["Pr(>Chi)"]][-1]
  expect_equal(compare_nested(m)$p, ref, tolerance = 1e-6)
})
