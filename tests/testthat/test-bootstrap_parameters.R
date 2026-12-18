skip_on_cran()
skip_if_not_installed("boot")

test_that("bootstrap_parameters.bootstrap_model", {
  data(iris)
  m_draws <- lm(Sepal.Length ~ Sepal.Width + Petal.Length, data = iris)
  set.seed(123)
  draws <- bootstrap_model(m_draws)
  draws$lin_comb <- draws$Sepal.Width - draws$Petal.Length
  out <- bootstrap_parameters(draws)
  expect_snapshot(print(out), variant = snapshot_variant())
})

test_that("bootstrap summaries exponentiate estimates and intervals", {
  model <- glm(mpg ~ wt, data = mtcars, family = quasipoisson)
  set.seed(123)
  out <- bootstrap_parameters(model, iterations = 40, exponentiate = TRUE)
  draws <- attr(out, "boot_samples")
  raw <- bootstrap_parameters(draws)
  from_draws <- model_parameters(draws, exponentiate = TRUE)

  for (column in c("Coefficient", "CI_low", "CI_high")) {
    expect_equal(out[[column]], exp(raw[[column]]))
    expect_equal(from_draws[[column]], exp(raw[[column]]))
  }
  expect_identical(out$p, raw$p)
  expect_true(attr(out, "exponentiate"))
  expect_identical(attr(from_draws, "boot_samples"), draws)
})

test_that("bootstrap_model intercept-only", {
  y <- 1:10
  mod <- lm(y ~ 1)
  set.seed(123)
  out <- bootstrap_model(mod, iterations = 20)
  expect_equal(
    as.numeric(out),
    c(
      6.3,
      4.8,
      7,
      6,
      6.3,
      6.7,
      6.6,
      6.6,
      6.1,
      6.1,
      6.3,
      6.3,
      6.1,
      7.2,
      5.9,
      5.6,
      5.7,
      6.8,
      6.7,
      6.4
    ),
    tolerance = 1e-2
  )
})

test_that("bootstrap_model semiparametric for merMod", {
  skip_if_not_installed("lme4")
  data(sleepstudy, package = "lme4")
  m <- lme4::lmer(Reaction ~ Days + (1 | Subject), data = sleepstudy)
  set.seed(123)
  out <- bootstrap_model(m, iterations = 20, type = "semiparametric")
  expect_named(out, c("(Intercept)", "Days"))
  expect_identical(nrow(out), 20L)
})

test_that("bootstrap_model resamples clusters for clmm", {
  skip_if_not_installed("ordinal")
  data(wine, package = "ordinal")
  m <- ordinal::clmm(rating ~ temp + contact + (1 | judge), data = wine)
  .expect_cluster_bootstrap(m, wine, "judge")

  set.seed(42)
  draws <- bootstrap_model(m, iterations = 20)
  set.seed(42)
  out <- model_parameters(m, bootstrap = TRUE, iterations = 20, verbose = FALSE)
  expected <- bootstrap_parameters(draws)
  expect_equal(out$Coefficient, expected$Coefficient, tolerance = 1e-10)
})

test_that("bootstrap_model errors for grouping factors that do not nest", {
  skip_if_not_installed("ordinal")
  data(wine, package = "ordinal")
  m <- ordinal::clmm(rating ~ temp + (1 | judge) + (1 | bottle), data = wine)
  expect_error(bootstrap_model(m, iterations = 5), regex = "`judge`.*`bottle`")

  # panels of judges, with judge 3 in two panels
  wine$panel <- factor(c(1, 1, 1, 2, 2, 2, 3, 3, 3)[wine$judge])
  wine$panel[wine$judge == "3" & wine$temp == "warm"] <- "2"
  m <- ordinal::clmm(rating ~ temp + (1 | panel) + (1 | judge), data = wine)
  expect_error(bootstrap_model(m, iterations = 5), regex = "`panel`.*`judge`")
})

test_that("bootstrap_model resamples the factor that others nest in by data", {
  skip_if_not_installed("ordinal")
  data(wine, package = "ordinal")
  # panels of three judges each, as separate terms of the formula; a panel that
  # is drawn twice needs new judge labels too
  wine$panel <- factor(c(1, 1, 1, 2, 2, 2, 3, 3, 3)[wine$judge])
  m <- ordinal::clmm(rating ~ temp + (1 | panel) + (1 | judge), data = wine)
  .expect_cluster_bootstrap(m, wine, "panel", relabel = c("panel", "judge"))
})

test_that("bootstrap_model resamples the factor with the most clusters", {
  skip_if_not_installed("ordinal")
  data(wine, package = "ordinal")
  # the cells of judge:temp nest in both factors; judge has 9 levels and temp 2,
  # and temp keeps its labels, because the term also has judge
  m <- ordinal::clmm(rating ~ temp + (1 | judge:temp), data = wine)
  .expect_cluster_bootstrap(m, wine, "judge")
})

test_that("bootstrap_model resamples a factor that is not a fixed effect", {
  skip_if_not_installed("ordinal")
  data(wine, package = "ordinal")
  # judge (9 levels) and temp (2 levels) both qualify, but judge is a fixed
  # effect here
  m <- ordinal::clmm(rating ~ judge + (1 | judge:temp), data = wine)
  groups <- .bootstrap_cluster_groups(m, insight::get_data(m, verbose = FALSE))
  expect_identical(groups$top, "temp")
  expect_identical(groups$relabel, "temp")
})

test_that("bootstrap_model resamples a factor that others nest in through a middle factor", {
  skip_if_not_installed("ordinal")
  # 12 teachers in 4 schools, and students 1 to 5 in each teacher's class; the
  # formula nests student in teacher, and the data nest teacher in school
  set.seed(5)
  d <- expand.grid(obs = 1:2, student = factor(1:5), teacher = factor(1:12))
  d$school <- factor((as.numeric(d$teacher) - 1) %/% 3 + 1)
  d$x <- rnorm(nrow(d))
  latent <- d$x + rnorm(4)[d$school] + rnorm(12)[d$teacher] + rnorm(nrow(d))
  d$rating <- cut(latent, c(-Inf, -1, 0, 1, Inf), ordered_result = TRUE)
  m <- ordinal::clmm(rating ~ x + (1 | school) + (1 | teacher / student), data = d)
  .expect_cluster_bootstrap(m, d, "school", relabel = c("school", "teacher", "student"))
})

test_that("bootstrap_model keeps nested grouping factors that are fixed effects", {
  skip_if_not_installed("nlme")
  # insight::find_random() needs reformulas to parse the random formula of lme
  skip_if_not_installed("reformulas")
  skip_if_not_installed("withr")
  withr::local_package("nlme")
  set.seed(3)
  d <- data.frame(
    subject = factor(rep(1:10, each = 4)),
    cond = factor(rep(c("a", "b"), 20))
  )
  d$y <- rnorm(10)[d$subject] + (d$cond == "b") + rnorm(40)
  m <- nlme::lme(y ~ cond, random = ~ 1 | subject / cond, data = d)
  .expect_cluster_bootstrap(m, d, "subject")
  set.seed(42)
  expect_identical(nrow(bootstrap_model(m, iterations = 20)), 20L)
})

test_that("bootstrap_model errors for relabelled grouping factors that are fixed effects", {
  skip_if_not_installed("nlme")
  skip_if_not_installed("lme4")
  data(sleepstudy, package = "lme4")
  d <- sleepstudy
  d$grp <- factor(as.numeric(d$Subject) > 9)
  m <- nlme::lme(Reaction ~ Days + grp, random = ~ 1 | grp / Subject, data = d)
  expect_error(bootstrap_model(m, iterations = 5), regex = "labels in `grp`")
})

test_that("bootstrap_model errors if refits do not return the parameters", {
  skip_if_not_installed("ordinal")
  data(wine, package = "ordinal")
  m <- ordinal::clmm(rating ~ temp + (1 | judge), data = wine)
  get_parameters <- insight::get_parameters
  # rename the parameters of refitted models from the n-th refit on: the first
  # refit is on all clusters, and later ones are the draws
  rename_from <- function(n) {
    refits <- 0
    function(x, ...) {
      out <- get_parameters(x, ...)
      if (!identical(x, m)) {
        refits <<- refits + 1
        if (refits >= n) {
          out$Parameter <- paste0(out$Parameter, "_x")
        }
      }
      out
    }
  }
  local_mocked_bindings(get_parameters = rename_from(1), .package = "insight")
  expect_error(
    bootstrap_model(m, iterations = 3),
    regex = "does not return the parameters"
  )
  local_mocked_bindings(get_parameters = rename_from(2), .package = "insight")
  expect_error(
    bootstrap_model(m, iterations = 3),
    regex = "None of the bootstrap samples"
  )
})

test_that("bootstrap_model errors for permutation type in mixed models", {
  skip_if_not_installed("ordinal")
  data(wine, package = "ordinal")
  m <- ordinal::clmm(rating ~ temp + (1 | judge), data = wine)
  expect_error(
    bootstrap_model(m, iterations = 5, type = "permutation"),
    regex = "\"permutation\""
  )
})

test_that("bootstrap_model shows the error if the refit on all clusters fails", {
  skip_if_not_installed("nlme")
  skip_if_not_installed("lme4")
  skip_if("package:nlme" %in% search(), "nlme is attached")
  data(sleepstudy, package = "lme4")
  # without nlme attached, update() cannot find `lme.formula()`
  m <- nlme::lme(Reaction ~ Days, random = ~ 1 | Subject, data = sleepstudy)
  expect_error(bootstrap_model(m, iterations = 2), regex = "lme.formula")
})

test_that("bootstrap_model semiparametric errors for glmmTMB", {
  skip_if_not_installed("glmmTMB")
  skip_if_not_installed("lme4")
  data(sleepstudy, package = "lme4")
  m <- glmmTMB::glmmTMB(Reaction ~ Days + (1 | Subject), data = sleepstudy)
  expect_error(
    bootstrap_model(m, iterations = 5, type = "semiparametric"),
    regex = "not available for models from"
  )
})

# refit the model to responses drawn with simulate(), one draw per iteration
.parametric_draws <- function(model, data, response, iterations) {
  t(vapply(
    seq_len(iterations),
    function(i) {
      d <- data
      d[[response]] <- stats::simulate(model, nsim = 1)[[1]]
      stats::coef(stats::update(model, data = d))
    },
    numeric(length(stats::coef(model)))
  ))
}

test_that("bootstrap_model parametric refits to simulated responses", {
  m <- lm(mpg ~ wt + hp, data = mtcars)
  set.seed(42)
  out <- bootstrap_model(m, iterations = 50, type = "parametric")
  set.seed(42)
  expected <- .parametric_draws(m, mtcars, "mpg", 50)
  expect_named(out, c("(Intercept)", "wt", "hp"))
  expect_equal(unname(as.matrix(out)), unname(expected), tolerance = 1e-10)
})

# the error message wraps at the console width, so spaces in `pattern` match
# any white space
.expect_parametric_error <- function(model, pattern) {
  expect_error(
    bootstrap_model(model, iterations = 5, type = "parametric"),
    regexp = gsub(" ", "\\s+", pattern, fixed = TRUE)
  )
}

test_that("bootstrap_model parametric errors for models without usable simulate()", {
  skip_if_not_installed("ordinal")
  skip_if_not_installed("nlme")
  data(wine, package = "ordinal")
  data(Orthodont, package = "nlme")
  use_ordinary <- ".*Use `type = \"ordinary\"` instead"

  .expect_parametric_error(
    ordinal::clm(rating ~ temp, data = wine),
    paste0("`simulate\\(\\)` does not work for models of class `clm`", use_ordinary)
  )
  .expect_parametric_error(
    nlme::lme(distance ~ age, random = ~ 1 | Subject, data = Orthodont),
    paste0(
      "`simulate\\(\\)` does not return one numeric response per row for models of class `lme`",
      use_ordinary
    )
  )
})

test_that("bootstrap_model parametric errors if simulate() and the data differ in rows", {
  m <- lm(Ozone ~ Wind, data = airquality, na.action = na.exclude)
  .expect_parametric_error(
    m,
    "`simulate\\(\\)` returns 153 responses, but the model data has 116 rows.*Use `type = \"ordinary\"` instead"
  )
  # rows with missing values that are dropped from both are fine
  set.seed(42)
  out <- bootstrap_model(
    lm(Ozone ~ Wind, data = airquality),
    iterations = 5,
    type = "parametric"
  )
  expect_shape(out, dim = c(5L, 2L))
})

test_that("bootstrap_model parametric gives no warning if no seed exists yet", {
  skip_if_not_installed("ordinal")
  skip_if_not_installed("withr")
  data(wine, package = "ordinal")
  m <- ordinal::clm(rating ~ temp, data = wine)
  withr::with_preserve_seed({
    rm(".Random.seed", envir = globalenv())
    expect_no_warning(.expect_parametric_error(
      m,
      "does not work for models of class `clm`"
    ))
    expect_false(exists(".Random.seed", envir = globalenv(), inherits = FALSE))
  })
})

test_that("bootstrap_model parametric errors for responses that are not a data column", {
  skip_if_not_installed("lme4")
  data(cbpp, package = "lme4")
  use_ordinary <- ".*Use `type = \"ordinary\"` instead"

  .expect_parametric_error(
    glm(cbind(incidence, size - incidence) ~ period, family = binomial, data = cbpp),
    paste0(
      "response `cbind\\(incidence, size - incidence\\)` is not one column of the data",
      use_ordinary
    )
  )
})

test_that("bootstrap_parameters returns zero-inflation components of glmmTMB models", {
  skip_if_not_installed("glmmTMB")
  data(Salamanders, package = "glmmTMB")
  m <- glmmTMB::glmmTMB(
    count ~ mined + (1 | site),
    ziformula = ~mined,
    family = poisson,
    data = Salamanders
  )
  set.seed(123)
  b <- bootstrap_model(m, iterations = 5)
  expect_named(b, c("(Intercept)", "minedno", "(Intercept)_zi", "minedno_zi"))
  b$lin_comb <- b$minedno - b$minedno_zi
  out <- bootstrap_parameters(b)
  expect_identical(
    out$Parameter,
    c("(Intercept)", "minedno", "(Intercept)", "minedno", "lin_comb")
  )
  expect_identical(
    out$Component,
    c("conditional", "conditional", "zero_inflated", "zero_inflated", "conditional")
  )
  estimates <- insight::get_parameters(m)$Estimate
  expect_lt(max(abs(out$Coefficient[1:4] - estimates)), 0.5)
})

test_that("model_parameters with bootstrap uses component for glmmTMB", {
  skip_if_not_installed("glmmTMB")
  data(Salamanders, package = "glmmTMB")
  m <- glmmTMB::glmmTMB(
    count ~ mined + (1 | site),
    ziformula = ~mined,
    dispformula = ~mined,
    family = glmmTMB::nbinom2,
    data = Salamanders
  )
  for (comp in c("all", "conditional", "zi")) {
    expected <- model_parameters(m, component = comp, effects = "fixed")
    if (comp == "all") {
      expected <- expected[expected$Component != "dispersion", ]
    }
    set.seed(123)
    out <- model_parameters(
      m,
      bootstrap = TRUE,
      iterations = 5,
      component = comp,
      effects = "fixed"
    )
    expect_identical(out$Parameter, expected$Parameter)
    expect_identical(out$Component, expected$Component)
  }
  printed <- evaluate_promise(print(out))
  expect_match(paste(printed$messages, collapse = " "), "bootstrap", fixed = TRUE)
  expect_error(
    model_parameters(m, bootstrap = TRUE, iterations = 5, component = "dispersion"),
    "Bootstrapping\\s+does\\s+not\\s+return\\s+dispersion\\s+parameters"
  )

  m <- glmmTMB::glmmTMB(count ~ mined + (1 | site), family = poisson, data = Salamanders)
  set.seed(123)
  out <- model_parameters(m, bootstrap = TRUE, iterations = 5, effects = "fixed")
  expect_identical(out$Parameter, c("(Intercept)", "minedno"))
})
