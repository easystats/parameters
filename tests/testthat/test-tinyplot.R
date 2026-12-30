test_that("tinyplot.parameters_model works", {
  skip_if_not_installed("tinyplot", minimum_version = "0.8.0")

  model <- lm(mpg ~ wt + cyl + gear, data = mtcars)
  result <- model_parameters(model)

  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())
  expect_no_error(tinyplot::tinyplot(result))
  expect_no_error(tinyplot::tinyplot(result, sort = TRUE, zero = FALSE, flip = FALSE))
  out <- withVisible(tinyplot::tinyplot(result))
  expect_false(out$visible)
  expect_identical(out$value, result)
})

## FIXME: test fails.
# Error in `par(plt = plt, usr = usr, xaxp = p[["xaxp"]], yaxp = p[["yaxp"]])`: invalid value specified for graphical parameter "yaxp"

# test_that("tinyplot.parameters_model keeps random effects of mixed models", {
#   skip_if_not_installed("tinyplot", minimum_version = "0.8.0")
#   skip_if_not_installed("lme4")

#   grDevices::pdf(NULL)
#   on.exit(grDevices::dev.off())

#   data("sleepstudy", package = "lme4")
#   model <- lme4::lmer(Reaction ~ Days + (1 | Subject), data = sleepstudy)
#   result <- model_parameters(model)

#   # random effects have no standard errors, but they are no longer filtered
#   # out - they are passed through to the plot, without any message
#   expect_true(any(is.na(as.data.frame(result)$SE)))
#   expect_no_message(tinyplot::tinyplot(result))
#   expect_no_error(tinyplot::tinyplot(result))
# })

# capture what a method hands to `tinyplot()`. `ymin`/`ymax` arrive as bare
# symbols and `draw` as an expression: none of them may be forced here, just as
# the real `tinyplot()` leaves them unevaluated
.grab_tinyplot_args <- function(method, ...) {
  captured <- NULL
  with_mocked_bindings(
    method(...),
    tinyplot = function(
      x,
      data,
      facet = NULL,
      ymin,
      ymax,
      draw = NULL,
      facet.args = NULL,
      theme = NULL,
      cex = NULL,
      lwd = NULL,
      ...
    ) {
      captured <<- list(
        data = data,
        facet = facet,
        facet.args = facet.args,
        theme = theme,
        cex = cex,
        lwd = lwd
      )
      invisible(NULL)
    },
    .package = "tinyplot"
  )
  captured
}


test_that("tinyplot methods use the easystats theme by default", {
  skip_if_not_installed("tinyplot", minimum_version = "0.8.0")

  mp <- model_parameters(lm(mpg ~ wt + drat, data = mtcars))
  grab <- function(...) .grab_tinyplot_args(tinyplot.parameters_model, ...)

  expect_identical(grab(mp)$theme, "easystats")
  expect_true("easystats" %in% tinyplot::tinytheme_list())
  # an explicit theme wins
  expect_identical(grab(mp, theme = "classic")$theme, "classic")
  # a global theme is respected, and left alone so that any tweaks survive
  tinyplot::tinytheme("clean", facet.bg = "gray90")
  on.exit(tinyplot::tinytheme(), add = TRUE)
  expect_null(grab(mp)$theme)
  # size arguments need a theme to carry them, which keeps those tweaks too
  theme <- grab(mp, size_axis_text = 2)$theme
  expect_identical(theme$theme, "clean")
  expect_identical(theme$facet.bg, "gray90")
  expect_identical(theme$cex.axis, 2)
  tinyplot::tinytheme()

  model <- lm(mpg ~ wt + drat, data = mtcars)
  sim <- simulate_parameters(model)
  captured <- .grab_tinyplot_args(tinyplot.parameters_simulate, sim, data = model)
  expect_identical(captured$theme, "easystats")
})


test_that("tinyplot.parameters_model size arguments work with themes and aliases", {
  skip_if_not_installed("tinyplot", minimum_version = "0.8.0")

  mp <- model_parameters(lm(mpg ~ wt + drat, data = mtcars))
  grab <- function(...) .grab_tinyplot_args(tinyplot.parameters_model, ...)

  # text sizes are layered on top of the theme, whichever it is (#1254)
  expect_identical(
    grab(mp, size_axis_text = 2, size_title = 3)$theme,
    list(theme = "easystats", cex.main = 3, cex.axis = 2)
  )
  expect_identical(
    grab(mp, size_axis_title = 2, theme = "classic")$theme,
    list(theme = "classic", cex.lab = 2)
  )
  expect_identical(
    grab(mp, size_axis_text = 2, theme = list(theme = "clean", cex.axis = 1))$theme,
    list(theme = "clean", cex.axis = 2)
  )

  # size_point and size_line are aliases for cex and lwd
  captured <- grab(mp, size_point = 3, size_line = 2)
  expect_identical(captured$cex, 3)
  expect_identical(captured$lwd, 2)
  # ...but the tinyplot argument wins, with a message
  expect_message(captured <- grab(mp, size_point = 3, cex = 0.5), "Using `cex`")
  expect_identical(captured$cex, 0.5)
  # and text sizes are unaffected by `cex` (#1254)
  expect_message(
    captured <- grab(mp, size_axis_text = 2, size_point = 3, cex = 0.5),
    "Using `cex`"
  )
  expect_identical(captured$theme, list(theme = "easystats", cex.axis = 2))
})


test_that("tinyplot.parameters_model gives variance components their own facet", {
  skip_if_not_installed("tinyplot", minimum_version = "0.8.0")
  skip_if_not_installed("lme4")
  skip_if_not_installed("glmmTMB")

  grab <- function(...) .grab_tinyplot_args(tinyplot.parameters_model, ...)

  # only `Effects` varies here - there is no `Component` column at all - so the
  # facets are stacked in one column rather than gridded
  data("sleepstudy", package = "lme4")
  model <- lme4::lmer(Reaction ~ Days + (1 | Subject), data = sleepstudy)
  captured <- grab(model_parameters(model))
  expect_equal(deparse(captured$facet), "~Effects")
  expect_equal(
    captured$facet.args,
    list(free = TRUE, drop = TRUE, drop.levels = TRUE, ncol = 1)
  )
  expect_equal(levels(captured$data$Effects), c("Fixed Effects", "Random Effects"))

  # both vary, so the facets are gridded: effects down the side, components
  # across the top. note that "random" x "zero_inflated" never occurs, so the
  # grid necessarily has an empty cell
  data("Salamanders", package = "glmmTMB")
  model <- glmmTMB::glmmTMB(
    count ~ spp + mined + (1 | site),
    ziformula = ~mined,
    family = poisson(),
    data = Salamanders
  )
  result <- model_parameters(model)
  captured <- grab(result)
  expect_equal(deparse(captured$facet), "Effects ~ Component")
  # `ncol` would fight the grid layout, so it is not set
  expect_equal(captured$facet.args, list(free = TRUE, drop = TRUE, drop.levels = TRUE))
  expect_equal(levels(captured$data$Effects), c("Fixed Effects", "Random Effects"))
  expect_equal(levels(captured$data$Component), c("Conditional", "Zero-Inflated"))

  # subsetting happens first, so a column left with a single level drops out of
  # the facet spec and the grid collapses back to a stack
  captured <- grab(result, component = "conditional")
  expect_equal(deparse(captured$facet), "~Effects")
  captured <- grab(result, effects = "fixed")
  expect_equal(deparse(captured$facet), "~Component")

  # nothing left to group by, so no facetting at all
  captured <- grab(result, effects = "fixed", component = "conditional")
  expect_null(captured$facet)
  captured <- grab(model_parameters(lm(mpg ~ wt, data = mtcars)))
  expect_null(captured$facet)

  # user-supplied `facet.args` are merged over the defaults, not replaced, so
  # `drop` survives unless it is the thing being overridden
  captured <- grab(result, facet.args = list(bg = "white"))
  expect_equal(
    captured$facet.args,
    list(free = TRUE, drop = TRUE, drop.levels = TRUE, bg = "white")
  )
  captured <- grab(result, facet.args = list(drop = FALSE))
  expect_equal(captured$facet.args, list(free = TRUE, drop = FALSE, drop.levels = TRUE))
})


test_that("tinyplot.parameters_model subsets on effects and components", {
  skip_if_not_installed("tinyplot", minimum_version = "0.8.0")
  skip_if_not_installed("glmmTMB")

  grab <- function(...) .grab_tinyplot_args(tinyplot.parameters_model, ...)

  data("Salamanders", package = "glmmTMB")
  model <- glmmTMB::glmmTMB(
    count ~ spp + mined + (1 | site),
    ziformula = ~mined,
    family = poisson(),
    data = Salamanders
  )
  result <- model_parameters(model)

  # 8 fixed effects once the two intercepts are dropped, plus one variance
  # component. `effects` and `component` cut that down independently
  expect_equal(nrow(grab(result)$data), 9L)
  expect_equal(nrow(grab(result, effects = "fixed")$data), 8L)
  expect_equal(nrow(grab(result, effects = "random")$data), 1L)
  expect_equal(nrow(grab(result, component = "zero_inflated")$data), 1L)
  expect_equal(nrow(grab(result, effects = "fixed", component = "conditional")$data), 7L)

  # an unmatched level is an error that names the levels on offer, rather than an
  # empty plot or a silently ignored argument
  expect_error(grab(result, effects = "nope"), regexp = "`effects` must be one of")
  expect_error(grab(result, component = "nope"), regexp = "zero_inflated")

  # a model without the column is unaffected, so `effects` is harmless
  expect_no_error(grab(model_parameters(lm(mpg ~ wt, data = mtcars)), effects = "fixed"))
})


test_that("tinyplot.parameters_model only disambiguates labels within a facet", {
  skip_if_not_installed("tinyplot", minimum_version = "0.8.0")
  skip_if_not_installed("lme4")
  skip_if_not_installed("glmmTMB")

  grab <- function(...) {
    as.character(.grab_tinyplot_args(tinyplot.parameters_model, ...)$data$Parameter)
  }

  # "(Intercept)" and "mined [no]" each occur in both the conditional and the
  # zero-inflated component. the facets separate them, so the labels must be
  # left alone - a numeric suffix here would invent a distinction
  data("Salamanders", package = "glmmTMB")
  model <- glmmTMB::glmmTMB(
    count ~ spp + mined + (1 | site),
    ziformula = ~mined,
    family = poisson(),
    data = Salamanders
  )
  labels <- grab(model_parameters(model), show_intercept = TRUE)
  expect_equal(sum(labels == "(Intercept)"), 2L)
  expect_equal(sum(labels == "mined [no]"), 2L)
  expect_false(any(grepl(" [0-9]+$", labels)))

  # two grouping factors give two "SD (Intercept)" rows in the *same* facet,
  # which would overplot. `Group` tells them apart, so it earns a place in the
  # label rather than falling back on a bare suffix
  data("Penicillin", package = "lme4")
  model <- lme4::lmer(diameter ~ 1 + (1 | plate) + (1 | sample), data = Penicillin)
  labels <- grab(model_parameters(model), show_intercept = TRUE)
  expect_setequal(
    labels,
    c(
      "(Intercept)",
      "SD (Intercept) (plate)",
      "SD (Intercept) (sample)",
      "SD (Observations)"
    )
  )
})


test_that("tinyplot.parameters_model facets over components", {
  skip_if_not_installed("tinyplot", minimum_version = "0.8.0")
  skip_if_not_installed("MASS")

  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())

  data("housing", package = "MASS")
  model <- MASS::polr(
    Sat ~ Infl + Type + Cont,
    weights = Freq,
    data = housing,
    Hess = TRUE
  )
  result <- model_parameters(model)
  expect_setequal(as.data.frame(result)$Component, c("alpha", "beta"))

  # multiple components are faceted, not dropped, so no message is emitted
  expect_no_message(tinyplot::tinyplot(result))
  expect_no_error(tinyplot::tinyplot(result))

  # `component` restricts the plot to a single component, instead of faceting
  expect_no_error(tinyplot::tinyplot(result, component = "beta"))
  expect_no_error(tinyplot::tinyplot(result, component = "alpha"))
})


test_that("tinyplot.parameters_model facets over zero-inflation components", {
  skip_if_not_installed("tinyplot", minimum_version = "0.8.0")
  skip_if_not_installed("pscl")

  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())

  data("bioChemists", package = "pscl")
  model <- pscl::zeroinfl(art ~ fem + mar | kid5, data = bioChemists)
  result <- model_parameters(model)
  expect_no_message(tinyplot::tinyplot(result))
  expect_no_error(tinyplot::tinyplot(result))
  expect_no_error(tinyplot::tinyplot(result, component = "conditional"))

  # there is no `Effects` column here, so the components stack instead of gridding
  captured <- .grab_tinyplot_args(tinyplot.parameters_model, result)
  expect_equal(deparse(captured$facet), "~Component")
  expect_equal(levels(captured$data$Component), c("Conditional", "Zero-Inflated"))
})


test_that("tinyplot.parameters_model show_intercept works", {
  skip_if_not_installed("tinyplot", minimum_version = "0.8.0")

  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())

  model <- lm(mpg ~ wt + cyl, data = mtcars)
  result <- model_parameters(model)
  expect_true("(Intercept)" %in% as.data.frame(result)$Parameter)
  # the intercept is dropped by default, but can be requested
  expect_no_error(tinyplot::tinyplot(result))
  expect_no_error(tinyplot::tinyplot(result, show_intercept = TRUE))
})


test_that("tinyplot.parameters_model handles exponentiated coefficients", {
  skip_if_not_installed("tinyplot", minimum_version = "0.8.0")

  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())

  model <- glm(am ~ wt + hp, data = mtcars, family = "binomial")
  result <- model_parameters(model, exponentiate = TRUE)
  # the reference line moves to one, and the axis is labelled accordingly
  expect_true(isTRUE(attr(result, "exponentiate")))
  expect_identical(attr(result, "coefficient_name"), "Odds Ratio")
  expect_no_error(tinyplot::tinyplot(result))
  expect_no_error(tinyplot::tinyplot(result, zero = FALSE))
})


test_that("tinyplot.parameters_model handles special models", {
  skip_if_not_installed("tinyplot", minimum_version = "0.8.0")
  skip_if_not_installed("nnet")
  skip_if_not_installed("MASS")

  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())

  # multinomial models have duplicated parameter names across response levels
  model <- nnet::multinom(Species ~ Sepal.Width, data = iris, trace = FALSE)
  result <- model_parameters(model)
  expect_no_error(tinyplot::tinyplot(result))

  # ordinal models have components, but no conditional component
  model <- MASS::polr(Species ~ Sepal.Width, data = iris, Hess = TRUE)
  result <- model_parameters(model)
  expect_no_error(tinyplot::tinyplot(result))
})


test_that("tinyplot.parameters_model ignores reserved arguments", {
  skip_if_not_installed("tinyplot", minimum_version = "0.8.0")

  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())

  model <- lm(mpg ~ wt + cyl, data = mtcars)
  result <- model_parameters(model)
  expect_message(tinyplot::tinyplot(result, ymin = 1), regexp = "were ignored")
  expect_message(tinyplot::tinyplot(result, data = mtcars), regexp = "were ignored")
})


test_that("tinyplot.parameters_model errors on unplottable objects", {
  skip_if_not_installed("tinyplot", minimum_version = "0.8.0")

  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())

  model <- lm(mpg ~ wt + cyl, data = mtcars)
  result <- model_parameters(model)

  # required columns are missing
  broken <- as.data.frame(result)
  broken$CI_low <- NULL
  class(broken) <- class(result)
  expect_error(tinyplot::tinyplot(broken), regexp = "columns are missing")

  # no non-missing coefficients are left to plot
  empty <- result
  empty$Coefficient <- NA_real_
  expect_error(tinyplot::tinyplot(empty), regexp = "coefficient or confidence interval")
})


test_that("tinyplot.parameters_simulate works", {
  skip_if_not_installed("tinyplot", minimum_version = "0.8.0")

  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())

  set.seed(123)
  sim_model <- lm(mpg ~ wt + drat + factor(am), data = mtcars)
  result <- simulate_parameters(sim_model)

  expect_no_error(tinyplot::tinyplot(result))
  out <- withVisible(tinyplot::tinyplot(result))
  expect_false(out$visible)
  expect_identical(out$value, result)
})


test_that("tinyplot.parameters_simulate supports all plot types", {
  skip_if_not_installed("tinyplot", minimum_version = "0.8.0")

  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())

  set.seed(123)
  sim_model <- lm(mpg ~ wt + drat, data = mtcars)
  result <- simulate_parameters(sim_model)

  for (plot_type in c("density", "ridge", "violin", "boxplot", "jitter", "sina")) {
    expect_no_error(tinyplot::tinyplot(result, type = plot_type))
  }

  # the functional equivalents of the type strings are also accepted
  expect_no_error(tinyplot::tinyplot(result, type = tinyplot::type_density()))
  expect_no_error(tinyplot::tinyplot(result, type = tinyplot::type_ridge(scale = 1)))
  expect_no_error(tinyplot::tinyplot(result, type = tinyplot::type_sina()))
})


test_that("tinyplot.parameters_simulate puts the first parameter on top", {
  skip_if_not_installed("tinyplot", minimum_version = "0.8.0")

  sim_model <- lm(mpg ~ wt + drat, data = mtcars)
  result <- simulate_parameters(sim_model)
  grab <- function(...) {
    .grab_tinyplot_args(tinyplot.parameters_simulate, result, data = sim_model, ...)
  }

  # parameters on the horizontal axis keep model order, left to right
  expect_identical(levels(grab(type = "sina")$data$Parameter), c("wt", "drat"))
  # on the vertical axis, they are reversed so that the first one is on top
  expect_identical(levels(grab(type = "ridge")$data$Parameter), c("drat", "wt"))
  for (plot_type in c("violin", "boxplot", "jitter", "sina")) {
    expect_identical(
      levels(grab(type = plot_type, flip = TRUE)$data$Parameter),
      c("drat", "wt")
    )
  }
})


test_that("tinyplot.parameters_simulate arguments work", {
  skip_if_not_installed("tinyplot", minimum_version = "0.8.0")

  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())

  set.seed(123)
  sim_model <- lm(mpg ~ wt + drat, data = mtcars)
  result <- simulate_parameters(sim_model)

  expect_no_error(tinyplot::tinyplot(result, zero = TRUE))
  expect_no_error(tinyplot::tinyplot(result, show_intercept = TRUE))
  # the reference line is drawn on the other axis for flipped interval types
  expect_no_error(tinyplot::tinyplot(result, zero = TRUE, type = "violin", flip = TRUE))

  # the model can be passed explicitly, instead of being looked up
  expect_no_error(tinyplot::tinyplot(result, data = sim_model))

  # axis limits and labels can be set explicitly. the estimate is on the y-axis
  # for violin/boxplot/jitter/sina, but on the x-axis for density/ridge
  expect_no_error(tinyplot::tinyplot(
    result,
    type = "violin",
    ylim = c(-10, 10),
    ylab = "Effect"
  ))
  expect_no_error(tinyplot::tinyplot(
    result,
    type = "ridge",
    xlim = c(-10, 10),
    xlab = "Effect"
  ))
  expect_no_error(tinyplot::tinyplot(result, xlab = NA, ylab = NA))

  # reserved arguments are ignored, with a message
  expect_message(tinyplot::tinyplot(result, ymin = 1), regexp = "were ignored")
  expect_message(tinyplot::tinyplot(result, facet = ~Parameter), regexp = "were ignored")
})


test_that("tinyplot.parameters_simulate extends the estimate axis to zero", {
  skip_if_not_installed("tinyplot", minimum_version = "0.8.0")

  set.seed(123)
  # scaled up so every simulated draw is far from zero, and `zero = TRUE` has
  # to widen the axis to cover it
  d <- transform(mtcars, big = mpg * 100)
  sim_model <- lm(big ~ wt, data = d)
  result <- simulate_parameters(sim_model)

  usr <- function(...) {
    grDevices::pdf(NULL)
    on.exit(grDevices::dev.off())
    tinyplot::tinyplot(result, ...)
    graphics::par("usr")
  }

  # limits are set in formula space, before tinyplot applies `flip`, so the
  # estimate axis is the y-axis for violins but the x-axis for ridges
  expect_lt(usr(type = "violin")[4], 0)
  expect_gte(usr(type = "violin", zero = TRUE)[4], 0)
  expect_lt(usr(type = "ridge")[2], 0)
  expect_gte(usr(type = "ridge", zero = TRUE)[2], 0)
})


test_that("tinyplot.parameters_simulate errors when the model does not match", {
  skip_if_not_installed("tinyplot", minimum_version = "0.8.0")

  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())

  set.seed(123)
  sim_model <- lm(mpg ~ wt + drat, data = mtcars)
  result <- simulate_parameters(sim_model)

  # a model with different parameters cannot supply the draws, whether or not
  # it has the same number of them
  other_model <- lm(mpg ~ cyl, data = mtcars)
  expect_error(
    tinyplot::tinyplot(result, data = other_model),
    regexp = "does not match this object"
  )
  other_model <- lm(mpg ~ cyl + gear, data = mtcars)
  expect_error(
    tinyplot::tinyplot(result, data = other_model),
    regexp = "does not match this object"
  )
})


test_that("tinyplot.parameters_simulate handles multivariate models", {
  skip_if_not_installed("tinyplot", minimum_version = "0.8.0")

  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())

  # the draws of an mlm append the response to the parameter names
  set.seed(123)
  sim_model <- lm(cbind(mpg, hp) ~ wt, data = mtcars)
  result <- simulate_parameters(sim_model)
  expect_no_error(tinyplot::tinyplot(result))
})


test_that("tinyplot.parameters_simulate handles multiple components", {
  skip_if_not_installed("tinyplot", minimum_version = "0.8.0")
  skip_if_not_installed("glmmTMB")

  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())

  data("Salamanders", package = "glmmTMB")
  set.seed(123)
  sim_model <- glmmTMB::glmmTMB(
    count ~ spp + mined + (1 | site),
    ziformula = ~mined,
    family = poisson(),
    data = Salamanders
  )
  result <- simulate_parameters(sim_model)

  # zero-inflation parameters keep their suffix, so they stay distinguishable
  expect_true(any(grepl("_zi$", as.data.frame(result)$Parameter)))
  expect_no_error(tinyplot::tinyplot(result))
  expect_no_error(tinyplot::tinyplot(result, component = "zero_inflated"))

  # simulating only some components still works: the re-simulated draws then
  # include the other components, too, which are matched away by name
  result_cond <- simulate_parameters(sim_model, component = "conditional")
  expect_no_error(tinyplot::tinyplot(result_cond))

  # the suffix must not hide the intercept from `show_intercept`: both
  # "(Intercept)" and "(Intercept)_zi" are dropped by default, and kept on request
  grab <- function(...) {
    captured <- NULL
    with_mocked_bindings(
      tinyplot.parameters_simulate(...),
      tinyplot = function(x, data, facet, ymin, ymax, ...) {
        captured <<- data
        invisible(NULL)
      },
      .package = "tinyplot"
    )
    unique(as.character(captured$Parameter))
  }
  expect_false(any(grepl("Intercept", grab(result))))
  expect_setequal(
    grep("Intercept", grab(result, show_intercept = TRUE), value = TRUE),
    c("(Intercept)", "(Intercept)_zi")
  )
})


test_that("tinyplot.parameters_simulate handles multinomial models", {
  skip_if_not_installed("tinyplot", minimum_version = "0.8.0")
  skip_if_not_installed("nnet")

  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())

  set.seed(123)
  sim_model <- nnet::multinom(Species ~ Sepal.Width, data = iris, trace = FALSE)
  result <- simulate_parameters(sim_model)
  expect_no_error(tinyplot::tinyplot(result))
})


test_that("tinyplot.parameters_model snapshots", {
  skip_on_cran()
  skip_on_ci()
  skip_if_not_installed("tinyplot", minimum_version = "0.8.0")
  skip_if_not_installed("vdiffr")

  model <- lm(mpg ~ wt + cyl + gear, data = mtcars)
  result <- model_parameters(model)
  vdiffr::expect_doppelganger(
    "tinyplot-forest 1",
    function() tinyplot::tinyplot(result),
    variant = snapshot_variant()
  )
  vdiffr::expect_doppelganger(
    "tinyplot-forest 2",
    function() {
      tinyplot::tinyplot(result, sort = TRUE)
    },
    variant = snapshot_variant()
  )

  model <- glm(am ~ wt + hp, data = mtcars, family = "binomial")
  result <- model_parameters(model, exponentiate = TRUE)
  vdiffr::expect_doppelganger(
    "tinyplot-forest exponentiated",
    function() {
      tinyplot::tinyplot(result)
    },
    variant = snapshot_variant()
  )
})


test_that("tinyplot.parameters_model snapshots for multiple components", {
  skip_on_cran()
  skip_on_ci()
  skip_if_not_installed("tinyplot", minimum_version = "0.8.0")
  skip_if_not_installed("vdiffr")
  skip_if_not_installed("MASS")

  data("housing", package = "MASS")
  result <- model_parameters(MASS::polr(
    Sat ~ Infl + Type + Cont,
    weights = Freq,
    data = housing,
    Hess = TRUE
  ))
  vdiffr::expect_doppelganger(
    "tinyplot-forest facets",
    function() tinyplot::tinyplot(result),
    variant = snapshot_variant()
  )
})
