#' @title Forest plot of model parameters using `tinyplot`
#' @name tinyplot.parameters_model
#'
#' @description Draws a forest plot (coefficients as points, confidence
#' intervals as ranges) from a `parameters_model` object, using the
#' lightweight base-graphics package `tinyplot` instead of `ggplot2` (via the
#' `see` package). The method is registered for [`tinyplot::tinyplot()`] and its
#' shorthand alias `tinyplot::plt()`.
#'
#' @param x An object returned by [`model_parameters()`].
#' @param type String denoting the plot type. Only `"pointrange"` (default) or
#' `"errorbar"` are supported.
#' @param flip Logical, if `TRUE` (default), coefficients are plotted
#' horizontally, with parameter names on the vertical axis.
#' @param zero Logical, if `TRUE` (default), a dotted reference line is drawn
#' at zero (resp. at one for exponentiated coefficients), and the estimate
#' axis is extended to include that value.
#' @param sort Logical, if `TRUE`, coefficients are sorted by size, largest
#' on top. If `FALSE` (default), parameters appear in model order.
#' @param show_intercept Should the intercept be shown? (default: `FALSE`)
#' @param component,effects Character strings restricting the plot to a subset
#' of the parameters: `component` names a model component, e.g. `"conditional"`
#' or `"zero_inflated"`, and `effects` is either `"fixed"` or `"random"` for a
#' mixed model. Both default to `NULL`, which keeps everything and instead
#' facets over whichever of the two varies. (Tip: coerce your `parameters_model`
#' object to a [`data.frame`] to view the available subsets.) See Examples.
#' @param xlim,ylim the axes limits of the plot.  Defaults to the range of input
#' coefficients, inclusive of zero (if set above). Recall that the axes will
#' appear swapped by default, unless the user overrides with `flip = FALSE`
#' above.
#' @param xlab,ylab the title labels for axes. Set to `NA` to remove. Again,
#' recall that the axes will appear flipped by default (above).
#' @param size_point,size_line Aliases for the `cex` (point size) and `lwd`
#' (line width) arguments of [`tinyplot::tinyplot()`], kept for consistency with
#' the *see* plotting methods. If both an alias and its `tinyplot` equivalent
#' are supplied, the latter takes precedence (with a message).
#' @param size_title,size_axis_title,size_axis_text Text size multipliers for
#' the plot title, axis titles and axis (tick) labels, respectively. These are
#' passed on as the `cex.main`, `cex.lab` and `cex.axis` parameters of the plot
#' `theme` (see below), so they apply on top of whichever theme is in use.
#' @param theme A [`tinyplot::tinytheme()`] name or list. Defaults to the
#' `"easystats"` theme, unless a global theme has already been set via
#' `tinytheme()`, in which case that one is respected. Use `theme = "default"` to
#' opt out of any theming. See Details.
#' @param ... Other arguments passed to [`tinyplot::tinyplot()`] such as
#' `palette`, `main`, etc. Note that the `data`, `ymin`, `ymax` and `facet`
#' arguments are reserved by this method and will be ignored (with a message)
#' if supplied.
#'
#' @details Coefficients are drawn as a point with a range, so rows that have no
#' confidence interval bounds cannot be drawn and are silently dropped by
#' `tinyplot`. Note that it is the interval that matters here, not the standard
#' error: a row with a missing `SE` but a valid interval is still plotted. In
#' practice this affects the variance components of mixed models, which *lme4*
#' and *nlme* report without an interval. Packages that do supply one, such as
#' *glmmTMB*, keep those rows.
#'
#' Models with several components, or with both fixed and random effects, are
#' faceted, so that a variance component is never drawn on the same axis as a
#' coefficient. When both vary the facets are laid out as a grid, with the
#' effects down the side and the components across the top; otherwise they are
#' stacked in a single column. Each panel is scaled independently and only lists
#' its own parameters, and the strip labels use the same wording as the
#' equivalent *see* plot. Use `component` and
#' `effects` to restrict the plot to a single panel's worth of parameters
#' instead.
#'
#' @section Theme:
#' Loading *parameters* registers a dedicated `"easystats"`
#' [`tinyplot::tinytheme()`], which mimics `see::theme_modern()` (L-shaped axes
#' with small tick marks, bold facet titles, and the *see* colour palette). It is
#' used by default by the `tinyplot()` methods of this package. It can also be
#' set globally for all plots, i.e. `tinytheme("easystats")`, or tweaked
#' further, e.g. `tinytheme("easystats", cex.axis = 1.2)`.
#'
#' This method requires *tinyplot* version 0.8.0 or later.
#'
#' @return The input `x`, invisibly. The function is called for its side
#' effect of drawing a plot.
#'
#' @seealso The `plot` method for `parameters_model` objects, provided by the
#' *see* package, for `ggplot2` based plots.
#'
#' @examplesIf insight::check_if_installed("tinyplot", minimum_version = "0.8.0", quietly = TRUE)
#' \donttest{
#' library(tinyplot)
#' data(mtcars)
#'
#' mod_lm <- lm(mpg ~ wt + drat + factor(am) + factor(vs), data = mtcars)
#' res_lm <- model_parameters(mod_lm)
#' plt(res_lm)
#' plt(res_lm, sort = TRUE)
#' plt(res_lm, flip = FALSE)
#'
#' # you can also pass other tinyplot args; e.g. a dictionary for renaming
#' # label names via x/yaxl, a main title, etc.
#' dict <- c(
#'   wt = "Weight", drat = "Rear axle ratio",
#'   `am [1]` = "Automatic", `vs [1]` = "V-shaped"
#' )
#' plt(
#'   res_lm,
#'   xaxl = dict,
#'   xlab = NA,
#'   main = "Effect on fuel efficiency (Miles per Gallon)",
#'   sub = "Brought to you by parameters and tinyplot"
#' )
#'
#' # exponentiated coefficients place the reference line at 1
#' mod_logit <- glm(am ~ disp + hp, data = mtcars, family = "binomial")
#' res_logit <- model_parameters(mod_logit, exponentiate = TRUE)
#' plt(res_logit)
#'
#' # example of a model with multiple components
#' if (require(MASS)) {
#'   data("housing", package = "MASS")
#'   mod_polr <- polr(Sat ~ Infl + Type + Cont, weights = Freq, data = housing)
#'   res_polr <- model_parameters(mod_polr)
#'   plt(res_polr)
#'   plt(res_polr, component = "beta")
#' }
#'
#' # the "easystats" theme is used by default; pass any other theme instead, or
#' # set one globally via tinytheme()
#' plt(res_lm, theme = "float")
#' plt(res_lm, theme = "web")
#'
#' # text and point sizes can be adjusted on top of any theme
#' plt(res_lm, size_axis_text = 1.2, size_point = 1.5, theme = "clean2")
#' }
#' @exportS3Method tinyplot::tinyplot
tinyplot.parameters_model <- function(
  x,
  type = "pointrange",
  flip = TRUE,
  zero = TRUE,
  sort = FALSE,
  show_intercept = FALSE,
  component = NULL,
  effects = NULL,
  xlim = NULL,
  ylim = NULL,
  xlab = NULL,
  ylab = NULL,
  size_title = NULL,
  size_axis_title = NULL,
  size_axis_text = NULL,
  size_point = NULL,
  size_line = NULL,
  theme = NULL,
  ...
) {
  insight::check_if_installed("tinyplot", minimum_version = "0.8.0")

  out <- as.data.frame(x)
  type <- insight::validate_argument(type, c("pointrange", "errorbar"))
  dots <- list(...)

  # `size_point`/`size_line` are aliases for `cex`/`lwd`; the text sizes are
  # folded into the theme, so that they survive any theme the user picks
  dots <- .tinyplot_alias(dots, cex = size_point, lwd = size_line)
  theme <- .tinyplot_theme(
    theme,
    cex.main = size_title,
    cex.lab = size_axis_title,
    cex.axis = size_axis_text
  )

  # these arguments are fixed by this method, remove them from dots
  reserved <- intersect(c("data", "ymin", "ymax", "facet"), names(dots))
  if (length(reserved)) {
    dots[reserved] <- NULL
    insight::format_alert(paste0(
      "Following arguments are set by this method and were ignored: ",
      toString(paste0("`", reserved, "`")),
      "."
    ))
  }
  # drop intercept unless user requested
  if (isFALSE(show_intercept)) {
    out <- out[out$Parameter != "(Intercept)", , drop = FALSE]
  }
  # subset before working out what to facet on: filtering can collapse a grouping
  # column to a single level, which then no longer earns a facet of its own
  out <- .tinyplot_subset(out, Component = component, Effects = effects)

  # facet on whichever grouping columns still vary. variance components are a
  # different kind of quantity from the coefficients, so `Effects` earns its own
  # panel rather than sharing the conditional one. when both vary we lay them out
  # as a grid, which reads better than stacking the combinations and keeps each
  # label on its own strip.
  facet <- NULL
  facet_by <- intersect(c("Effects", "Component"), colnames(out))
  facet_by <- Filter(function(i) length(unique(out[[i]])) > 1L, facet_by)
  if (length(facet_by)) {
    out <- .tinyplot_facet_labels(out, facet_by)
    # `drop` leaves out combinations that no parameter uses, e.g. the random
    # zero-inflated effects that no model has. `drop.levels` likewise keeps only
    # the parameters of each panel on its axis, rather than every parameter of
    # the model. `ncol` is meaningless for a grid, where the levels fix the
    # layout.
    facet_args <- list(free = TRUE, drop = TRUE, drop.levels = TRUE)
    facet <- switch(
      paste(facet_by, collapse = "+"),
      "Effects+Component" = Effects ~ Component,
      Effects = ~Effects,
      Component = ~Component
    )
    if (length(facet_by) == 1L) {
      facet_args$ncol <- 1
    }
    if (!is.null(dots[["facet.args"]])) {
      facet_args <- utils::modifyList(facet_args, dots[["facet.args"]])
    }
    dots[["facet.args"]] <- facet_args
  }

  required_columns <- c("Parameter", "Coefficient", "CI_low", "CI_high")
  missing_columns <- setdiff(required_columns, colnames(out))
  if (length(missing_columns)) {
    insight::format_error(paste0(
      "Cannot plot this object. The following columns are missing: ",
      toString(missing_columns),
      "."
    ))
  }
  if (all(is.na(out$Coefficient)) || all(is.na(out$CI_low)) || all(is.na(out$CI_high))) {
    insight::format_error(
      "Cannot plot this object. All coefficient or confidence interval values are missing."
    )
  }

  # human readable labels, one entry per row, keyed by the raw parameter name
  pretty_labels <- attr(x, "pretty_labels")
  matched <- match(out$Parameter, names(pretty_labels))
  out$Parameter[!is.na(matched)] <- pretty_labels[matched[!is.na(matched)]]

  # equal parameter names, e.g. for different response levels in multinomial
  # models, would overlap - disambiguate labels in that case
  if ("Response" %in% colnames(out) && length(unique(out$Response)) > 1L) {
    out$Parameter <- paste0(out$Parameter, " (", out$Response, ")")
  }
  # a label repeated *within* a panel would put two rows on the same categorical
  # position and overplot them. repeats across panels are already separated by
  # the facetting, so only look for duplicates inside each panel.
  panels <- if (length(facet_by)) {
    do.call(paste, c(lapply(facet_by, function(i) as.character(out[[i]])), sep = "\r"))
  } else {
    rep("", nrow(out))
  }
  keys <- paste(panels, out$Parameter)
  repeated <- keys %in% keys[duplicated(keys)]
  # `Group` is what tells the variance components of a model with several
  # grouping factors apart, so it makes a better label than a bare suffix
  if (any(repeated) && "Group" %in% colnames(out)) {
    grouped <- repeated & !is.na(out$Group) & nzchar(out$Group)
    out$Parameter[grouped] <- paste0(
      out$Parameter[grouped],
      " (",
      out$Group[grouped],
      ")"
    )
    keys <- paste(panels, out$Parameter)
  }
  # last resort for anything still ambiguous: a numeric suffix, per panel
  if (anyDuplicated(keys)) {
    out$Parameter <- unsplit(
      lapply(split(out$Parameter, panels), make.unique, sep = " "),
      panels
    )
  }

  # for interval types, tinyplot places categories in row order. sort rows if
  # requested. when flipped, the first row lands at the bottom, so reverse the
  # categorical axis to put the first parameter on top (only meaningful when
  # flipped; a vertical plot keeps model order left to right).
  if (isTRUE(sort)) {
    out <- out[order(out$Coefficient, decreasing = TRUE), , drop = FALSE]
  }
  if (isTRUE(flip) && is.null(xlim)) {
    xlim <- "rev"
  }
  out$Parameter <- factor(out$Parameter, levels = unique(out$Parameter))

  # make sure the reference value is covered by the estimate axis
  if (isTRUE(zero)) {
    # exponentiated coefficients (odds ratios etc.) have their null value at 1.
    # "nongaussian" only exponentiates when the model is not linear
    exponentiate <- attr(x, "exponentiate")
    is_exponentiated <- isTRUE(exponentiate) ||
      (identical(exponentiate, "nongaussian") && !isTRUE(attr(x, "linear_model")))
    reference <- if (is_exponentiated) 1 else 0
    if (is.null(ylim)) {
      ylim <- reference
    }
    refline <- if (isTRUE(flip)) {
      substitute(graphics::abline(v = reference, lty = 3))
    } else {
      substitute(graphics::abline(h = reference, lty = 3))
    }
    if (is.null(dots[["draw"]])) {
      dots[["draw"]] <- refline
    }
  }

  # label the estimate axis by what the coefficients are ("Odds Ratio" etc.)
  if (is.null(ylab) && !is.null(attr(x, "coefficient_name"))) {
    ylab <- attr(x, "coefficient_name")
  }

  plot_args <- c(
    list(
      x = Coefficient ~ Parameter,
      facet = facet,
      data = out,
      type = type,
      flip = flip,
      ymin = as.symbol("CI_low"),
      ymax = as.symbol("CI_high"),
      xlim = xlim,
      ylim = ylim,
      xlab = xlab,
      ylab = ylab,
      theme = theme
    ),
    dots
  )
  do.call(tinyplot::tinyplot, plot_args)

  invisible(x)
}


#' @title Plot simulated model parameters using `tinyplot`
#' @name tinyplot.parameters_simulate
#'
#' @description Plots the distribution of simulated draws from model
#' coefficients, as returned by [`simulate_parameters()`], using the
#' lightweight base-graphics package `tinyplot` instead of `ggplot2`. The
#' method is registered for [`tinyplot::tinyplot()`] and its shorthand alias
#' `tinyplot::plt()`.
#'
#' @param x An object returned by [`simulate_parameters()`].
#' @param type The plot type. One of either:
#' - a character string, in which case, must be one of
#'   - `"density"` (default) draws the distribution of each parameter in its own
#'     facet.
#'   - `"ridge"` draws a ridgeline plot where each parameter distribution is
#'     displayed vertically along a shared x-axis density (also known as a joy
#'     plot).
#'   - `"violin"`, `"boxplot"`, `"jitter"`, `"sina"`, variations that all draw
#'     the parameter distributions along the y-axis, against the categorical
#'     parameter names on the x-axis. (`"sina"` is a jitter plot whose spread
#'     follows the density of the draws.)
#' - the _functional_ equivalents of the above plot types, e.g.
#'   [`tinyplot::type_density()`], [`tinyplot::type_ridge()`], etc. These forms
#'   are useful for (safely) passing type-specific customizations, e.g.
#'   `type = type_ridge(scale = 1)`, although they should also propagate if
#'   passed through `...`. See Examples.
#' @param data The model that was used to create `x`. Usually not needed:
#' the model is retrieved automatically from the environment in which
#' `simulate_parameters()` was called. Provide it explicitly if that fails,
#' e.g. when `x` was saved and reloaded in a new session.
#' @param zero Logical, if `TRUE`, a dotted reference line is drawn at zero and
#' the estimate axis is extended to include that value. Default is `FALSE.`
#' @param show_intercept Should the intercept be shown? (default: `FALSE`)
#' @param component Character indicating which component of the model should be
#' plotted. If `NULL` (default), all components are shown; their parameters stay
#' distinguishable via a suffix on the parameter name (e.g. `"_zi"`).
#' @param xlim,ylim the axes limits of the plot. The estimate axis defaults to
#' the range of the simulated draws, inclusive of zero (if `zero = TRUE`).
#' Note that the estimate is the x-axis for the `"density"` and `"ridge"` types,
#' but the y-axis for the `"violin"`, `"boxplot"`, `"jitter"` and `"sina"`
#' types.
#' @param xlab,ylab the title labels for axes. Set to `NA` to remove. The axis
#' holding the estimate is labelled by the coefficient type (e.g. `"Odds Ratio"`)
#' unless overridden here.
#' @inheritParams tinyplot.parameters_model
#' @param ... Other arguments passed to [`tinyplot::tinyplot()`], e.g.
#' `palette` or `main`. User-supplied `facet.args` are merged with the defaults set by
#' this method. Note that the `data`, `ymin`, `ymax` and `facet` arguments are
#' reserved by this method and will be ignored (with a message) if supplied.
#'
#' @details Since [`simulate_parameters()`] only returns summary statistics
#' (the centrality measure and its confidence interval), and not the underlying
#' draws, this method re-runs [`simulate_model()`] on the original model to
#' recover them. The original model is looked up from the `object_name`
#' attribute of `x`; pass it via `data` if it cannot be found.
#'
#' This method requires *tinyplot* version 0.8.0 or later. See
#' [`tinyplot.parameters_model()`] for the default `"easystats"` theme.
#'
#' @return The input `x`, invisibly. The function is called for its side
#' effect of drawing a plot.
#'
#' @seealso The `plot` method for `parameters_simulate` objects, provided by the
#' *see* package, for `ggplot2` based plots.
#'
#' @examplesIf insight::check_if_installed("tinyplot", minimum_version = "0.8.0", quietly = TRUE)
#' \donttest{
#' library(tinyplot)
#' data(mtcars)
#'
#' mod_lm <- lm(mpg ~ wt + drat + factor(am) + factor(vs), data = mtcars)
#' sim_lm <- simulate_parameters(mod_lm)
#' plt(sim_lm)
#' plt(sim_lm, zero = TRUE)
#'
#' # pass other types for alternative views, e.g. "ridge" for ridgelines.
#' # (note: recommended to combine with the dedicated "ridge(2)" theme)
#' plt(sim_lm, type = "ridge", theme = "ridge2")
#' # customize further, e.g. normalize densities to 1 and use a gradient fill
#' plt(
#'   sim_lm,
#'   type = type_ridge(scale = 1, joint.max = "by", gradient = TRUE),
#'   theme = "ridge2"
#' )
#'
#' # violin and sina plots are other alternatives
#' plt(sim_lm, type = "violin")
#' plt(sim_lm, type = "sina", alpha = 0.3)
#'
#' # fancy version, making use of additional tinyplot features via arg passing
#' plt(
#'   sim_lm,
#'   type = "violin",
#'   flip = TRUE,
#'   xaxl = c(
#'     "wt" = "Weight\n('000 lbs)",
#'     "drat" = "Rear axle\nratio",
#'     "factor(am)1" = "Automatic\ntransmission",
#'     "factor(vs)1" = "V-shaped\nengined"
#'   ),
#'   xlab = NA, ylab = NA,
#'   main = "Simulated parameter draws",
#'   sub = "Effect on fuel efficiency (Miles per Gallon)",
#'   cap = "Brought to you by parameters and tinyplot",
#'   theme = "socviz"
#' )
#' plt_add(type = 'jitter', cex = 0.5, alpha = 0.1)
#' }
#' @exportS3Method tinyplot::tinyplot
tinyplot.parameters_simulate <- function(
  x,
  type = "density",
  data = NULL,
  zero = FALSE,
  show_intercept = FALSE,
  component = NULL,
  xlim = NULL,
  ylim = NULL,
  xlab = NULL,
  ylab = NULL,
  theme = NULL,
  ...
) {
  insight::check_if_installed("tinyplot", minimum_version = "0.8.0")
  dots <- list(...)
  theme <- .tinyplot_theme(theme)

  # these arguments are fixed by this method, remove them from dots
  reserved <- intersect(c("data", "ymin", "ymax", "facet"), names(dots))
  if (length(reserved)) {
    dots[reserved] <- NULL
    insight::format_alert(paste0(
      "Following arguments are set by this method and were ignored: ",
      toString(paste0("`", reserved, "`")),
      "."
    ))
  }

  # `type` may be a string, or the return value of type_density()/type_ridge().
  # we need to know which of the two it is, because the two require different
  # formulas, and only the ridge type has a categorical (parameter) axis.
  if (inherits(type, "tinyplot_type")) {
    type_name <- type$name
  } else {
    type_name <- insight::validate_argument(
      tolower(type),
      c("density", "ridge", "violin", "boxplot", "jitter", "sina")
    )
    type <- type_name
  }
  is_ridge <- identical(type_name, "ridge")
  is_vioboxjit <- type_name %in% c("violin", "boxplot", "jitter", "sina")

  # which side of the plotting formula the estimate ends up on. `tinyplot`
  # interprets axis limits and labels in formula space and applies `flip` itself,
  # so this does not depend on `flip`.
  estimate_on_y <- is_vioboxjit

  # simulate_parameters() only keeps summary statistics, so re-run the
  # simulation on the original model to recover the draws
  model <- if (is.null(data)) .get_object(x) else data
  if (is.null(model)) {
    insight::format_error(
      "Could not retrieve the model used to create this object.",
      "Please provide it through the `data` argument."
    )
  }
  iterations <- attr(x, "iterations")
  if (is.null(iterations)) {
    iterations <- 1000
  }
  draws <- .safe(as.data.frame(
    simulate_model(model, iterations = iterations),
    check.names = FALSE
  ))
  if (is.null(draws) || !ncol(draws)) {
    insight::format_error(
      "Cannot plot this object. Simulating draws from the model failed."
    )
  }

  summary_stats <- as.data.frame(x)

  # match the draws to the rows of `x`, so that we can carry over the labels and
  # the effects/component/response columns. this is also our guard against a
  # model that does not match `x`.
  draws <- .tinyplot_match_draws(draws, summary_stats)
  if (is.null(draws)) {
    insight::format_error(
      "The model does not match this object: its parameters are different.",
      "Please provide the model that was used to create it through the `data` argument."
    )
  }

  # reshape the draws into long format: one row per parameter and iteration
  out <- data.frame(
    Parameter = rep(summary_stats$Parameter, each = nrow(draws)),
    Estimate = unlist(draws, use.names = FALSE),
    stringsAsFactors = FALSE
  )
  # carry over the grouping columns, one value per parameter
  for (i in intersect(c("Effects", "Component", "Response"), colnames(summary_stats))) {
    out[[i]] <- rep(summary_stats[[i]], each = nrow(draws))
  }

  # drop intercept unless user requested. `simulate_model()` flattens the
  # component into a suffix (e.g. "_zi"), so strip that before testing against
  # the intercept spellings that `.in_intercepts()` knows about.
  if (isFALSE(show_intercept)) {
    is_intercept <- .in_intercepts(sub("_(zi|disp)$", "", out$Parameter))
    out <- out[!is_intercept, , drop = FALSE]
  }
  # multinomial models repeat parameter names across response levels
  if ("Response" %in% colnames(out) && length(unique(out$Response)) > 1L) {
    out$Parameter <- paste0(out$Parameter, " (", out$Response, ")")
  }

  # optionally restrict to a single model component (e.g. zero-inflation).
  # otherwise all components are kept - their parameter names already carry a
  # suffix (e.g. "_zi"), so they remain distinguishable across facets/rows.
  if (!is.null(component) && "Component" %in% colnames(out)) {
    out <- out[out$Component == component, , drop = FALSE]
  }

  if (!nrow(out)) {
    insight::format_error("Cannot plot this object. No parameters left to plot.")
  }
  if (all(is.na(out$Estimate))) {
    insight::format_error("Cannot plot this object. All simulated values are missing.")
  }

  # keep parameters in model order. whenever the parameters end up on the
  # vertical axis (ridge plots, or flipped violin/boxplot/jitter/sina plots) the
  # first level lands at the bottom, so reverse them to put the first parameter
  # on top. this matches our forest plot, and the forest plot of *see*.
  levels_in_order <- unique(out$Parameter)
  if (is_ridge || (is_vioboxjit && isTRUE(dots[["flip"]]))) {
    levels_in_order <- rev(levels_in_order)
  }
  out$Parameter <- factor(out$Parameter, levels = levels_in_order)

  # zero reference line
  if (isTRUE(zero)) {
    reference <- 0
    # make sure zero is covered by whichever axis carries the estimate
    if (estimate_on_y) {
      if (is.null(ylim)) ylim <- reference
    } else if (is.null(xlim)) {
      xlim <- reference
    }
    # the line itself is drawn in device space, after `tinyplot` has applied
    # `flip`, so it has to be perpendicular to the estimate axis as displayed
    estimate_is_horizontal <- identical(estimate_on_y, isTRUE(dots[["flip"]]))
    refline <- if (estimate_is_horizontal) {
      substitute(graphics::abline(v = reference, lty = 3))
    } else {
      substitute(graphics::abline(h = reference, lty = 3))
    }
    if (is.null(dots[["draw"]])) {
      dots[["draw"]] <- refline
    }
  }

  # label the estimate axis by what the coefficients are ("Odds Ratio" etc.)
  coef_name <- attr(x, "coefficient_name")
  if (is.null(coef_name)) {
    coef_name <- "Estimate"
  }
  if (estimate_on_y) {
    if (is.null(ylab)) ylab <- coef_name
  } else if (is.null(xlab)) {
    xlab <- coef_name
  }

  # the ridge type puts the parameters on a categorical y-axis. the density type
  # draws one density per parameter, in separate facets - grouping by colour
  # instead would tie the plot to the palette size and break for many parameters.
  if (is_ridge) {
    plot_formula <- Parameter ~ Estimate
    facet <- NULL
  } else if (is_vioboxjit) {
    plot_formula <- Estimate ~ Parameter
    facet <- NULL
  } else {
    plot_formula <- ~Estimate
    facet <- ~Parameter
    facet_args <- list(free = TRUE)
    if (!is.null(dots[["facet.args"]])) {
      facet_args <- utils::modifyList(facet_args, dots[["facet.args"]])
    }
    dots[["facet.args"]] <- facet_args
  }

  plot_args <- c(
    list(
      x = plot_formula,
      facet = facet,
      data = out,
      type = type,
      xlim = xlim,
      ylim = ylim,
      xlab = xlab,
      ylab = ylab,
      theme = theme
    ),
    dots
  )
  do.call(tinyplot::tinyplot, plot_args)

  invisible(x)
}


# theme helpers ---------------------------------------------------------------

# the house style for the tinyplot methods, registered with tinyplot (see
# `.onLoad()`) so that users can also set it globally via `tinytheme("easystats")`
#' @keywords internal
.register_tinytheme <- function(...) {
  # mimics `see::theme_modern()`: L-shaped axes (but with small tick marks),
  # unboxed bold facet strips, slightly larger text, and the see "contrast"
  # palette, extended with further see colours to cover more groups.
  # `col.default = 1` draws ungrouped plots in the first colour, without
  # dropping it from grouped ones.
  tinyplot::tinytheme_register(
    "easystats",
    theme = "classic",
    tcl = -0.3,
    cex.axis = 1,
    cex.lab = 1.1,
    facet.border = NA,
    facet.font = 2,
    col.default = 1,
    palette.qualitative = c(
      "#1b6ca8",
      "#fb7813",
      "#fbd46d",
      "#438a5e",
      "#d32626",
      "#5c2a9d",
      "#0a97b0",
      "#b5076b"
    )
  )
  invisible(NULL)
}


# resolve the theme to pass on to `tinyplot()`: the user's choice, else ours,
# unless a global theme is already set. extra theme parameters in `...` (e.g.
# `cex.axis`) are layered on top of whichever theme that is, which `tinyplot()`
# supports by passing a list to its `theme` argument.
#' @keywords internal
.tinyplot_theme <- function(theme = NULL, ...) {
  extra <- insight::compact_list(list(...))
  if (is.null(theme)) {
    current <- tinyplot::tinytheme_get()
    if (identical(current, "default")) {
      # registration is cheap and idempotent, and guards against tinyplot having
      # been loaded in a way that bypassed our load hook
      .register_tinytheme()
      theme <- "easystats"
    } else if (length(extra)) {
      # we need a theme to carry the extra parameters, but `tinytheme_get()` only
      # knows the name of the global theme. so pass on its current parameters
      # too, which include any tweaks the user made to it. `tinyplot()` restores
      # the global theme afterwards.
      current_pars <- tinyplot::tpar()
      current_pars[["tinytheme"]] <- NULL
      theme <- c(list(theme = current), current_pars)
    } else {
      return(NULL)
    }
  }
  if (!length(extra)) {
    return(theme)
  }
  if (is.list(theme)) {
    utils::modifyList(theme, extra)
  } else {
    c(list(theme = theme), extra)
  }
}


# fill in tinyplot arguments in `dots` from their aliases in `...`, e.g.
# `cex = size_point`. the tinyplot argument wins if both are given.
#' @keywords internal
.tinyplot_alias <- function(dots, ...) {
  aliases <- list(...)
  arg_names <- c(cex = "size_point", lwd = "size_line")
  for (i in names(aliases)) {
    if (is.null(aliases[[i]])) {
      next
    }
    if (is.null(dots[[i]])) {
      dots[[i]] <- aliases[[i]]
    } else {
      insight::format_alert(paste0(
        "Both `",
        i,
        "` and `",
        arg_names[[i]],
        "` were supplied. Using `",
        i,
        "`."
      ))
    }
  }
  dots
}


# match the columns of re-simulated `draws` to the rows of the summary `x`, or
# return `NULL` if they don't match. `simulate_model()` usually names its columns
# like the parameters, in the same order. multivariate (mlm) models append the
# response, and multinomial ones repeat the names across responses, so names
# alone are not always unique. and if `x` was simulated for a subset of the
# model, e.g. `component = "conditional"`, the default re-simulation may return
# more columns than `x` has rows, which we then select by name.
#' @keywords internal
.tinyplot_match_draws <- function(draws, x) {
  draw_names <- colnames(draws)
  keys <- list(x$Parameter)
  if ("Response" %in% colnames(x)) {
    keys <- c(keys, list(paste0(x$Parameter, x$Response)))
  }
  for (k in keys) {
    if (identical(k, draw_names)) {
      return(draws)
    }
  }
  if (!anyDuplicated(draw_names) && !anyDuplicated(x$Parameter) &&
    all(x$Parameter %in% draw_names)) {
    return(draws[x$Parameter])
  }
  NULL
}


# restrict `x` to the requested level of each named grouping column. a column
# that the object does not have is ignored, so that e.g. `effects` is harmless for
# a model without random effects.
#' @keywords internal
.tinyplot_subset <- function(x, ...) {
  wanted <- Filter(Negate(is.null), list(...))
  for (i in intersect(names(wanted), colnames(x))) {
    keep <- as.character(x[[i]]) %in% as.character(wanted[[i]])
    if (!any(keep)) {
      insight::format_error(paste0(
        "No parameters left to plot. `",
        tolower(i),
        "` must be one of: ",
        toString(paste0("\"", unique(as.character(x[[i]])), "\"")),
        "."
      ))
    }
    x <- x[keep, , drop = FALSE]
  }
  x
}


# rewrite the grouping `columns` of `x` in place, so that facet strips read as
# prose rather than as column values. uses the same wording as the *see* package,
# so that the two plotting backends agree. the levels become factors in order of
# appearance, which keeps the strips in model order rather than alphabetical, and
# unrecognised levels (e.g. the "alpha" and "beta" components of an ordinal model)
# pass through unchanged.
#' @keywords internal
.tinyplot_facet_labels <- function(x, columns) {
  labels <- list(
    Effects = c(fixed = "Fixed Effects", random = "Random Effects"),
    Component = c(
      conditional = "Conditional",
      zero_inflated = "Zero-Inflated",
      dispersion = "Dispersion",
      simplex = "Monotonic Effects"
    )
  )
  for (i in intersect(columns, names(labels))) {
    value <- as.character(x[[i]])
    matched <- match(value, names(labels[[i]]))
    value[!is.na(matched)] <- labels[[i]][matched[!is.na(matched)]]
    x[[i]] <- factor(value, levels = unique(value))
  }
  x
}
