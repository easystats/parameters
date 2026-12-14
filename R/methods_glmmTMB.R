# Package glmmTMB

# model_parameters -----

#' @title Parameters from Mixed Models
#' @name model_parameters.glmmTMB
#'
#' @description Parameters from (linear) mixed models.
#'
#' @param model A mixed model.
#' @param effects Should parameters for fixed effects (`"fixed"`), random effects
#'   (`"random"`), or both fixed and random effects (`"all"`) be returned? By
#'   default, the variance components for random effects are returned. If
#'   group-level effects are requested, `"grouplevel"` returns the group-level
#'   random effects (BLUPs), while `"random_total"` return the overall (sum of
#'   fixed and random) effects (similar to what `coef()` returns). Using
#'   `"grouplevel"` is equivalent to setting `group_level = TRUE`. The `effects`
#'   argument only applies to mixed models. If the calculation of random effects
#'   parameters takes too long, you may use `effects = "fixed"`.
#' @param wb_component Logical, if `TRUE` and models contains within- and
#'   between-effects (see `datawizard::demean()`), the `Component` column
#'   will indicate which variables belong to the within-effects,
#'   between-effects, and cross-level interactions. By default, the
#'   `Component` column indicates, which parameters belong to the
#'   conditional or zero-inflation component of the model.
#' @param include_sigma Logical, if `TRUE`, includes the residual standard
#'   deviation. For mixed models, this is defined as the sum of the distribution-specific
#'   variance and the variance for the additive overdispersion term (see
#'   [insight::get_variance()] for details). Defaults to `FALSE` for mixed models
#'   due to the longer computation time.
#' @param ci_random Logical, if `TRUE`, includes the confidence intervals for
#'   random effects parameters. Only applies if `effects` is not `"fixed"` and
#'   if `ci` is not `NULL`. Set `ci_random = FALSE` if computation of the model
#'   summary is too much time consuming. By default, `ci_random = NULL`, which
#'   uses a heuristic to guess if computation of confidence intervals for random
#'   effects is fast enough or not. For models with larger sample size and/or
#'   more complex random effects structures, confidence intervals will not be
#'   computed by default, for simpler models or fewer observations, confidence
#'   intervals will be included. Set explicitly to `TRUE` or `FALSE` to enforce
#'   or omit calculation of confidence intervals.
#' @param group_level Logical, for multilevel models (i.e. models with random
#'   effects) and when `effects = "random"`, include the parameters for each
#'   group level from random effects. If `group_level = FALSE` (the default),
#'   only information on SD and COR are shown.
#' @param ... Arguments passed to or from other methods. For instance, when
#'   `bootstrap = TRUE`, arguments like `type` or `parallel` are passed down to
#'   `bootstrap_model()`.
#'
#' Further non-documented arguments are:
#'
#' - `digits`, `p_digits`, `ci_digits` and `footer_digits` to set the number of
#'   digits for the output. `groups` can be used to group coefficients. These
#'   arguments will be passed to the print-method, or can directly be used in
#'   `print()`, see documentation in [`print.parameters_model()`].
#' - If `s_value = TRUE`, the p-value will be replaced by the S-value in the
#'   output (cf. _Rafi and Greenland 2020_).
#' - `pd` adds an additional column with the _probability of direction_ (see
#'   [`bayestestR::p_direction()`] for details). Furthermore, see 'Examples' for
#'   this function.
#' - For developers, whose interest mainly is to get a "tidy" data frame of
#'   model summaries, it is recommended to set `pretty_names = FALSE` to speed
#'   up computation of the summary table.
#'
#' @inheritParams model_parameters.default
#' @inheritParams model_parameters.brmsfit
#' @inheritParams simulate_model
#'
#' @inheritSection model_parameters.zcpglm Model components
#'
#' @inheritSection model_parameters Confidence intervals and approximation of degrees of freedom
#'
#' @section Confidence intervals for random effects variances:
#' For models of class `merMod` and `glmmTMB`, confidence intervals for random
#' effect variances can be calculated.
#'
#' - For models of from package **lme4**, when `ci_method` is either `"profile"`
#' or `"boot"`, and `effects` is either `"random"` or `"all"`, profiled resp.
#' bootstrapped confidence intervals are computed for the random effects.
#'
#' - For all other options of `ci_method`, and only when the **merDeriv**
#' package is installed, confidence intervals for random effects are based on
#' normal-distribution approximation, using the delta-method to transform
#' standard errors for constructing the intervals around the log-transformed
#' SD parameters. These are than back-transformed, so that random effect
#' variances, standard errors and confidence intervals are shown on the original
#' scale. Due to the transformation, the intervals are asymmetrical, however,
#' they are within the correct bounds (i.e. no negative interval for the SD,
#' and the interval for the correlations is within the range from -1 to +1).
#'
#' - For models of class `glmmTMB`, confidence intervals for random effect
#' variances always use a Wald t-distribution approximation.
#'
#' @section Singular fits (random effects variances near zero):
#' If a model is "singular", this means that some dimensions of the
#' variance-covariance matrix have been estimated as exactly zero. This
#' often occurs for mixed models with complex random effects structures.
#'
#' There is no gold-standard about how to deal with singularity and which
#' random-effects specification to choose. One way is to fully go Bayesian
#' (with informative priors). Other proposals are listed in the documentation
#' of [`performance::check_singularity()`]. However, since version 1.1.9, the
#' **glmmTMB** package allows to use priors in a frequentist framework, too. One
#' recommendation is to use a Gamma prior (_Chung et al. 2013_). The mean may
#' vary from 1 to very large values (like `1e8`), and the shape parameter should
#' be set to a value of 2.5. You can then `update()` your model with the specified
#' prior. In **glmmTMB**, the code would look like this:
#'
#' ```
#' # "model" is an object of class gmmmTMB
#' prior <- data.frame(
#'   prior = "gamma(1, 2.5)",  # mean can be 1, but even 1e8
#'   class = "ranef"           # for random effects
#' )
#' model_with_priors <- update(model, priors = prior)
#' ```
#'
#' Large values for the mean parameter of the Gamma prior have no large impact
#' on the random effects variances in terms of a "bias". Thus, if `1` doesn't
#' fix the singular fit, you can safely try larger values.
#'
#' @section Dispersion parameters in *glmmTMB*:
#' For some models from package **glmmTMB**, both the dispersion parameter and
#' the residual variance from the random effects parameters are shown. Usually,
#' these are the same but presented on different scales, e.g.
#'
#' ```
#' model <- glmmTMB(Sepal.Width ~ Petal.Length + (1|Species), data = iris)
#' exp(fixef(model)$disp) # 0.09902987
#' sigma(model)^2         # 0.09902987
#' ```
#'
#' For models where the dispersion parameter and the residual variance are
#' the same, only the residual variance is shown in the output.
#'
#' With `bootstrap = TRUE`, dispersion parameters are not included in the
#' output.
#'
#' @seealso [insight::standardize_names()] to
#'   rename columns into a consistent, standardized naming scheme.
#'
#' @note If the calculation of random effects parameters takes too long, you may
#' use `effects = "fixed"`. There is also a [`plot()`-method](https://easystats.github.io/see/articles/parameters.html)
#' implemented in the [**see**-package](https://easystats.github.io/see/).
#'
#' @references
#' Chung Y, Rabe-Hesketh S, Dorie V, Gelman A, and Liu J. 2013. "A Nondegenerate
#' Penalized Likelihood Estimator for Variance Parameters in Multilevel Models."
#' Psychometrika 78 (4): 685–709. \doi{10.1007/s11336-013-9328-2}
#'
#' @examplesIf require("lme4") && require("glmmTMB")
#' library(parameters)
#' data(mtcars)
#' model <- lme4::lmer(mpg ~ wt + (1 | gear), data = mtcars)
#' model_parameters(model)
#'
#' \donttest{
#' data(Salamanders, package = "glmmTMB")
#' model <- glmmTMB::glmmTMB(
#'   count ~ spp + mined + (1 | site),
#'   ziformula = ~mined,
#'   family = poisson(),
#'   data = Salamanders
#' )
#' model_parameters(model, effects = "all")
#'
#' model <- lme4::lmer(mpg ~ wt + (1 | gear), data = mtcars)
#' model_parameters(model, bootstrap = TRUE, iterations = 50, verbose = FALSE)
#' }
#' @return A data frame of indices related to the model's parameters.
#' @export
model_parameters.glmmTMB <- function(
  model,
  ci = 0.95,
  ci_method = "wald",
  ci_random = NULL,
  bootstrap = FALSE,
  iterations = 1000,
  standardize = NULL,
  effects = "all",
  component = "all",
  group_level = FALSE,
  exponentiate = FALSE,
  p_adjust = NULL,
  vcov = NULL,
  vcov_args = NULL,
  wb_component = FALSE,
  include_info = getOption("parameters_mixed_info", FALSE),
  include_sigma = FALSE,
  keep = NULL,
  drop = NULL,
  verbose = TRUE,
  ...
) {
  insight::check_if_installed("glmmTMB")

  # p-values, CI and se might be based on different df-methods
  ci_method <- insight::validate_argument(
    ci_method,
    # fmt: skip
    c(
      "wald", "normal", "residual", "ml1", "betwithin", "satterthwaite",
      "kenward", "kr", "boot", "profile", "uniroot", "robust"
    )
  )

  ci_method <- .boot_to_wald_glmmTMB(
    ci_method,
    type = "ci_method",
    advice = "`bootstrap = TRUE`",
    bootstrap = bootstrap,
    verbose = verbose
  )

  # which components to return?
  effects <- insight::validate_argument(
    effects,
    c("fixed", "random", "total", "random_total", "grouplevel", "all")
  )
  component <- insight::validate_argument(
    component,
    c("all", "conditional", "zi", "zero_inflated", "dispersion")
  )

  modelinfo <- insight::model_info(model, verbose = FALSE)

  # group level estimates =================================================
  # =======================================================================

  # for coef(), we don't need all the attributes and just return early here
  if (effects %in% c("total", "random_total")) {
    params <- .group_level_total(model)
    params$Effects <- "total"
    class(params) <- c("parameters_coef", "see_parameters_coef", class(params))
    return(params)
  }

  # group grouplevel estimates (BLUPs), handle alias
  if (effects == "grouplevel") {
    effects <- "random"
    group_level <- TRUE
  }

  # standardize only works for fixed effects...
  if (!is.null(standardize) && standardize != "refit") {
    if (!missing(effects) && effects != "fixed" && verbose) {
      insight::format_warning(
        "Standardizing coefficients only works for fixed effects of the mixed model."
      )
    }
    effects <- "fixed"
  }

  # fix argument, if model has only conditional component
  cs <- suppressWarnings(stats::coef(summary(model)))
  has_zeroinf <- modelinfo$is_zero_inflated
  has_disp <- is.list(cs) && !is.null(cs$disp)

  if (!has_zeroinf && !has_disp && component != "conditional") {
    component <- "conditional"
  }

  # for ci_method kenward or satterthwaite, only conditional component
  if (ci_method %in% c("satterthwaite", "kenward", "kr") && component != "conditional") {
    component <- "conditional"
  }

  # initialize
  params <- att <- NULL
  dispersion_param <- FALSE

  # fixed effects =================================================
  # ===============================================================

  if (effects %in% c("fixed", "all")) {
    if (bootstrap) {
      if (component == "dispersion") {
        insight::format_error(
          "Bootstrapping does not return dispersion parameters. Use `component = \"all\"`, `\"conditional\"` or `\"zi\"`." # nolint
        )
      }
      # bootstrapped parameters
      params <- bootstrap_parameters(model, iterations = iterations, ci = ci, ...)
      # keep requested component, and drop the component column for
      # the conditional component, as for the regular parameters
      if (!is.null(params$Component)) {
        params <- .filter_component(params, component)
        if (component == "conditional") {
          params$Component <- NULL
        }
      }
      if (effects != "fixed") {
        effects <- "fixed"
        if (verbose) {
          insight::format_warning(
            "Bootstrapping only returns fixed effects of the mixed model."
          )
        }
      }
    } else {
      # regular parameters
      fun_args <- list(
        model,
        ci = ci,
        component = component,
        merge_by = c("Parameter", "Component"),
        standardize = standardize,
        effects = "fixed",
        ci_method = ci_method,
        p_adjust = p_adjust,
        keep_parameters = NULL,
        drop_parameters = NULL,
        verbose = verbose,
        vcov = vcov,
        vcov_args = vcov_args,
        keep_component_column = component != "conditional",
        include_sigma = include_sigma,
        wb_component = wb_component,
        include_info = include_info
      )
      fun_args <- c(fun_args, list(...))
      params <- do.call(".extract_parameters_generic", fun_args)
    }

    # add dispersion parameter (not for bootstrapped draws, which have none)
    if (!bootstrap) {
      out <- .add_dispersion_param_glmmTMB(model, params, effects, component, ci, verbose)
      params <- out$params
      dispersion_param <- out$dispersion_param
    }

    # exponentiate coefficients and SE/CI, if requested
    params <- .exponentiate_parameters(params, model, exponentiate)

    params$Effects <- "fixed"
    att <- attributes(params)
  }

  # add random effects, either group level or re variances
  # ======================================================

  params <- .add_random_effects_glmmTMB(
    model,
    params,
    ci,
    ci_method,
    ci_random,
    effects,
    component,
    dispersion_param,
    group_level,
    verbose
  )

  # clean-up
  # ======================================================

  # remove empty column
  if (!is.null(params$Level) && all(is.na(params$Level))) {
    params$Level <- NULL
  }

  # filter parameters
  if (!is.null(keep) || !is.null(drop)) {
    params <- .filter_parameters(params, keep, drop, verbose = verbose)
  }

  # due to rbind(), we lose attributes from "extract_parameters()",
  # so we add those attributes back here...
  if (!is.null(att)) {
    attributes(params) <- utils::modifyList(att, attributes(params))
  }

  # bootstrapped intervals are quantiles of the draws
  if (bootstrap) {
    ci_method <- "quantile"
  }

  params <- .add_model_parameters_attributes(
    params,
    model,
    ci = ci,
    exponentiate,
    bootstrap = bootstrap,
    iterations = iterations,
    ci_method = ci_method,
    p_adjust = p_adjust,
    verbose = verbose,
    group_level = group_level,
    effects = effects,
    include_info = include_info,
    wb_component = wb_component,
    modelinfo = modelinfo,
    vcov = vcov,
    ...
  )

  attr(params, "object_name") <- insight::safe_deparse_symbol(substitute(model))
  class(params) <- c("parameters_model", "see_parameters_model", class(params))

  params
}


# helper -----------------------------------------

# there is no method for bootstrapped intervals, so `ci()` returns Wald intervals
.boot_to_wald_glmmTMB <- function(
  method,
  type,
  advice,
  bootstrap = FALSE,
  verbose = TRUE
) {
  if (method != "boot" || bootstrap) {
    return(method)
  }
  if (verbose) {
    insight::format_alert(sprintf(
      "`%s = \"boot\"` only works for models of class `merMod`, so Wald intervals are returned. To bootstrap this model, use %s.", # nolint
      type,
      advice
    ))
  }
  "wald"
}


# this functions adds the dispersion parameter, if it is not already
# present in the output
.add_dispersion_param_glmmTMB <- function(
  model,
  params,
  effects,
  component,
  ci,
  verbose
) {
  dispersion_param <- FALSE
  if (
    # must be glmmTMB
    inherits(model, "glmmTMB") &&
      # don't print dispersion if already present
      (is.null(component) || !"dispersion" %in% params$Component) &&
      # don't print dispersion for zi-component
      component %in% c("conditional", "all", "dispersion") &&
      # if effects = "fixed" and component = "conditional", don't include dispersion
      !(component == "conditional" && effects == "fixed")
  ) {
    dispersion_param <- insight::get_parameters(model, component = "dispersion")
    if (!is.null(dispersion_param)) {
      # add component column
      if (is.null(params$Component)) {
        params$Component <- "conditional"
      }
      params[nrow(params) + 1, ] <- NA
      params[nrow(params), "Parameter"] <- dispersion_param$Parameter[1]
      params[nrow(params), "Coefficient"] <- stats::sigma(model)
      params[nrow(params), "Component"] <- dispersion_param$Component[1]
      params[nrow(params), c("CI_low", "CI_high")] <- tryCatch(
        suppressWarnings(stats::confint(
          model,
          parm = "sigma",
          method = "wald",
          level = ci
        )[1:2]),
        error = function(e) {
          if (verbose) {
            insight::format_alert(
              "Cannot compute standard errors and confidence intervals for sigma parameter.",
              "Your model may suffer from singularity (see '?lme4::isSingular' and '?performance::check_singularity')." # nolint
            )
          }
          c(NA, NA)
        }
      )
      dispersion_param <- TRUE
    }
  }
  list(params = params, dispersion_param = dispersion_param)
}


# this functions adds random effects parameters to the output. Depending on
# whether group level estimates or random effects variances are requested,
# the related parameters are returned. It also correctly deals with the
# dispersion parameter, if present in random effects
.add_random_effects_glmmTMB <- function(
  model,
  params,
  ci,
  ci_method,
  ci_random,
  effects,
  component,
  dispersion_param,
  group_level,
  verbose = TRUE
) {
  params_random <- params_variance <- NULL
  random_effects <- insight::find_random(model, flatten = TRUE)

  if (!is.null(random_effects) && effects %in% c("random", "all", "grouplevel")) {
    # add random parameters or variances
    if (isTRUE(group_level)) {
      params_random <- .extract_random_parameters(
        model,
        ci = ci,
        effects = effects,
        component = component
      )
      if (length(random_effects) > 1 && verbose) {
        insight::format_alert(
          "Cannot extract confidence intervals for random variance parameters from models with more than one grouping factor." # nolint
        )
      }
    } else {
      params_variance <- .extract_random_variances(
        model,
        ci = ci,
        effects = effects,
        component = component,
        ci_method = ci_method,
        ci_random = ci_random,
        verbose = verbose
      )
      # remove redundant dispersion parameter
      if (isTRUE(dispersion_param) && !is.null(params) && !is.null(params$Component)) {
        disp <- which(params$Component == "dispersion")
        res <- which(
          params_variance$Group == "Residual" &
            params_variance$Parameter == "SD (Observations)"
        )
        # check if we have dispersion parameter, and either no sigma
        # or sigma equals dispersion
        if (
          length(disp) > 0 &&
            length(res) > 0 &&
            isTRUE(all.equal(
              params_variance$Coefficient[res],
              params$Coefficient[disp],
              tolerance = 1e-5
            ))
        ) {
          params <- params[-disp, ]
        }
      }
    }
  }

  # merge random and fixed effects, if necessary
  if (!is.null(params) && (!is.null(params_random) || !is.null(params_variance))) {
    params$Level <- NA
    params$Group <- ""
    # add component column
    if (!"Component" %in% colnames(params)) {
      if (component %in% c("zi", "zero_inflated")) {
        params$Component <- "zero_inflated"
      } else {
        params$Component <- "conditional"
      }
    }

    # reorder
    if (is.null(params_random)) {
      params <- params[match(colnames(params_variance), colnames(params))]
    } else {
      params <- params[match(colnames(params_random), colnames(params))]
    }
  }

  rbind(params, params_random, params_variance)
}


# ci -----

#' @export
ci.glmmTMB <- function(
  x,
  ci = 0.95,
  dof = NULL,
  method = "wald",
  component = "all",
  verbose = TRUE,
  ...
) {
  method <- insight::validate_argument(
    tolower(method),
    # fmt: skip
    c(
      "wald", "normal", "residual", "ml1", "betwithin", "satterthwaite",
      "kenward", "kr", "boot", "profile", "uniroot", "robust"
    )
  )

  component <- insight::validate_argument(
    component,
    c("all", "conditional", "zi", "zero_inflated", "dispersion")
  )

  if (is.null(.check_component(x, component, verbose = verbose))) {
    return(NULL)
  }

  method <- .boot_to_wald_glmmTMB(
    method,
    type = "method",
    advice = "`bootstrap_parameters()`",
    verbose = verbose
  )

  # profiled CIs
  if (method == "profile") {
    if (length(ci) > 1) {
      pp <- stats::profile(x)
    } else {
      pp <- NULL
    }
    out <- lapply(ci, function(i) {
      .ci_profile_glmmTMB(x, ci = i, profiled = pp, component = component, ...)
    })
    do.call(rbind, out)

    # uniroot CIs
  } else if (method == "uniroot") {
    out <- lapply(ci, function(i) {
      .ci_uniroot_glmmTMB(x, ci = i, component = component, ...)
    })
    do.call(rbind, out)
  } else {
    # all other
    .ci_generic(
      model = x,
      ci = ci,
      dof = dof,
      method = method,
      component = component,
      ...
    )
  }
}


# standard_error -----

#' @export
standard_error.glmmTMB <- function(
  model,
  effects = "fixed",
  component = "all",
  method = NULL,
  vcov = NULL,
  vcov_args = NULL,
  verbose = TRUE,
  ...
) {
  component <- insight::validate_argument(
    component,
    c("all", "conditional", "zi", "zero_inflated", "dispersion")
  )
  effects <- insight::validate_argument(effects, c("fixed", "random"))

  if (effects == "random") {
    .se_random_effects_glmmTMB(model)
  } else if (!is.null(vcov)) {
    .se_robust_glmmTMB(model, component, vcov, vcov_args, verbose, ...)
  } else {
    .se_fixed_effects_glmmTMB(model, component, method, verbose)
  }
}


# helper --------------------------------------------------------------------

# extract standard errors for fixed effects parameters
.se_fixed_effects_glmmTMB <- function(model, component, method = NULL, verbose = TRUE) {
  if (is.null(.check_component(model, component, verbose = verbose))) {
    return(NULL)
  }

  # kenward approx
  if (!is.null(method) && method %in% c("kenward", "kr")) {
    return(se_kenward(model, component = "conditional"))
  }

  # ordinal family: the thresholds are not part of the summary coefficient
  # table, and their standard errors require the delta method (glmmTMB
  # estimates them on an internal softmax scale) - use insight's covariance
  # matrix, which is on the threshold scale and aligned with the parameters
  if (identical(insight::get_family(model)$family, "ordinal")) {
    params <- insight::find_parameters(
      model,
      effects = "fixed",
      component = "conditional",
      flatten = TRUE
    )
    vc <- insight::get_varcov(model, component = "conditional", verbose = FALSE)
    se_vec <- sqrt(diag(vc))
    se <- .data_frame(
      Parameter = params,
      SE = unname(se_vec[params]),
      Component = "conditional"
    )
    return(.filter_component(se, component))
  }

  cs <- suppressWarnings(insight::compact_list(stats::coef(summary(model))))
  x <- lapply(names(cs), function(i) {
    .data_frame(
      Parameter = insight::find_parameters(
        model,
        effects = "fixed",
        component = i,
        flatten = TRUE
      ),
      SE = as.vector(cs[[i]][, 2]),
      Component = i
    )
  })

  se <- do.call(rbind, x)
  se$Component <- .rename_values(se$Component, "cond", "conditional")
  se$Component <- .rename_values(se$Component, "zi", "zero_inflated")
  se$Component <- .rename_values(se$Component, "disp", "dispersion")

  .filter_component(se, component)
}


# extract robust standard errors for fixed effects parameters
.se_robust_glmmTMB <- function(
  model,
  component = "all",
  vcov,
  vcov_args = NULL,
  verbose = TRUE,
  ...
) {
  fun_args <- list(model, component = component, vcov = vcov, vcov_args = vcov_args)
  fun_args <- c(fun_args, list(...))
  do.call("standard_error.default", fun_args)
}


# extract standard errors for random effects parameters
.se_random_effects_glmmTMB <- function(model) {
  if (!all(insight::check_if_installed(c("TMB", "glmmTMB"), quietly = TRUE))) {
    return(NULL)
  }

  s1 <- TMB::sdreport(model$obj, getJointPrecision = TRUE)
  s2 <- sqrt(s1$diag.cov.random)
  rand.ef <- glmmTMB::ranef(model)[[1]]

  lapply(rand.ef, function(.x) {
    cnt <- nrow(.x) * ncol(.x)
    s3 <- s2[1:cnt]
    s2 <- s2[-(1:cnt)]
    d <- as.data.frame(matrix(sqrt(s3), ncol = ncol(.x), byrow = TRUE))
    colnames(d) <- colnames(.x)
    d
  })
}


# simulate model -----

#' @export
simulate_model.glmmTMB <- function(
  model,
  iterations = 1000,
  component = "all",
  verbose = FALSE,
  ...
) {
  component <- insight::validate_argument(
    component,
    c("all", "conditional", "zi", "zero_inflated", "dispersion")
  )
  info <- insight::model_info(model, verbose = FALSE)

  ## TODO remove is.list() when insight 0.8.3 on CRAN
  if (!is.list(info)) {
    info <- NULL
  }

  has_zeroinflated <- !is.null(info) && isTRUE(info$is_zero_inflated)
  has_dispersion <- !is.null(info) && isTRUE(info$is_dispersion)

  # check component-argument ----

  if (component == "all") {
    if (!has_zeroinflated && !has_dispersion) {
      if (verbose) {
        insight::format_alert(
          "No zero-inflation and dispersion components. Simulating from conditional parameters."
        )
      }
      component <- "conditional"
    } else if (!has_zeroinflated && has_dispersion) {
      if (verbose) {
        insight::format_alert(
          "No zero-inflation component. Simulating from conditional and dispersion parameters."
        )
      }
      component <- c("conditional", "dispersion")
    } else if (has_zeroinflated && !has_dispersion) {
      if (verbose) {
        insight::format_alert(
          "No dispersion component. Simulating from conditional and zero-inflation parameters."
        )
      }
      component <- c("conditional", "zero_inflated")
    }
  } else if (component %in% c("zi", "zero_inflated") && !has_zeroinflated) {
    insight::format_error("No zero-inflation model found.")
  } else if (component == "dispersion" && !has_dispersion) {
    insight::format_error("No dispersion model found.")
  }

  if (is.null(iterations)) {
    iterations <- 1000
  }

  if (all(component == c("conditional", "zero_inflated"))) {
    d1 <- .simulate_model(model, iterations, component = "conditional", ...)
    d2 <- .simulate_model(model, iterations, component = "zero_inflated", ...)
    colnames(d2) <- paste0(colnames(d2), "_zi")
    d <- cbind(d1, d2)
  } else if (all(component == c("conditional", "dispersion"))) {
    d1 <- .simulate_model(model, iterations, component = "conditional", ...)
    d2 <- .simulate_model(model, iterations, component = "dispersion", ...)
    colnames(d2) <- paste0(colnames(d2), "_disp")
    d <- cbind(d1, d2)
  } else if (all(component == "all")) {
    d1 <- .simulate_model(model, iterations, component = "conditional", ...)
    d2 <- .simulate_model(model, iterations, component = "zero_inflated", ...)
    d3 <- .simulate_model(model, iterations, component = "dispersion", ...)
    colnames(d2) <- paste0(colnames(d2), "_zi")
    colnames(d3) <- paste0(colnames(d3), "_disp")
    d <- cbind(d1, d2, d3)
  } else if (all(component == "conditional")) {
    d <- .simulate_model(model, iterations, component = "conditional", ...)
  } else if (all(component %in% c("zi", "zero_inflated"))) {
    d <- .simulate_model(model, iterations, component = "zero_inflated", ...)
  } else {
    d <- .simulate_model(model, iterations, component = "dispersion", ...)
  }

  class(d) <- c("parameters_simulate_model", class(d))
  attr(d, "object_name") <- insight::safe_deparse_symbol(substitute(model))
  d
}


# simulate_parameters -----

#' @export
simulate_parameters.glmmTMB <- function(
  model,
  iterations = 1000,
  centrality = "median",
  ci = 0.95,
  ci_method = "quantile",
  test = "p-value",
  ...
) {
  sim_data <- simulate_model(model, iterations = iterations, ...)
  out <- .summary_bootstrap(
    data = sim_data,
    test = test,
    centrality = centrality,
    ci = ci,
    ci_method = ci_method,
    ...
  )

  params <- insight::get_parameters(model, ...)
  if ("Effects" %in% colnames(params) && insight::n_unique(params$Effects) > 1) {
    out$Effects <- params$Effects
  }

  if ("Component" %in% colnames(params) && insight::n_unique(params$Component) > 1) {
    out$Component <- params$Component
  }

  class(out) <- c("parameters_simulate", "see_parameters_simulate", class(out))
  attr(out, "object_name") <- insight::safe_deparse_symbol(substitute(model))
  attr(out, "iterations") <- iterations
  attr(out, "ci") <- ci
  attr(out, "ci_method") <- ci_method
  attr(out, "centrality") <- centrality

  out
}
