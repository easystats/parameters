#' @title Parameters from Bayesian Models
#' @name model_parameters.brmsfit
#'
#' @description
#' Model parameters from Bayesian models. This function internally calls
#' [`bayestestR::describe_posterior()`] to get the relevant information for
#' the output.
#'
#' @param model Bayesian model (including SEM from **blavaan**. May also be
#' a data frame with posterior samples, however, `as_draws` must be set to
#' `TRUE` (else, for data frames `NULL` is returned).
#' @param ci Credible Interval (CI) level. Default to `0.95` (`95%`). See
#' [bayestestR::ci()] for further details.
#' @param group_level Logical, for multilevel models (i.e. models with random
#' effects) and when `effects = "random"`, return the parameters for each group
#' level from random effects only. If `group_level = FALSE` (the default), also
#' information on SD and COR are returned. Note that this argument is superseded
#' by the new options for the `effects` argument. `effects = "grouplevel"` should
#' be used instead of `group_level = TRUE`.
#' @param component Which type of parameters to return, such as parameters for the
#' conditional model, the zero-inflation part of the model, the dispersion
#' term, or other auxiliary parameters be returned? Applies to models with
#' zero-inflation and/or dispersion formula, or if parameters such as `sigma`
#' should be included. May be abbreviated. Note that the *conditional*
#' component is also called *count* or *mean* component, depending on the
#' model. There are three convenient shortcuts: `component = "all"` returns
#' all possible parameters. If `component = "location"`, location parameters
#' such as `conditional`, `zero_inflated`, or `smooth_terms`, are returned
#' (everything that are fixed or random effects - depending on the `effects`
#' argument - but no auxiliary parameters). For `component = "distributional"`
#' (or `"auxiliary"`), components like `sigma`, `dispersion`, or `beta`
#' (and other auxiliary parameters) are returned.
#' @param as_draws Logical, if `TRUE` and `model` is of class `data.frame`,
#' the data frame is treated as posterior samples and handled similar to
#' Bayesian models. All arguments in `...` are passed to
#' `model_parameters.draws()`.
#' @param vcov `NULL` (the default) or `"IJ"`. With `"IJ"`, the posterior draws
#' of the population-level (fixed effect, conditional) coefficients are
#' rescaled so that their covariance equals the infinitesimal jackknife (IJ)
#' covariance, a model-robust (sandwich-type) covariance. All summaries of
#' these coefficients (centrality, dispersion, CI, `pd`, ROPE) are computed
#' from the adjusted draws. Other parameters, `ESS` and `Rhat` are not
#' adjusted. Only supported for **rstanarm** and **brms** models that provide
#' [`rstantools::log_lik()`], with `effects = "fixed"` or `"all"`. It cannot be
#' combined with `standardize`, Bayes factors or support intervals. See
#' 'Robust covariance for Bayesian models'.
#' @param vcov_args `NULL` or a list with the element `cluster`, a vector with
#' one value per observation or a one-sided formula (such as `~group`) that is
#' evaluated in the model data. A formula can use variables that are not part of
#' the model only for **rstanarm** models fitted with a `data` argument,
#' otherwise pass a vector. With `cluster`, the IJ is computed for cluster-level
#' contributions. Only used if `vcov = "IJ"`.
#' @inheritParams model_parameters.default
#' @inheritParams bayestestR::describe_posterior
#' @inheritParams insight::get_parameters
#'
#' @seealso [insight::standardize_names()] to rename columns into a consistent,
#' standardized naming scheme.
#'
#' @section Robust covariance for Bayesian models:
#' For `vcov = "IJ"`, let `theta` be the `S x p` matrix of posterior draws of
#' the population-level coefficients and `ll` the `S x n` matrix of pointwise
#' log-likelihood draws. The covariance `c_i` of `theta` with the `i`th column
#' of `ll` is the influence of observation `i` on the posterior mean. The IJ
#' covariance is the sum of the outer products of the centered `c_i`. For
#' cluster-robust estimates, the `c_i` are summed within clusters first. The
#' draws are then transformed to `theta_bar + (theta - theta_bar) A'`, with
#' `A = V_IJ^(1/2) V_post^(-1/2)` (symmetric matrix square roots), so that their
#' covariance is `V_IJ`. For models with flat priors, `V_IJ` converges to the
#' HC0 sandwich covariance. The IJ treats observations (or clusters) as
#' independent. It is a large-sample estimate and, like HC0, can be too small
#' in small samples.
#'
#' References:
#' - Szpiro AA, Rice KM, Lumley T (2010). Model-robust regression and a
#'   Bayesian "sandwich" estimator. Annals of Applied Statistics, 4(4),
#'   2099-2113.
#' - Giordano R, Broderick T (2023). The Bayesian infinitesimal jackknife for
#'   variance. arXiv:2305.06466.
#' - Mueller UK (2013). Risk of Bayesian inference in misspecified models, and
#'   the sandwich covariance matrix. Econometrica, 81(5), 1805-1849.
#'
#' @note When `standardize = "refit"`, columns `diagnostic`, `bf_prior` and
#' `priors` refer to the *original* `model`. If `model` is a data frame,
#' arguments `diagnostic`, `bf_prior` and `priors` are ignored.
#'
#' For **blavaan** models, `standardize` accepts `TRUE`, `"all"` (or
#' `"std.all"`), `"latent"` (or `"std.lv"`), and `"no_exogenous"` (or
#' `"std.nox"`). Returned parameters summarize the standardized posterior draws
#' for the matching `type` (see [`blavaan::standardizedPosterior()`]), omitting
#' `ESS` and `Rhat`. This requires package **insight** (>= 1.6.0). When
#' `verbose = TRUE`, a warning is issued if `"no_exogenous"` / `"std.nox"`
#' produces estimates identical to `"std.all"`. Any other unrecognized value
#' (aside from `FALSE` or `NULL`) returns unstandardized parameters and triggers
#' a warning when `verbose = TRUE`. The output drops parameters with fixed or
#' constant standardized draws, such as the standardized variances of exogenous
#' latent variables. It also drops tests that depend on the scale of the
#' parameters: `p_significance`, the ROPE tests and Bayes factors.
#' `ci_method = "si"` raises an error. When `verbose = TRUE`, `print()` adds a
#' line that names the standardization type. Also when `verbose = TRUE`, an
#' explicit `diagnostic` other than `NULL`, `FALSE` or `"none"` triggers a warning,
#' because the standardized draws carry no chain information.
#'
#' There is also a
#' [`plot()`-method](https://easystats.github.io/see/articles/parameters.html)
#' implemented in the [**see**-package](https://easystats.github.io/see/).
#'
#' @inheritSection model_parameters Confidence intervals and approximation of degrees of freedom
#'
#' @inheritSection model_parameters.zcpglm Model components
#'
#' @examplesIf require("rstanarm")
#' \donttest{
#' library(parameters)
#' model <- suppressWarnings(stan_glm(
#'   Sepal.Length ~ Petal.Length * Species,
#'   data = iris, iter = 500, refresh = 0
#' ))
#' model_parameters(model)
#' }
#' @return A data frame of indices related to the model's parameters.
#' @export
model_parameters.brmsfit <- function(
  model,
  centrality = "median",
  dispersion = FALSE,
  ci = 0.95,
  ci_method = "eti",
  test = "pd",
  rope_range = "default",
  rope_ci = 0.95,
  bf_prior = NULL,
  diagnostic = c("ESS", "Rhat"),
  priors = FALSE,
  effects = "fixed",
  component = "all",
  exponentiate = FALSE,
  standardize = NULL,
  group_level = FALSE,
  keep = NULL,
  drop = NULL,
  vcov = NULL,
  vcov_args = NULL,
  verbose = TRUE,
  ...
) {
  modelinfo <- insight::model_info(model, verbose = FALSE)
  ij_args <- .bayes_ij_args(
    model,
    vcov = vcov,
    vcov_args = vcov_args,
    standardize = standardize,
    effects = effects,
    test = test,
    ci_method = ci_method,
    verbose = verbose
  )
  if (!is.null(ij_args) && isTRUE(modelinfo$is_meta)) {
    insight::format_error("`vcov = \"IJ\"` is not supported for Bayesian meta-analysis models.")
  }
  ij <- if (!is.null(ij_args)) .bayes_ij(model, ij_args$cluster)

  # Bayesian meta analysis

  if (!insight::is_multivariate(model) && isTRUE(modelinfo$is_meta)) {
    params <- .model_parameters_brms_meta(
      model,
      centrality = centrality,
      dispersion = dispersion,
      ci = ci,
      ci_method = ci_method,
      test = test,
      rope_range = rope_range,
      rope_ci = rope_ci,
      diagnostic = diagnostic,
      priors = priors,
      exponentiate = exponentiate,
      standardize = standardize,
      keep_parameters = keep,
      drop_parameters = drop,
      ...
    )
  } else if (effects %in% c("total", "random_total")) {
    # group level total effects (coef())
    params <- .group_level_total(
      model,
      centrality,
      dispersion,
      ci,
      ci_method,
      test,
      rope_range,
      rope_ci,
      ...
    )
    params$Effects <- "total"
    class(params) <- c("parameters_coef", "see_parameters_coef", class(params))
  } else {
    # update argument
    if (effects == "random" && group_level) {
      effects <- "grouplevel"
    }
    # Processing
    params <- .extract_parameters_bayesian(
      model,
      centrality = centrality,
      dispersion = dispersion,
      ci = ci,
      ci_method = ci_method,
      test = test,
      rope_range = rope_range,
      rope_ci = rope_ci,
      bf_prior = bf_prior,
      diagnostic = diagnostic,
      priors = priors,
      effects = effects,
      component = component,
      standardize = standardize,
      keep_parameters = keep,
      drop_parameters = drop,
      verbose = verbose,
      ij = ij,
      ...
    )

    # add prettified names as attribute. Furthermore, group column is added
    params <- .add_pretty_names(params, model)

    # exponentiate coefficients and SE/CI, if requested
    params <- .exponentiate_parameters(params, model, exponentiate)

    params <- .add_model_parameters_attributes(
      params,
      model,
      ci,
      exponentiate,
      ci_method = ci_method,
      group_level = group_level,
      effects = effects,
      modelinfo = modelinfo,
      verbose = verbose,
      ...
    )

    if (!is.null(ij)) {
      params <- .bayes_ij_footer(params, ij, ij_args$cluster)
    }

    attr(params, "parameter_info") <- .get_cleaned_parameters(params, model)
    attr(params, "object_name") <- insight::safe_deparse_symbol(substitute(model))
    attr(params, "dpars") <- insight::find_auxiliary(model, verbose = FALSE)
    class(params) <- unique(c("parameters_model", "see_parameters_model", class(params)))
  }

  params
}


# brms meta analysis -------

.model_parameters_brms_meta <- function(
  model,
  centrality = "median",
  dispersion = FALSE,
  ci = 0.95,
  ci_method = "eti",
  test = "pd",
  rope_range = "default",
  rope_ci = 0.95,
  diagnostic = c("ESS", "Rhat"),
  priors = FALSE,
  exponentiate = FALSE,
  standardize = NULL,
  keep_parameters = NULL,
  drop_parameters = NULL,
  verbose = TRUE,
  ...
) {
  # parameters
  smd <- insight::get_parameters(model, effects = "fixed", component = "conditional")
  studies <- insight::get_parameters(model, effects = "random", parameters = "^(?!sd_)")
  studies[] <- lapply(studies, function(i) i + smd[[1]])
  tau <- insight::get_parameters(model, effects = "random", parameters = "^sd_")

  params <- bayestestR::describe_posterior(
    cbind(studies, smd),
    centrality = centrality,
    dispersion = dispersion,
    ci = ci,
    ci_method = ci_method,
    test = test,
    rope_range = rope_range,
    rope_ci = rope_ci,
    ...
  )

  params_diagnostics <- bayestestR::diagnostic_posterior(
    model,
    effects = "all",
    diagnostic = diagnostic,
    ...
  )

  params_tau <- bayestestR::describe_posterior(
    tau,
    centrality = centrality,
    dispersion = dispersion,
    ci = ci,
    ci_method = ci_method,
    test = test,
    rope_range = rope_range,
    rope_ci = rope_ci,
    ...
  )

  # add weights
  params$Weight <- 1 / c(insight::get_response(model)[[2]], NA)

  # merge description with diagnostic
  params <- merge(
    params,
    params_diagnostics,
    by = "Parameter",
    all.x = TRUE,
    sort = FALSE
  )

  # Renaming
  re_name <- insight::find_random(model, flatten = TRUE)

  study_names <- gsub(sprintf("r_%s\\[(.*)\\]", re_name[1]), "\\1", colnames(studies))
  # replace dots by white space
  study_names <- gsub(".", " ", study_names, fixed = TRUE)
  # remove "Intercept"
  study_names <- insight::trim_ws(gsub(",Intercept", "", study_names, fixed = TRUE))

  # components
  params$Component <- "Studies"
  params_tau$Component <- "tau"

  # merge with tau
  params <- merge(params, params_tau, all = TRUE, sort = FALSE)

  cleaned_parameters <- stats::setNames(
    c("Overall", study_names, "tau"),
    params$Parameter
  )

  # reorder columns
  ci_column <- which(colnames(params) == "CI_high")
  weight_column <- which(colnames(params) == "Weight")
  first_cols <- c(1:ci_column, weight_column)
  params <- params[, c(first_cols, seq_len(ncol(params))[-first_cols])]

  # filter parameters, if requested
  if (!is.null(keep_parameters) || !is.null(drop_parameters)) {
    params <- .filter_parameters(
      params,
      keep = keep_parameters,
      drop = drop_parameters,
      verbose = verbose
    )
  }

  # add attributes
  attr(params, "tau") <- params_tau
  attr(params, "pretty_names") <- cleaned_parameters
  attr(params, "cleaned_parameters") <- cleaned_parameters
  attr(params, "ci") <- ci
  attr(params, "ci_method") <- ci_method
  attr(params, "exponentiate") <- exponentiate
  attr(params, "model_class") <- class(model)
  attr(params, "is_bayes_meta") <- TRUE
  attr(params, "study_weights") <- params$Weight
  attr(params, "data") <- cbind(studies, smd, tau)

  class(params) <- unique(c(
    "parameters_brms_meta",
    "see_parameters_brms_meta",
    class(params)
  ))
  params
}


#' @export
standard_error.brmsfit <- function(model, effects = "fixed", component = "all", ...) {
  params <- insight::get_parameters(model, effects = effects, component = component, ...)

  .data_frame(
    Parameter = colnames(params),
    SE = unname(sapply(params, stats::sd, na.rm = TRUE))
  )
}


#' @export
p_value.brmsfit <- p_value.BFBayesFactor
