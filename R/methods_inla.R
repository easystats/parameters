#' @export
model_parameters.inla <- function(
  model,
  centrality = "median",
  dispersion = FALSE,
  ci = 0.95,
  ci_method = "eti",
  test = "pd",
  rope_range = "default",
  rope_ci = 0.95,
  priors = TRUE,
  iterations = 4000,
  exponentiate = FALSE,
  keep = NULL,
  drop = NULL,
  verbose = TRUE,
  ...
) {
  # INLA does not return draws. We use the posterior draws of `insight`, and
  # call the `bayestestR` functions on the data frame of draws.
  draws <- insight::get_parameters(model, iterations = iterations, verbose = verbose)

  # the ROPE depends on the model (response SD or link function)
  if (identical(rope_range, "default")) {
    rope_range <- .safe(bayestestR::rope_range(model, verbose = FALSE), "default")
  }

  # Bayes factors need prior draws, which `bayestestR` can simulate for models
  # of class `inla` in recent versions only
  test <- .inla_bayes_factor_test(test, verbose)

  params <- .extract_parameters_bayesian(
    draws,
    centrality = centrality,
    dispersion = dispersion,
    ci = ci,
    ci_method = ci_method,
    test = test$test,
    rope_range = rope_range,
    rope_ci = rope_ci,
    bf_prior = NULL,
    diagnostic = NULL,
    priors = FALSE,
    keep_parameters = keep,
    drop_parameters = drop,
    verbose = verbose,
    ...
  )

  if (test$bf) {
    params <- .inla_add_bayes_factor(params, model, verbose = verbose)
  }
  if (isTRUE(priors)) {
    params <- .inla_add_priors(params, model)
  }

  params <- .add_pretty_names(params, model)

  # exponentiate coefficients and SE/CI, if requested
  params <- .exponentiate_parameters(params, model, exponentiate)

  params <- .add_model_parameters_attributes(
    params,
    model,
    ci,
    exponentiate,
    ci_method = ci_method,
    verbose = verbose,
    ...
  )

  attr(params, "parameter_info") <- insight::clean_parameters(model)
  attr(params, "object_name") <- insight::safe_deparse_symbol(substitute(model))
  class(params) <- unique(c("parameters_model", "see_parameters_model", class(params)))

  params
}


#' @export
standard_error.inla <- function(model, ...) {
  # posterior SD of the fixed effects as reported by INLA
  .data_frame(
    Parameter = rownames(model$summary.fixed),
    SE = unname(model$summary.fixed$sd)
  )
}


#' @export
p_value.inla <- function(model, iterations = 4000, ...) {
  draws <- insight::get_parameters(model, iterations = iterations, verbose = FALSE)
  pd <- bayestestR::p_direction(draws)
  .data_frame(
    Parameter = .remove_backticks_from_string(pd$Parameter),
    p = vapply(pd$pd, bayestestR::convert_pd_to_p, numeric(1))
  )
}


# helpers ------------------------------------------------------------------

# `bayesfactor_parameters()` has an `inla` method in recent versions of bayestestR
.inla_bayes_factor_test <- function(test, verbose = TRUE) {
  bf_names <- c("bf", "bayesfactor", "bayes_factor")
  if (length(test) && "all" %in% test) {
    test <- c("pd", "p_map", "p_rope", "p_significance", "rope", "equivalence_test", "bf")
  }
  has_bf <- length(test) && any(test %in% bf_names)
  if (has_bf && !.inla_has_bayestestr_method()) {
    if (verbose) {
      insight::format_warning(
        "Bayes factors for `inla` models require a newer version of package **bayestestR**.",
        "The Bayes factors were removed from the output."
      )
    }
    has_bf <- FALSE
  }
  list(test = setdiff(test, bf_names), bf = has_bf)
}


.inla_has_bayestestr_method <- function() {
  !is.null(utils::getS3method(
    "bayesfactor_parameters",
    "inla",
    optional = TRUE,
    envir = asNamespace("bayestestR")
  ))
}


.inla_add_bayes_factor <- function(params, model, verbose = TRUE) {
  bf <- .safe(bayestestR::bayesfactor_parameters(model, verbose = FALSE))
  if (is.null(bf)) {
    return(params)
  }
  bf <- data.frame(Parameter = bf$Parameter, BF = as.numeric(bf), stringsAsFactors = FALSE)
  .inla_merge_parameters(params, bf)
}


.inla_add_priors <- function(params, model) {
  priors <- .safe(insight::get_priors(model, verbose = FALSE))
  if (is.null(priors)) {
    return(params)
  }
  colnames(priors)[-1] <- paste0("Prior_", colnames(priors)[-1])
  .inla_merge_parameters(params, priors)
}


# adds columns of `y` to `x` by parameter name and keeps the order of `x`
.inla_merge_parameters <- function(x, y) {
  x$.rowid <- seq_len(nrow(x))
  out <- merge(x, y, by = "Parameter", all.x = TRUE, sort = FALSE)
  out <- out[order(out$.rowid), , drop = FALSE]
  out$.rowid <- NULL
  rownames(out) <- NULL
  # merging drops the Bayesian attribute
  attr(out, "is_bayesian") <- attr(x, "is_bayesian")
  out
}
