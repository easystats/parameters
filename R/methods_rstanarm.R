#' @export
model_parameters.stanreg <- function(model,
                                     centrality = "median",
                                     dispersion = FALSE,
                                     ci = 0.95,
                                     ci_method = "eti",
                                     test = "pd",
                                     rope_range = "default",
                                     rope_ci = 0.95,
                                     bf_prior = NULL,
                                     diagnostic = c("ESS", "Rhat"),
                                     priors = TRUE,
                                     effects = "fixed",
                                     exponentiate = FALSE,
                                     standardize = NULL,
                                     group_level = FALSE,
                                     keep = NULL,
                                     drop = NULL,
                                     verbose = TRUE,
                                     ...) {
  # for coef(), we don't need all the attributes and just stop here
  if (effects %in% c("total", "random_total")) {
    params <- .group_level_total(model)
    params$Effects <- "total"
    class(params) <- c("parameters_coef", "see_parameters_coef", class(params))
    return(params)
  }

  # adjust arguments
  if (effects == "random" && group_level) {
    effects <- "grouplevel"
  }
  if (effects == "grouplevel") {
    priors <- FALSE
  }

  # random effect SDs and correlations, computed from the Sigma[] draws
  random_sd <- NULL
  if (effects %in% c("all", "random", "random_variance")) {
    random_sd <- .stanreg_random_sd(
      model,
      centrality = centrality,
      dispersion = dispersion,
      ci = ci,
      ci_method = ci_method,
      test = test,
      rope_range = rope_range,
      rope_ci = rope_ci,
      diagnostic = diagnostic,
      keep = keep,
      drop = drop,
      verbose = verbose,
      ...
    )
  }

  # Processing
  if (is.null(random_sd)) {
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
      standardize = standardize,
      keep_parameters = keep,
      drop_parameters = drop,
      verbose = verbose,
      ...
    )
  } else if (effects == "all") {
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
      effects = "fixed",
      standardize = standardize,
      keep_parameters = keep,
      drop_parameters = drop,
      verbose = verbose,
      ...
    )
    params <- .bind_stanreg_random_sd(params, random_sd)
  } else {
    params <- random_sd
    attr(params, "is_bayesian") <- TRUE
  }

  ## TODO: can we use the regular pretty-name-formatting?
  params <- .add_pretty_names(params, model)
  if (!is.null(random_sd)) {
    # SD and Cor rows are not model parameters, so they have no cleaned names
    ran_rows <- params$Effects == "random"
    pretty <- attr(params, "pretty_names")
    pretty[ran_rows] <- params$Parameter[ran_rows]
    names(pretty) <- params$Parameter
    attr(params, "cleaned_parameters") <- pretty
    attr(params, "pretty_names") <- pretty
  }

  # exponentiate coefficients and SE/CI, if requested; SDs and correlations
  # of random effects are not on the link scale, so they stay as they are
  if (is.null(random_sd)) {
    params <- .exponentiate_parameters(params, model, exponentiate)
  } else {
    fixed_rows <- params$Effects != "random"
    if (any(fixed_rows)) {
      params[fixed_rows, ] <- .exponentiate_parameters(
        params[fixed_rows, , drop = FALSE],
        model,
        exponentiate
      )
    }
  }

  params <- .add_model_parameters_attributes(
    params,
    model,
    ci,
    exponentiate,
    ci_method = ci_method,
    group_level = group_level,
    effects = effects,
    verbose = verbose,
    ...
  )

  attr(params, "parameter_info") <- .get_cleaned_parameters(params, model)
  attr(params, "object_name") <- insight::safe_deparse_symbol(substitute(model))
  class(params) <- c("parameters_model", "see_parameters_model", class(params))

  params
}


#' @export
model_parameters.stanmvreg <- function(model,
                                       centrality = "median",
                                       dispersion = FALSE,
                                       ci = 0.95,
                                       ci_method = "eti",
                                       test = "pd",
                                       rope_range = "default",
                                       rope_ci = 0.95,
                                       bf_prior = NULL,
                                       diagnostic = c("ESS", "Rhat"),
                                       priors = TRUE,
                                       effects = "fixed",
                                       standardize = NULL,
                                       group_level = FALSE,
                                       keep = NULL,
                                       drop = NULL,
                                       verbose = TRUE,
                                       ...) {
  if (utils::packageVersion("insight") > "1.2.0" && effects == "random" && group_level) {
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
    standardize = standardize,
    keep_parameters = keep,
    drop_parameters = drop,
    verbose = verbose,
    ...
  )

  params$Parameter <- gsub("^(.*)\\|(.*)", "\\2", params$Parameter)
  params <- .add_pretty_names(params, model)

  attr(params, "ci") <- ci
  attr(params, "object_name") <- insight::safe_deparse_symbol(substitute(model))
  class(params) <- c("parameters_model", "see_parameters_model", class(params))

  params
}


# rstanarm stores the random effects as variances and covariances (Sigma[]).
# We return their SDs and correlations instead, computed per draw, labeled
# like lme4 ("SD (Intercept)", "Cor (Intercept~Days)") with the group in
# "Group". Returns NULL if the model has no Sigma[] draws.
.stanreg_random_sd <- function(
  model,
  centrality = "median",
  dispersion = FALSE,
  ci = 0.95,
  ci_method = "eti",
  test = "pd",
  rope_range = "default",
  rope_ci = 0.95,
  diagnostic = c("ESS", "Rhat"),
  keep = NULL,
  drop = NULL,
  verbose = TRUE,
  ...
) {
  cnms <- .safe(model$glmod$reTrms$cnms)
  if (is.null(cnms)) {
    return(NULL)
  }
  draws <- as.array(model)
  sigma_name <- function(group, a, b) sprintf("Sigma[%s:%s,%s]", group, a, b)
  term_label <- function(x) gsub("(Intercept)", "Intercept", x, fixed = TRUE)

  ran_draws <- list()
  ran_info <- list()
  for (i in seq_along(cnms)) {
    group <- names(cnms)[i]
    terms <- cnms[[i]]
    variances <- lapply(terms, function(tm) sigma_name(group, tm, tm))
    if (!all(unlist(variances) %in% dimnames(draws)[[3]])) {
      return(NULL)
    }
    sds <- lapply(variances, function(v) sqrt(draws[, , v]))
    for (j in seq_along(terms)) {
      ran_draws[[length(ran_draws) + 1]] <- sds[[j]]
      ran_info[[length(ran_info) + 1]] <- c(paste0("SD (", term_label(terms[j]), ")"), group)
    }
    for (j in seq_along(terms)) {
      for (k in seq_along(terms)) {
        if (k <= j) {
          next
        }
        covariance <- sigma_name(group, terms[k], terms[j])
        if (!covariance %in% dimnames(draws)[[3]]) {
          return(NULL)
        }
        ran_draws[[length(ran_draws) + 1]] <- draws[, , covariance] / (sds[[j]] * sds[[k]])
        ran_info[[length(ran_info) + 1]] <- c(
          paste0("Cor (", term_label(terms[j]), "~", term_label(terms[k]), ")"),
          group
        )
      }
    }
  }
  if (!length(ran_draws)) {
    return(NULL)
  }

  insight::check_if_installed("posterior")
  # temporary names, because labels repeat across groups
  ran_names <- paste0(".ran_sd_", seq_along(ran_draws))
  ran_array <- array(
    unlist(ran_draws),
    dim = c(dim(draws)[1:2], length(ran_draws)),
    dimnames = list(NULL, NULL, ran_names)
  )
  ran_array <- posterior::as_draws_array(ran_array)

  # use the model's ROPE, like the fixed effects
  if (identical(rope_range, "default")) {
    rope_range <- bayestestR::rope_range(model, verbose = FALSE)
  }

  params <- bayestestR::describe_posterior(
    ran_array,
    centrality = centrality,
    dispersion = dispersion,
    ci = ci,
    ci_method = ci_method,
    test = test,
    rope_range = rope_range,
    rope_ci = rope_ci,
    verbose = verbose,
    ...
  )
  params <- as.data.frame(params)
  if (length(ci) > 1) {
    params <- datawizard::reshape_ci(params)
  }
  params <- params[match(ran_names, params$Parameter), , drop = FALSE]

  # convergence diagnostics of the SD and Cor draws
  if (!is.null(diagnostic)) {
    if ("all" %in% diagnostic) {
      diagnostic <- c("ESS", "ESS_bulk", "Rhat", "MCSE")
    }
    diag_draws <- posterior::summarise_draws(
      ran_array,
      Rhat = posterior::rhat,
      ESS_tail = posterior::ess_tail,
      ESS_bulk = posterior::ess_bulk,
      MCSE = if (identical(centrality, "mean")) posterior::mcse_mean else posterior::mcse_median
    )
    if ("Rhat" %in% diagnostic) {
      params$Rhat <- diag_draws$Rhat
    }
    if ("ESS" %in% diagnostic) {
      params$ESS_tail <- round(diag_draws$ESS_tail)
    }
    if ("ESS_bulk" %in% diagnostic) {
      params$ESS_bulk <- round(diag_draws$ESS_bulk)
    }
    if ("MCSE" %in% diagnostic) {
      params$MCSE <- diag_draws$MCSE
    }
  }

  ran_info <- do.call(rbind, ran_info)
  params$Parameter <- ran_info[, 1]
  params$Effects <- "random"
  params$Group <- ran_info[, 2]

  if ("CI" %in% names(params) && insight::has_single_value(params$CI, remove_na = TRUE)) {
    params$CI <- NULL
  }
  if (
    "ROPE_CI" %in% names(params) && insight::has_single_value(params$ROPE_CI, remove_na = TRUE)
  ) {
    params$ROPE_CI <- NULL
  }
  params$ROPE_low <- NULL
  params$ROPE_high <- NULL

  if (!is.null(keep) || !is.null(drop)) {
    params <- .filter_parameters(params, keep = keep, drop = drop, verbose = verbose)
  }
  rownames(params) <- NULL
  params
}


# add the SD and Cor rows below the fixed effects, keeping the attributes of
# the fixed effects
.bind_stanreg_random_sd <- function(params, random_sd) {
  if (is.null(random_sd) || !nrow(random_sd)) {
    return(params)
  }
  params$Effects <- "fixed"
  params$Group <- ""
  for (i in setdiff(colnames(params), colnames(random_sd))) {
    random_sd[[i]] <- NA
  }
  for (i in setdiff(colnames(random_sd), colnames(params))) {
    params[[i]] <- NA
  }
  out <- rbind(as.data.frame(params), random_sd[colnames(params)])
  attributes(out) <- utils::modifyList(
    attributes(params),
    list(names = colnames(out), row.names = seq_len(nrow(out)))
  )
  out
}


#' @export
standard_error.stanreg <- standard_error.brmsfit


#' @export
standard_error.mvstanreg <- standard_error.brmsfit


#' @export
p_value.stanreg <- p_value.BFBayesFactor
