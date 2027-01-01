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
                                     vcov = NULL,
                                     vcov_args = NULL,
                                     verbose = TRUE,
                                     ...) {
  # for coef(), we don't need all the attributes and just stop here
  if (effects %in% c("total", "random_total")) {
    if (!is.null(vcov)) {
      insight::format_error("`vcov` is not supported for `effects = \"total\"`.")
    }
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

  # infinitesimal jackknife adjustment of the fixed effects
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
  ij <- if (!is.null(ij_args)) .bayes_ij(model, ij_args$cluster)

  # random effect SDs and correlations, computed from the Sigma[] draws
  random_sd <- NULL
  ran_info <- NULL
  if (effects %in% c("all", "random", "random_variance")) {
    ran_info <- .stanreg_random_info(model)
  }

  if (is.null(ran_info)) {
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
      ij = ij,
      ...
    )
  } else {
    # refit once, so that fixed and random rows come from the same model
    model_fit <- model
    if (isTRUE(standardize == "refit")) {
      model_fit <- datawizard::standardize(model, verbose = verbose)
      standardize <- NULL
    }
    # prior model for Bayes factors and support intervals, sampled once
    needs_prior <- any(
      c("all", "bf", "bayesfactor", "bayes_factor") %in% tolower(test)
    ) ||
      "si" %in% tolower(ci_method)
    if (needs_prior && is.null(bf_prior)) {
      bf_prior <- suppressMessages(bayestestR::unupdate(model_fit))
    }
    # a list of ROPE ranges is given in the order of the fixed effects and
    # the Sigma[] parameters
    rope_fixed <- rope_random <- rope_range
    if (is.list(rope_range)) {
      model_pars <- insight::find_parameters(
        model_fit,
        effects = "all",
        flatten = FALSE
      )
      n_fixed <- length(unlist(model_pars[names(model_pars) != "random"]))
      n_sigma <- length(model_pars$random)
      sigma_pos <- match(ran_info$Source, model_pars$random)
      if (effects == "all" && length(rope_range) == n_fixed + n_sigma) {
        rope_fixed <- rope_range[seq_len(n_fixed)]
        rope_random <- rope_range[n_fixed + sigma_pos]
      } else if (effects != "all" && length(rope_range) == n_sigma) {
        rope_random <- rope_range[sigma_pos]
      }
    }

    random_sd <- .stanreg_random_sd(
      model_fit,
      ran_info,
      centrality = centrality,
      dispersion = dispersion,
      ci = ci,
      ci_method = ci_method,
      test = test,
      rope_range = rope_random,
      rope_ci = rope_ci,
      bf_prior = bf_prior,
      diagnostic = diagnostic,
      verbose = verbose,
      ...
    )

    if (effects == "all") {
      params <- .extract_parameters_bayesian(
        model_fit,
        centrality = centrality,
        dispersion = dispersion,
        ci = ci,
        ci_method = ci_method,
        test = test,
        rope_range = rope_fixed,
        rope_ci = rope_ci,
        bf_prior = bf_prior,
        diagnostic = diagnostic,
        priors = priors,
        effects = "fixed",
        standardize = standardize,
        verbose = verbose,
        ij = ij,
        ...
      )
      params <- .bind_stanreg_random_sd(params, random_sd)
    } else {
      params <- random_sd
      attr(params, "is_bayesian") <- TRUE
    }
    # filter fixed and random rows together
    if (!is.null(keep) || !is.null(drop)) {
      old_attributes <- attributes(params)
      params <- .filter_parameters(
        params,
        keep = keep,
        drop = drop,
        verbose = verbose
      )
      attributes(params) <- utils::modifyList(
        old_attributes,
        list(names = colnames(params), row.names = seq_len(nrow(params)))
      )
    }
  }

  ## TODO: can we use the regular pretty-name-formatting?
  params <- .add_pretty_names(params, model)
  if (!is.null(random_sd)) {
    # SD and Cor rows are not model parameters, so they have no cleaned names
    ran_rows <- params$Effects == "random"
    pretty_labels <- attr(params, "pretty_names")
    pretty_labels[ran_rows] <- params$Parameter[ran_rows]
    names(pretty_labels) <- params$Parameter
    attr(params, "cleaned_parameters") <- pretty_labels
    attr(params, "pretty_names") <- pretty_labels
  }

  # exponentiate coefficients and SE/CI, if requested; SDs and correlations
  # of random effects are not exponentiated, as for other mixed models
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

  if (!is.null(ij)) {
    params <- .bayes_ij_footer(params, ij, ij_args$cluster)
  }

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
# "Group".

# One row for each SD and Cor: its label, its group, the Sigma[] parameter it
# comes from ("Source"), and the variances it needs ("Var1", "Var2"). Returns
# NULL if the model has no Sigma[] parameters.
.stanreg_random_info <- function(model) {
  cnms <- .safe(model$glmod$reTrms$cnms)
  if (is.null(cnms) || !length(cnms)) {
    return(NULL)
  }
  sigma_name <- function(group, a, b) sprintf("Sigma[%s:%s,%s]", group, a, b)
  term_label <- function(x) gsub("(Intercept)", "Intercept", x, fixed = TRUE)

  out <- list()
  for (i in seq_along(cnms)) {
    group <- names(cnms)[i]
    group_terms <- cnms[[i]]
    for (j in seq_along(group_terms)) {
      out[[length(out) + 1]] <- data.frame(
        Parameter = paste0("SD (", term_label(group_terms[j]), ")"),
        Group = group,
        Source = sigma_name(group, group_terms[j], group_terms[j]),
        Var1 = sigma_name(group, group_terms[j], group_terms[j]),
        Var2 = NA_character_,
        stringsAsFactors = FALSE
      )
    }
    for (j in seq_along(group_terms)) {
      for (k in seq_along(group_terms)) {
        if (k <= j) {
          next
        }
        out[[length(out) + 1]] <- data.frame(
          Parameter = paste0(
            "Cor (",
            term_label(group_terms[j]),
            "~",
            term_label(group_terms[k]),
            ")"
          ),
          Group = group,
          Source = sigma_name(group, group_terms[k], group_terms[j]),
          Var1 = sigma_name(group, group_terms[j], group_terms[j]),
          Var2 = sigma_name(group, group_terms[k], group_terms[k]),
          stringsAsFactors = FALSE
        )
      }
    }
  }
  out <- do.call(rbind, out)
  model_pars <- .safe(names(model$stanfit))
  if (is.null(model_pars) || !all(out$Source %in% model_pars)) {
    return(NULL)
  }
  out
}


# SD and Cor draws as a posterior::draws_array, with one chain for models not
# fit with MCMC
.stanreg_random_draws <- function(model, ran_info) {
  if (identical(model$algorithm, "sampling")) {
    draws <- as.array(model)
  } else {
    draws <- as.matrix(model)
    draws <- array(
      draws,
      dim = c(nrow(draws), 1L, ncol(draws)),
      dimnames = list(NULL, NULL, colnames(draws))
    )
  }
  ran_draws <- lapply(seq_len(nrow(ran_info)), function(i) {
    if (is.na(ran_info$Var2[i])) {
      sqrt(draws[,, ran_info$Var1[i]])
    } else {
      draws[,, ran_info$Source[i]] /
        sqrt(draws[,, ran_info$Var1[i]] * draws[,, ran_info$Var2[i]])
    }
  })
  # temporary names, because labels repeat across groups
  out <- array(
    unlist(ran_draws),
    dim = c(dim(draws)[1:2], nrow(ran_info)),
    dimnames = list(NULL, NULL, paste0(".ran_sd_", seq_len(nrow(ran_info))))
  )
  posterior::as_draws_array(out)
}


.stanreg_random_sd <- function(
  model,
  ran_info,
  centrality = "median",
  dispersion = FALSE,
  ci = 0.95,
  ci_method = "eti",
  test = "pd",
  rope_range = "default",
  rope_ci = 0.95,
  bf_prior = NULL,
  diagnostic = c("ESS", "Rhat"),
  verbose = TRUE,
  ...
) {
  insight::check_if_installed("posterior")
  ran_array <- .stanreg_random_draws(model, ran_info)
  ran_names <- posterior::variables(ran_array)

  # prior draws of the SDs and correlations, for Bayes factors
  prior_array <- NULL
  if (!is.null(bf_prior)) {
    if (!inherits(bf_prior, "stanreg")) {
      bf_prior <- suppressMessages(bayestestR::unupdate(model))
    }
    prior_array <- .stanreg_random_draws(bf_prior, ran_info)
  }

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
    bf_prior = prior_array,
    verbose = verbose,
    ...
  )
  params <- as.data.frame(params)
  if (length(ci) > 1) {
    params <- datawizard::reshape_ci(params)
  }
  params <- params[match(ran_names, params$Parameter), , drop = FALSE]

  # convergence diagnostics of the SD and Cor draws; models not fit with MCMC
  # have none
  if (!is.null(diagnostic) && identical(model$algorithm, "sampling")) {
    if ("all" %in% diagnostic) {
      diagnostic <- c("ESS", "ESS_bulk", "Rhat", "MCSE")
    }
    diag_draws <- posterior::summarise_draws(
      ran_array,
      Rhat = posterior::rhat,
      ESS_tail = posterior::ess_tail,
      ESS_bulk = posterior::ess_bulk,
      MCSE = if (identical(centrality, "mean")) {
        posterior::mcse_mean
      } else {
        posterior::mcse_median
      }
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

  params$Parameter <- ran_info$Parameter
  params$Effects <- "random"
  params$Group <- ran_info$Group

  if (
    "CI" %in%
      names(params) &&
      insight::has_single_value(params$CI, remove_na = TRUE)
  ) {
    params$CI <- NULL
  }
  if (
    "ROPE_CI" %in%
      names(params) &&
      insight::has_single_value(params$ROPE_CI, remove_na = TRUE)
  ) {
    params$ROPE_CI <- NULL
  }
  params$ROPE_low <- NULL
  params$ROPE_high <- NULL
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
