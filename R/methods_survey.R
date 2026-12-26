# model_parameters -----------------------------------------

#' @export
model_parameters.svyglm <- function(
  model,
  ci = 0.95,
  ci_method = NULL,
  bootstrap = FALSE,
  iterations = 1000,
  standardize = NULL,
  exponentiate = FALSE,
  p_adjust = NULL,
  include_info = getOption("parameters_info", FALSE),
  keep = NULL,
  drop = NULL,
  verbose = TRUE,
  ...
) {
  # default CI method, bootstrapping uses the design-based replicate bootstrap
  if (is.null(ci_method)) {
    ci_method <- if (isTRUE(bootstrap)) "quantile" else "wald"
  }

  if (insight::n_obs(model) > 1e4 && identical(ci_method, "likelihood")) {
    insight::format_alert(
      "Likelihood confidence intervals may take longer time to compute. Use 'ci_method=\"wald\"' for faster computation of CIs." # nolint
    )
  }

  # validation check, warn if unsupported argument is used.
  dot_args <- .check_dots(
    dots = list(...),
    not_allowed = c("vcov", "vcov_args"),
    class(model)[1],
    verbose = verbose
  )

  fun_args <- list(
    model,
    ci = ci,
    ci_method = ci_method,
    bootstrap = bootstrap,
    iterations = iterations,
    standardize = standardize,
    exponentiate = exponentiate,
    p_adjust = p_adjust,
    keep_parameters = keep,
    drop_parameters = drop,
    include_info = include_info,
    verbose = verbose
  )
  fun_args <- c(fun_args, dot_args)
  out <- do.call(".model_parameters_generic", fun_args)

  attr(out, "object_name") <- insight::safe_deparse_symbol(substitute(model))
  out
}

#' @export
model_parameters.svyolr <- model_parameters.glm


# bootstrap_model -----------------------------------------

#' @rdname bootstrap_model
#' @export
bootstrap_model.svyglm <- function(model, iterations = 1000, verbose = FALSE, ...) {
  .bootstrap_survey(model, iterations = iterations, verbose = verbose)
}


#' @rdname bootstrap_model
#' @export
bootstrap_model.svyolr <- bootstrap_model.svyglm


# replicate-weight bootstrap for models fitted with survey::svyglm() and
# survey::svyolr(). Resampling cases would ignore the sampling design, so the
# design is converted to a bootstrap replicate-weights design (the bootstrap of
# Canty and Davison, see ?survey::as.svrepdesign), and the model is refitted
# with each set of replicate weights.
.bootstrap_survey <- function(model, iterations = 1000, verbose = FALSE) {
  insight::check_if_installed("survey")

  if (inherits(model, c("svyglm.nb", "svyglm.zip"))) {
    insight::format_error(paste0(
      "Bootstrapping is not available for models of class `",
      class(model)[1],
      "`."
    ))
  }

  design <- model$survey.design
  if (inherits(design, "svyrep.design")) {
    # jackknife, BRR and other replicates are no bootstrap samples, their spread
    # does not measure the sampling variance without the design scale factors
    if (!design$type %in% c("bootstrap", "subbootstrap", "mrbbootstrap")) {
      insight::format_error(paste0(
        "Bootstrapping is not available for replicate-weights designs of type `",
        design$type,
        "`. `model_parameters()` with `bootstrap = FALSE` already uses these replicates. ",
        "To bootstrap, create bootstrap replicates from the original design with ",
        "`survey::as.svrepdesign(type = \"bootstrap\")` and refit the model."
      ))
    }
    # replicate weights are already part of the design, use them
    if (verbose) {
      insight::format_alert(
        "The survey design already has replicate weights. They are used and `iterations` is ignored."
      )
    }
    repdesign <- design
  } else {
    repdesign <- survey::as.svrepdesign(
      design,
      type = "bootstrap",
      replicates = iterations,
      mse = FALSE
    )
  }

  # refit with the replicate-weights design, the model call can use functions
  # that are not attached, so we call the functions from the namespace
  fit_call <- model$call
  fit_call[[1]] <- if (inherits(model, "svyolr")) {
    quote(survey::svyolr)
  } else {
    quote(survey::svyglm)
  }
  fit_call$design <- repdesign
  fit_call$return.replicates <- TRUE
  # evaluate where the model was fitted, so that objects named in the call
  # (e.g. a formula stored in a variable) are found
  fit_env <- .safe(environment(stats::formula(model)))
  if (is.null(fit_env)) {
    fit_env <- globalenv()
  }
  fit <- if (verbose) {
    eval(fit_call, envir = fit_env)
  } else {
    suppressMessages(suppressWarnings(eval(fit_call, envir = fit_env)))
  }

  out <- as.data.frame(fit$replicates)
  # the replicate variance is scale * sum(rscales * (x - mean(x))^2). The scale
  # can differ from 1 / (R - 1), e.g. it is about 2 / (R - 1) with two sampling
  # units per stratum. The replicates are spread around their mean accordingly,
  # such that their SD and quantiles agree with survey::vcov().
  spread <- sqrt(repdesign$scale * repdesign$rscales * (nrow(out) - 1))
  out[] <- lapply(out, function(x) {
    center <- mean(x, na.rm = TRUE)
    center + (x - center) * spread
  })
  out <- out[stats::complete.cases(out), , drop = FALSE]

  # replicates of svyolr models are ordered as coefficients, then intercepts
  if (inherits(model, "svyolr")) {
    out <- out[c(names(model$zeta), names(model$coefficients))]
  }

  parameter_names <- insight::get_parameters(model, verbose = FALSE)$Parameter
  if (length(parameter_names) != ncol(out)) {
    insight::format_error(
      "The number of replicate coefficients does not match the number of model parameters."
    )
  }
  names(out) <- parameter_names

  class(out) <- unique(c("bootstrap_model", "see_bootstrap_model", class(out)))
  attr(out, "original_model") <- model
  out
}


# simulate_model -----------------------------------------

#' @export
simulate_model.svyglm.nb <- simulate_model.default


#' @export
simulate_model.svyglm.zip <- simulate_model.default


# standard erors -----------------------------------------

#' @export
standard_error.svyglm.nb <- function(model, ...) {
  if (!isNamespaceLoaded("survey")) {
    requireNamespace("survey", quietly = TRUE)
  }
  se <- sqrt(diag(stats::vcov(model, stderr = "robust")))
  .data_frame(Parameter = .remove_backticks_from_string(names(se)), SE = as.vector(se))
}


#' @export
standard_error.svyglm.zip <- standard_error.svyglm.nb


#' @export
standard_error.svyglm <- function(model, ...) {
  vc <- insight::get_varcov(model)
  .data_frame(
    Parameter = .remove_backticks_from_string(row.names(vc)),
    SE = as.vector(sqrt(diag(vc)))
  )
}


#' @export
standard_error.svyolr <- standard_error.polr


# confidence intervals -----------------------------------

#' @export
ci.svyglm <- function(x, ci = 0.95, method = "wald", ...) {
  method <- match.arg(method, choices = c("wald", "residual", "normal", "likelihood"))
  if (method == "likelihood") {
    out <- lapply(ci, function(i) .ci_likelihood(model = x, ci = i))
    out <- do.call(rbind, out)
  } else {
    out <- .ci_generic(model = x, ci = ci, method = method, ...)
  }

  row.names(out) <- NULL
  out
}

#' @export
ci.svyolr <- ci.polr


# p values -----------------------------------------------

## TODO how to calculate p when ci-method is "likelihood"?

#' @export
p_value.svyglm <- function(model, verbose = TRUE, ...) {
  statistic <- insight::get_statistic(model)
  dof <- insight::get_df(model, type = "residual")
  p <- 2 * stats::pt(-abs(statistic$Statistic), df = dof)
  .data_frame(Parameter = statistic$Parameter, p = as.vector(p))
}


#' @export
p_value.svyolr <- p_value.polr


#' @export
p_value.svyglm.nb <- function(model, ...) {
  if (!isNamespaceLoaded("survey")) {
    requireNamespace("survey", quietly = TRUE)
  }

  est <- stats::coef(model)
  se <- sqrt(diag(stats::vcov(model, stderr = "robust")))
  p <- 2 *
    stats::pt(
      abs(est / se),
      df = insight::get_df(model, type = "wald"),
      lower.tail = FALSE
    )

  .data_frame(Parameter = .remove_backticks_from_string(names(p)), p = as.vector(p))
}


#' @export
p_value.svyglm.zip <- p_value.svyglm.nb


# helper --------------------

.ci_likelihood <- function(model, ci) {
  glm_ci <- tryCatch(
    {
      out <- as.data.frame(
        stats::confint(model, level = ci, method = "likelihood"),
        stringsAsFactors = FALSE
      )
      names(out) <- c("CI_low", "CI_high")

      out$CI <- ci
      out$Parameter <- insight::get_parameters(
        model,
        effects = "fixed",
        component = "conditional"
      )$Parameter

      out <- out[c("Parameter", "CI", "CI_low", "CI_high")]
      rownames(out) <- NULL

      out
    },
    error = function(e) {
      NULL
    }
  )

  if (is.null(glm_ci)) {
    glm_ci <- .ci_generic(model, ci = ci)
  }

  glm_ci
}
