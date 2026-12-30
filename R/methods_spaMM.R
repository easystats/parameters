#' @export
model_parameters.HLfit <- function(model, ci = 0.95, effects = "fixed", ...) {
  effects <- insight::validate_argument(effects, c("fixed", "random", "all"))
  # fixed effects use the default method
  if (effects == "fixed") {
    return(model_parameters.default(model, ci = ci, effects = "fixed", ...))
  }
  params_variance <- .extract_random_variances(model, ci = ci, effects = effects)
  if (effects == "random") {
    params <- params_variance
    class(params) <- c("parameters_model", "see_parameters_model", class(params))
    attr(params, "ci") <- ci
    attr(params, "object_name") <- insight::safe_deparse_symbol(substitute(model))
    return(params)
  }
  params <- model_parameters.default(model, ci = ci, effects = "fixed", ...)
  att <- attributes(params)
  params$Effects <- "fixed"
  params$Level <- NA
  params$Group <- ""
  params <- params[match(colnames(params_variance), colnames(params))]
  params <- rbind(params, params_variance)
  if (all(is.na(params$Level))) {
    params$Level <- NULL
  }
  attributes(params) <- utils::modifyList(att, attributes(params))
  params
}


#' @export
ci.HLfit <- function(x,
                     ci = 0.95,
                     method = "wald",
                     iterations = 100,
                     ...) {
  method <- match.arg(tolower(method), choices = c("wald", "ml1", "betwithin", "profile", "boot"))

  # Wald approx
  if (method == "wald") {
    out <- .ci_generic(model = x, ci = ci, dof = Inf)

    # ml1 approx
  } else if (method == "ml1") {
    out <- ci_ml1(x, ci)

    # betwithin approx
  } else if (method == "betwithin") {
    out <- ci_betwithin(x, ci)

    # profiled
  } else if (method == "profile") {
    nparms <- n_parameters(x)
    conf <- stats::confint(x, parm = 1:nparms, level = ci, verbose = FALSE, boot_args = NULL)
    if (nparms == 1) {
      out <- as.data.frame(t(conf$interval))
    } else {
      out <- as.data.frame(do.call(rbind, lapply(conf, function(i) i$interval)))
    }
    colnames(out) <- c("CI_low", "CI_high")
    out$Parameter <- insight::find_parameters(x, effects = "fixed", flatten = TRUE)
    out$CI <- ci
    out <- out[c("Parameter", "CI", "CI_low", "CI_high")]
  }

  #   # bootstrapping
  # } else if (method == "boot") {
  #   out <- stats::confint(x, parm = n_parameters(x), level = ci, verbose = FALSE, boot_args = list(nsim = iterations, showpbar = FALSE))
  # }

  out
}


#' @export
standard_error.HLfit <- function(model, method = NULL, ...) {
  if (is.null(method)) method <- "wald"

  utils::capture.output({
    se <- summary(model)$beta_table[, 2]
  })
  .data_frame(
    Parameter = insight::find_parameters(model,
      effects = "fixed",
      component = "conditional",
      flatten = TRUE
    ),
    SE = as.vector(se)
  )
}


#' @export
p_value.HLfit <- p_value.cpglmm
