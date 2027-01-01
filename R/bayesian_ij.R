# Infinitesimal jackknife (IJ) covariance for Bayesian regression models
#
# Szpiro, Rice & Lumley (2010), Annals of Applied Statistics 4(4), 2099-2113.
# Giordano & Broderick (2023), arXiv:2305.06466.
# Mueller (2013), Econometrica 81(5), 1805-1849.
#
# The covariance of the posterior mean of the coefficients, under resampling
# of the observations, is estimated from the posterior covariance between the
# coefficients and the pointwise log-likelihood:
#   c_i = Cov_post(theta, ll_i),  V_IJ = sum_i (c_i - c_bar) (c_i - c_bar)'.
# With clusters, the c_i are summed within each cluster first.

# Check `vcov` and `vcov_args` of model_parameters() for Bayesian models.
# Returns `NULL` (no adjustment) or the list of arguments for the IJ.
.bayes_ij_args <- function(
  model,
  vcov = NULL,
  vcov_args = NULL,
  standardize = NULL,
  effects = "fixed",
  test = NULL,
  ci_method = "eti",
  verbose = TRUE
) {
  if (is.null(vcov)) {
    if (!is.null(vcov_args)) {
      insight::format_error("`vcov_args` requires `vcov = \"IJ\"`.")
    }
    return(NULL)
  }
  if (!is.character(vcov) || length(vcov) != 1L || !identical(toupper(vcov), "IJ")) {
    insight::format_error(
      "For Bayesian models, `vcov` must be `NULL` or `\"IJ\"` (infinitesimal jackknife)."
    )
  }
  if (!is.null(vcov_args) && (!is.list(vcov_args) || !all(names(vcov_args) == "cluster"))) {
    insight::format_error("For `vcov = \"IJ\"`, `vcov_args` must be a list with the element `cluster` only.")
  }
  if (insight::is_multivariate(model)) {
    insight::format_error("`vcov = \"IJ\"` is not supported for multivariate response models.")
  }
  if (!is.null(standardize)) {
    insight::format_error("`vcov = \"IJ\"` cannot be combined with `standardize`.")
  }
  if (any(c("all", "bf", "bayesfactor", "bayes_factor") %in% tolower(test)) || "si" %in% tolower(ci_method)) {
    insight::format_error(
      "`vcov = \"IJ\"` cannot be combined with Bayes factors or support intervals."
    )
  }
  if (!effects %in% c("fixed", "all")) {
    insight::format_error(
      "`vcov = \"IJ\"` adjusts the population-level coefficients and requires `effects = \"fixed\"` or `\"all\"`."
    )
  }
  insight::check_if_installed("rstantools")

  cluster <- vcov_args$cluster
  if (inherits(cluster, "formula")) {
    cluster <- .bayes_ij_cluster(model, cluster)
  }
  if (is.null(cluster) && isTRUE(verbose) && isTRUE(insight::model_info(model, verbose = FALSE)$is_mixed)) {
    insight::format_alert(
      paste(
        "The infinitesimal jackknife treats observations as independent.",
        "Use `vcov_args = list(cluster = ~group)` for clustered data."
      )
    )
  }
  list(cluster = cluster)
}


# Evaluate a `cluster` formula. The cluster variable is often not part of the
# model. In this case, the data of the model call is used (stored in
# `stanreg` objects), restricted to the rows of the model frame.
.bayes_ij_cluster <- function(model, cluster) {
  dat <- insight::get_data(model, verbose = FALSE)
  if (!all(all.vars(cluster) %in% colnames(dat)) && is.data.frame(model$data)) {
    rows <- match(rownames(stats::model.frame(model)), rownames(model$data))
    if (!anyNA(rows)) {
      dat <- model$data[rows, , drop = FALSE]
    }
  }
  tryCatch(
    eval(cluster[[2]], dat, environment(cluster)),
    error = function(e) {
      insight::format_error(paste0(
        "Could not evaluate the `cluster` formula (", conditionMessage(e), "). ",
        "Pass a vector with one value per observation in `vcov_args$cluster` instead."
      ))
    }
  )
}


# Posterior draws of the population-level coefficients, the IJ covariance and
# the adjusted draws.
.bayes_ij <- function(model, cluster = NULL) {
  theta <- as.matrix(insight::get_parameters(
    model,
    effects = "fixed",
    component = "conditional",
    verbose = FALSE
  ))
  ll <- tryCatch(
    as.matrix(rstantools::log_lik(model)),
    error = function(e) {
      insight::format_error(
        paste0("`vcov = \"IJ\"` requires `log_lik()` for the model, which failed with: ", conditionMessage(e))
      )
    }
  )
  if (nrow(theta) != nrow(ll)) {
    insight::format_error("The number of posterior draws differs between the parameters and `log_lik()`.")
  }
  if (!is.null(cluster) && length(cluster) != ncol(ll)) {
    insight::format_error(sprintf(
      "`cluster` must have one value per observation used for the likelihood (%d), but has length %d.",
      ncol(ll),
      length(cluster)
    ))
  }
  .ij_adjust(theta, ll, cluster)
}


# Core computation, on a draws matrix `theta` (S x p) and a log-likelihood
# matrix `ll` (S x n).
.ij_adjust <- function(theta, ll, cluster = NULL) {
  if (nrow(theta) <= ncol(theta)) {
    insight::format_error("The infinitesimal jackknife needs more posterior draws than coefficients.")
  }
  # p x n covariances of the coefficients with each log-likelihood term
  contrib <- stats::cov(theta, ll)
  if (!is.null(cluster)) {
    contrib <- t(rowsum(t(contrib), group = cluster, reorder = FALSE))
  }
  contrib <- contrib - rowMeans(contrib)
  v_ij <- tcrossprod(contrib)
  v_post <- stats::cov(theta)
  dimnames(v_ij) <- dimnames(v_post)

  a <- .sym_sqrt(v_ij) %*% .sym_sqrt(v_post, inverse = TRUE)
  center <- colMeans(theta)
  theta_adj <- sweep(theta, 2, center) %*% t(a)
  theta_adj <- sweep(theta_adj, 2, center, "+")
  colnames(theta_adj) <- colnames(theta)

  list(theta_adj = as.data.frame(theta_adj), vcov = v_ij, vcov_posterior = v_post)
}


# symmetric (inverse) square root of a covariance matrix
.sym_sqrt <- function(x, inverse = FALSE) {
  e <- eigen(x, symmetric = TRUE)
  if (inverse && any(e$values <= .Machine$double.eps * max(e$values))) {
    insight::format_error("The posterior covariance of the coefficients is singular.")
  }
  values <- pmax(e$values, 0)
  if (inverse) {
    values <- 1 / sqrt(values)
  } else {
    values <- sqrt(values)
  }
  e$vectors %*% (values * t(e$vectors))
}


# Replace the posterior summaries of the population-level coefficients in
# `params` (output of `describe_posterior()`) with summaries of the adjusted
# draws. Diagnostics (ESS, Rhat) and priors refer to the original draws.
.bayes_ij_replace <- function(
  params,
  model,
  ij,
  centrality = "median",
  dispersion = FALSE,
  ci = 0.95,
  ci_method = "eti",
  test = "pd",
  rope_range = "default",
  rope_ci = 0.95,
  verbose = TRUE
) {
  if (is.null(ij)) {
    return(params)
  }
  if (identical(rope_range, "default")) {
    rope_range <- bayestestR::rope_range(model, verbose = FALSE)
  }
  adj <- bayestestR::describe_posterior(
    ij$theta_adj,
    centrality = centrality,
    dispersion = dispersion,
    ci = ci,
    ci_method = ci_method,
    test = test,
    rope_range = rope_range,
    rope_ci = rope_ci,
    verbose = FALSE
  )
  adj <- as.data.frame(adj)
  key <- function(x) {
    if ("CI" %in% colnames(x)) paste(x$Parameter, x$CI) else x$Parameter
  }
  pos <- match(key(adj), key(params))
  if (anyNA(pos)) {
    insight::format_error("The population-level coefficients could not be matched to the model parameters.")
  }
  for (i in setdiff(colnames(adj), "Parameter")) {
    if (i %in% colnames(params)) {
      params[[i]][pos] <- adj[[i]]
    }
  }
  params
}


.bayes_ij_footer <- function(params, ij, cluster = NULL) {
  txt <- paste0(
    "Population-level coefficients summarized from posterior draws adjusted to the infinitesimal jackknife covariance",
    if (!is.null(cluster)) paste0(" (clustered, ", length(unique(cluster)), " clusters)"),
    ". Other parameters, ESS and Rhat are not adjusted."
  )
  attr(params, "footer_text") <- c(attr(params, "footer_text"), txt)
  attr(params, "vcov_type") <- "IJ"
  attr(params, "ij_vcov") <- ij$vcov
  params
}
