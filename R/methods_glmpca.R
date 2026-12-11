#' @export
model_parameters.glmpca <- function(model,
                                    sort = FALSE,
                                    threshold = NULL,
                                    labels = NULL,
                                    verbose = TRUE,
                                    ...) {
  loadings_raw <- as.matrix(model$loadings)
  factors_raw <- as.matrix(model$factors)
  n_obs <- nrow(factors_raw)
  variable_names <- row.names(loadings_raw)
  if (is.null(variable_names)) {
    variable_names <- paste0("V", seq_len(nrow(loadings_raw)))
  }

  # GLM-PCA estimates loadings (U) and factors (V) of the latent term U V' on
  # the link scale. U and V are identified only up to an invertible linear
  # transformation. We orthogonalize the solution with an SVD of U V', which
  # we compute from the QR decompositions of U and V, so that U V' is never
  # formed explicitly.
  qr_u <- qr(loadings_raw)
  qr_v <- qr(factors_raw)
  core <- qr.R(qr_u)[, order(qr_u$pivot), drop = FALSE] %*%
    t(qr.R(qr_v)[, order(qr_v$pivot), drop = FALSE])
  sv <- svd(core)
  n <- length(sv$d)
  component_names <- paste0("PC", seq_len(n))

  # loadings scaled by the standard deviation of each component, as for PCA
  loadings <- as.data.frame(
    (qr.Q(qr_u) %*% sv$u) %*% diag(sv$d / sqrt(n_obs), nrow = n)
  )
  names(loadings) <- component_names
  scores <- as.data.frame((qr.Q(qr_v) %*% sv$v) %*% diag(sv$d, nrow = n))
  names(scores) <- component_names
  row.names(scores) <- row.names(factors_raw)

  # Get summary
  eigenvalues <- sv$d^2 / n_obs
  data_summary <- .data_frame(
    Component = component_names,
    Eigenvalues = eigenvalues,
    Variance = eigenvalues / sum(eigenvalues),
    Variance_Cumulative = cumsum(eigenvalues) / sum(eigenvalues)
  )
  data_summary$Variance_Proportion <- data_summary$Variance / sum(data_summary$Variance)

  # Format
  loadings <- cbind(data.frame(Variable = variable_names), loadings)
  row.names(loadings) <- NULL

  # Labels
  if (is.null(labels)) {
    loading_cols <- 2:(n + 1)
  } else {
    loadings$Label <- labels
    loadings <- loadings[c("Variable", "Label", component_names)]
    loading_cols <- 3:(n + 2)
  }

  loadings$Complexity <- (apply(loadings[, loading_cols, drop = FALSE], 1, function(x) sum(x^2)))^2 /
    apply(loadings[, loading_cols, drop = FALSE], 1, function(x) sum(x^4))

  # Add attributes
  attr(loadings, "summary") <- data_summary
  attr(loadings, "model") <- model
  attr(loadings, "rotation") <- "none"
  attr(loadings, "scores") <- scores
  attr(loadings, "additional_arguments") <- list(...)
  attr(loadings, "n") <- n
  attr(loadings, "threshold") <- threshold
  attr(loadings, "sort") <- sort
  attr(loadings, "type") <- "glmpca"
  attr(loadings, "loadings_columns") <- loading_cols

  # Sorting
  if (isTRUE(sort)) {
    loadings <- .sort_loadings(loadings)
  }

  # Replace by NA all cells below threshold
  if (!is.null(threshold)) {
    loadings <- .filter_loadings(loadings, threshold = threshold)
  }

  # Add some more attributes
  attr(loadings, "loadings_long") <- .long_loadings(
    loadings,
    threshold = threshold,
    loadings_columns = loading_cols
  )
  attr(loadings, "closest_component") <- .closest_component(
    loadings,
    loadings_columns = loading_cols,
    variable_names = variable_names
  )

  # add class-attribute for printing
  class(loadings) <- unique(c("parameters_pca", "see_parameters_pca", class(loadings)))

  loadings
}
