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
  loadings_df <- as.data.frame(
    (qr.Q(qr_u) %*% sv$u) %*% diag(sv$d / sqrt(n_obs), nrow = n)
  )
  names(loadings_df) <- component_names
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
  loadings_df <- cbind(data.frame(Variable = variable_names), loadings_df)
  row.names(loadings_df) <- NULL

  # Labels
  if (is.null(labels)) {
    loading_cols <- 2:(n + 1)
  } else {
    loadings_df$Label <- labels
    loadings_df <- loadings_df[c("Variable", "Label", component_names)]
    loading_cols <- 3:(n + 2)
  }

  loadings_df$Complexity <- (apply(loadings_df[, loading_cols, drop = FALSE], 1, function(x) sum(x^2)))^2 /
    apply(loadings_df[, loading_cols, drop = FALSE], 1, function(x) sum(x^4))

  # Add attributes
  attr(loadings_df, "summary") <- data_summary
  attr(loadings_df, "model") <- model
  attr(loadings_df, "rotation") <- "none"
  attr(loadings_df, "scores") <- scores
  attr(loadings_df, "additional_arguments") <- list(...)
  attr(loadings_df, "n") <- n
  attr(loadings_df, "threshold") <- threshold
  attr(loadings_df, "sort") <- sort
  attr(loadings_df, "type") <- "glmpca"
  attr(loadings_df, "loadings_columns") <- loading_cols

  # Sorting
  if (isTRUE(sort)) {
    loadings_df <- .sort_loadings(loadings_df)
  }

  # Replace by NA all cells below threshold
  if (!is.null(threshold)) {
    loadings_df <- .filter_loadings(loadings_df, threshold = threshold)
  }

  # Add some more attributes
  attr(loadings_df, "loadings_long") <- .long_loadings(
    loadings_df,
    threshold = threshold,
    loadings_columns = loading_cols
  )
  attr(loadings_df, "closest_component") <- .closest_component(
    loadings_df,
    loadings_columns = loading_cols,
    variable_names = variable_names
  )

  # add class-attribute for printing
  class(loadings_df) <- unique(c("parameters_pca", "see_parameters_pca", class(loadings_df)))

  loadings_df
}
