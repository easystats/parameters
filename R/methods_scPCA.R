#' @rdname model_parameters.principal
#'
#' @details
#' For sparse contrastive PCA objects from the **scPCA** package, the returned
#' loadings are the entries of the `rotation` matrix, i.e., the sparse unit-norm
#' loading vectors. They are not scaled by the standard deviations of the
#' components, as in [`principal_components()`]. **scPCA** does not store the
#' total variance of the data, so the summary reports the variance of the
#' scores (`Eigenvalues`) and the proportion of variance among the extracted
#' components (`Variance_Proportion`). `Variance` and `Variance_Cumulative` are
#' `NA`. The selected contrast parameter and penalty are stored in the
#' `"contrast"` and `"penalty"` attributes. `predict()` returns the stored
#' scores. Scores for `newdata` are not available, because **scPCA** does not
#' store the centers and scales of the variables.
#' @export
model_parameters.scpca <- function(model,
                                   sort = FALSE,
                                   threshold = NULL,
                                   labels = NULL,
                                   verbose = TRUE,
                                   ...) {
  rotation <- as.matrix(model$rotation)
  scores <- as.data.frame(model$x)
  n <- ncol(rotation)
  components <- sprintf("PC%i", seq_len(n))

  # Summary. The total variance of the data is not stored in the object.
  eigenvalues <- vapply(scores, stats::var, numeric(1), na.rm = TRUE)
  data_summary <- .data_frame(
    Component = components,
    Eigenvalues = unname(eigenvalues),
    Variance = NA_real_,
    Variance_Cumulative = NA_real_
  )
  data_summary$Variance_Proportion <- data_summary$Eigenvalues / sum(data_summary$Eigenvalues)

  # Format
  loadings <- as.data.frame(rotation)
  names(loadings) <- components
  variable_names <- rownames(rotation)
  if (is.null(variable_names)) {
    variable_names <- sprintf("V%i", seq_len(nrow(rotation)))
  }
  loadings <- cbind(data.frame(Variable = variable_names), loadings)
  row.names(loadings) <- NULL

  # Labels
  if (!is.null(labels)) {
    loadings$Label <- labels
    loadings <- loadings[c("Variable", "Label", names(loadings)[!names(loadings) %in% c("Variable", "Label")])]
    loading_cols <- 3:(n + 2)
  } else {
    loading_cols <- 2:(n + 1)
  }

  loadings$Complexity <- (apply(loadings[, loading_cols, drop = FALSE], 1, function(x) sum(x^2)))^2 /
    apply(loadings[, loading_cols, drop = FALSE], 1, function(x) sum(x^4))
  # complexity is undefined for variables with zero loadings on all components
  loadings$Complexity[is.nan(loadings$Complexity)] <- NA

  # Add attributes
  names(scores) <- components
  attr(loadings, "summary") <- data_summary
  attr(loadings, "model") <- model
  attr(loadings, "rotation") <- "none"
  attr(loadings, "scores") <- scores
  attr(loadings, "contrast") <- model$contrast
  attr(loadings, "penalty") <- model$penalty
  attr(loadings, "standardize") <- isTRUE(model$center) && isTRUE(model$scale)
  attr(loadings, "additional_arguments") <- list(...)
  attr(loadings, "n") <- n
  attr(loadings, "type") <- "scpca"
  attr(loadings, "loadings_columns") <- loading_cols
  attr(loadings, "complete_cases") <- rep(TRUE, nrow(scores))

  # Sorting
  if (isTRUE(sort)) {
    loadings <- .sort_loadings(loadings)
  }

  # Replace by NA all cells below threshold
  if (!is.null(threshold)) {
    loadings <- .filter_loadings(loadings, threshold = threshold)
  }

  # Add some more attributes
  attr(loadings, "loadings_long") <- .long_loadings(loadings, threshold = threshold, loadings_columns = loading_cols)

  class(loadings) <- unique(c("parameters_pca", "see_parameters_pca", class(loadings)))
  loadings
}


.text_scpca_footer <- function(x, sep = "") {
  paste0(
    sep,
    sprintf(
      "Sparse contrastive PCA with contrast = %s and penalty = %s.",
      format(attributes(x)$contrast, digits = 3),
      format(attributes(x)$penalty, digits = 3)
    ),
    sep
  )
}
