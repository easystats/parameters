#' @rdname p_value_betwithin
#' @export
dof_betwithin <- function(model) {
  if (!insight::is_mixed_model(model)) {
    insight::format_error("Model must be a mixed model.")
  }

  ngrps <- sum(.n_randomeffects(model))
  parameters <- insight::find_parameters(model, effects = "fixed")[["conditional"]]
  within_effects <- unlist(insight::find_random_slopes(model))
  has_intcp <- insight::has_intercept(model)

  ddf_within <- ngrps - n_parameters(model)
  ddf_between <- insight::n_obs(model, disaggregate = TRUE) - ngrps - n_parameters(model)

  if (has_intcp) {
    ddf_between <- ddf_between - 1
    ddf_within <- ddf_within - 1
  }

  within_index <- which(parameters %in% .betwithin_within_parameters(model, parameters, within_effects))
  ddf <- stats::setNames(rep(ddf_between, length(parameters)), parameters)

  if (length(within_index) > 0) {
    ddf[within_index] <- ddf_within
  } else {
    ddf <- ddf_between
  }

  ddf
}


# Names of the coefficients of main effects that have a random slope. For a
# factor, these are all of its dummy coefficients, e.g. "fb" and "fc" for the
# random slope of "f".
.betwithin_within_parameters <- function(model, parameters, within_effects) {
  within_effects <- within_effects[!is.na(within_effects)]
  if (!length(within_effects)) {
    return(character())
  }
  out <- intersect(within_effects, parameters)
  model_matrix <- tryCatch(insight::get_modelmatrix(model), error = function(e) NULL)
  assigned <- attr(model_matrix, "assign")
  if (is.null(assigned) || is.null(colnames(model_matrix))) {
    return(out)
  }
  term_labels <- attr(
    stats::terms(insight::find_formula(model, verbose = FALSE)$conditional),
    "term.labels"
  )
  # terms that are exactly one variable with a random slope
  within_terms <- which(term_labels %in% within_effects)
  union(out, intersect(colnames(model_matrix)[assigned %in% within_terms], parameters))
}
