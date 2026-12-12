#' @rdname p_value_betwithin
#' @export
dof_betwithin <- function(model) {
  if (!insight::is_mixed_model(model)) {
    insight::format_error("Model must be a mixed model.")
  }

  # models with one grouping factor: SAS "DDFM=BETWITHIN" rule
  out <- .betwithin_sas(model)
  if (!is.null(out)) {
    return(out)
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


# SAS PROC MIXED DDFM=BETWITHIN for one grouping factor (the "subject").
# Terms that vary within a cluster get N - clusters - rank(within columns).
# All other terms, including the intercept, get clusters - rank(between
# columns). Returns NULL if the rule cannot be applied, e.g. for several
# grouping factors.
.betwithin_sas <- function(model) {
  groups <- insight::find_random(model, split_nested = TRUE, flatten = TRUE)
  if (length(groups) != 1) {
    return(NULL)
  }
  model_matrix <- tryCatch(insight::get_modelmatrix(model), error = function(e) NULL)
  dat <- tryCatch(insight::get_data(model, verbose = FALSE), error = function(e) NULL)
  parameters <- insight::find_parameters(model, effects = "fixed")[["conditional"]]
  assigned <- attr(model_matrix, "assign")
  usable <- !is.null(model_matrix) && !is.null(dat) && !is.null(assigned) &&
    groups %in% colnames(dat) && nrow(model_matrix) == nrow(dat) &&
    all(parameters %in% colnames(model_matrix))
  if (!usable) {
    return(NULL)
  }
  grp <- dat[[groups]]
  varies <- vapply(
    seq_len(ncol(model_matrix)),
    function(i) any(stats::ave(model_matrix[, i], grp, FUN = function(v) length(unique(v))) > 1),
    logical(1)
  )
  # a term is a within term if any of its columns varies within a cluster
  within_terms <- unique(assigned[varies & assigned > 0])
  is_within <- assigned %in% within_terms
  n_groups <- insight::n_unique(grp)
  rank_of <- function(i) {
    if (any(i)) qr(model_matrix[, i, drop = FALSE])$rank else 0
  }
  ddf_within <- nrow(model_matrix) - n_groups - rank_of(is_within)
  ddf_between <- n_groups - rank_of(!is_within)
  out <- ifelse(is_within, ddf_within, ddf_between)
  stats::setNames(out, colnames(model_matrix))[parameters]
}


# Degrees of freedom of type "betwithin" come from `dof_betwithin()`, all other
# types from insight.
.get_df_type <- function(model, type) {
  if (identical(type, "betwithin") && insight::is_mixed_model(model)) {
    return(dof_betwithin(model))
  }
  insight::get_df(x = model, type = type, verbose = FALSE)
}
