# x <- lm(Sepal.Width ~ Species * Petal.Length, data = iris)
# model <- marginaleffects(x, newdata = insight::get_datagrid(x, at = "Species"), variables = "Petal.Length")

# model_parameters ----------------

#' @export
model_parameters.marginaleffects <- function(
  model,
  ci = 0.95,
  exponentiate = FALSE,
  verbose = TRUE,
  ...
) {
  insight::check_if_installed("marginaleffects", minimum_version = "0.29.0")

  # Bayesian models have posterior draws as attribute
  is_bayesian <- !is.null(suppressWarnings(marginaleffects::get_draws(model, "PxD")))

  # for non-Bayesian models with bootstrap-draws, we can skip processing
  # the model as if it was Bayesian. This is handled in "modelbased"
  skip_bayesian_output <- attr(model, "skip_bayesian_output", exact = TRUE)

  if (is_bayesian && !isTRUE(skip_bayesian_output)) {
    # Bayesian
    out <- suppressWarnings(bayestestR::describe_posterior(
      model,
      ci = ci,
      verbose = verbose,
      ...
    ))
  } else {
    # non-Bayesian
    out <- as.data.frame(model)
    # all columns in data grid and model data, we only want to keep "by" variables
    all_data_cols <- union(
      colnames(marginaleffects::components(model, "newdata")),
      colnames(marginaleffects::components(model, "modeldata"))
    )
    # columns we want to keep
    by_cols <- .keep_me_columns(model)
    # remove redundant columns
    to_remove <- setdiff(all_data_cols, by_cols)
    out <- out[, !colnames(out) %in% to_remove, drop = FALSE]
  }

  # "by" variables get temporary names, so that the renaming steps below do
  # not change them. Their names are restored at the end.
  by_names <- .by_column_names(out, model, is_bayesian)
  colnames(out)[match(by_names, colnames(out))] <- names(by_names)

  # subsetting drops the "focal_terms" attribute, so we take it from the model
  out <- .rename_reserved_marginaleffects(
    out,
    focal_terms = union(attributes(model)$focal_terms, .keep_me_columns(model))
  )

  # need to standardize names for non-Bayesian models. Bayesian models have
  # been processed through describe_posterior() already
  if (!is_bayesian || !isFALSE(skip_bayesian_output)) {
    out <- insight::standardize_names(out, style = "easystats")
  }

  # edge case: for avg_comparisons() with custom hypothesis, "term" and "hypothesis"
  # are identical columns, now both names "Parameter" - remove one
  param_cols <- which(colnames(out) == "Parameter")
  if (length(param_cols) > 1) {
    out[param_cols[-1]] <- NULL
  }

  # in case data grid contained column names that are reserved words,
  # rename those back now...
  colnames(out) <- gsub("#####$", "", colnames(out))

  # contrast_ columns provide indispensable information about the comparisons
  colnames(out)[colnames(out) == "contrast"] <- "Comparison"
  colnames(out) <- gsub("^contrast_", "Comparison: ", colnames(out))

  attr(out, "object_name") <- insight::safe_deparse_symbol(substitute(model))

  # do not print or report these columns
  out <- out[, !colnames(out) %in% c("predicted_lo", "predicted_hi"), drop = FALSE]

  if (inherits(model, "comparisons")) {
    attr(out, "coefficient_name") <- "Estimate"
    attr(out, "title") <- "Contrasts between Adjusted Predictions"
    if ("Type" %in% colnames(out)) {
      attr(out, "prediction_type") <- out$Type[1]
    }
  } else if (inherits(model, "slopes")) {
    attr(out, "coefficient_name") <- "Slope"
  } else if (inherits(model, "predictions")) {
    attr(out, "coefficient_name") <- "Predicted"
  } else if (inherits(model, "hypotheses")) {
    attr(out, "coefficient_name") <- "Estimate"
  }

  # exponentiate coefficients and SE/CI, if requested
  out <- .exponentiate_parameters(out, model = NULL, exponentiate)

  # add further information as attributes
  out <- .safe(
    .add_model_parameters_attributes(
      out,
      model = model,
      ci = ci,
      exponentiate = exponentiate,
      verbose = verbose,
      ...
    ),
    out
  )

  # restore names of "by" variables, after the "CI" column was added
  out <- .restore_by_columns(out, by_names)

  class(out) <- c("parameters_model", "see_parameters_model", class(out))
  out
}

#' @export
model_parameters.comparisons <- model_parameters.marginaleffects


#' @export
model_parameters.hypotheses <- model_parameters.marginaleffects


#' @export
model_parameters.slopes <- model_parameters.marginaleffects


#' @export
model_parameters.predictions <- function(
  model,
  ci = 0.95,
  exponentiate = FALSE,
  verbose = TRUE,
  ...
) {
  insight::check_if_installed("marginaleffects", minimum_version = "0.29.0")

  # Bayesian models have posterior draws as attribute
  is_bayesian <- !is.null(suppressWarnings(marginaleffects::get_draws(model, "PxD")))

  # for non-Bayesian models with bootstrap-draws, we can skip processing
  # the model as if it was Bayesian. This is handled in "modelbased"
  skip_bayesian_output <- attr(model, "skip_bayesian_output", exact = TRUE)

  if (is_bayesian && !isTRUE(skip_bayesian_output)) {
    # Bayesian
    out <- suppressWarnings(bayestestR::describe_posterior(
      model,
      ci = ci,
      verbose = verbose,
      ...
    ))
    by_cols <- NULL
    by_names <- NULL
  } else {
    # columns we want to keep
    by_cols <- .keep_me_columns(model)
    # "by" variables get temporary names, so that the renaming steps below do
    # not change them. Their names are restored at the end.
    out <- model
    by_names <- .by_column_names(out, model, is_bayesian)
    colnames(out)[match(by_names, colnames(out))] <- names(by_names)
    # handle non-Bayesian models
    out <- .rename_reserved_marginaleffects(
      out,
      focal_terms = union(attributes(model)$focal_terms, by_cols)
    )
    out <- datawizard::data_rename(out, "estimate", "predicted")
    out <- datawizard::data_relocate(out, "predicted", before = 1)
    out <- insight::standardize_names(out, style = "easystats")
  }

  out <- insight::standardize_column_order(out, style = "easystats")

  # in case data grid contained column names that are reserved words,
  # rename those back now...
  colnames(out) <- gsub("#####$", "", colnames(out))

  # remove and reorder some columns
  out$rowid <- out$rowid_dedup <- NULL
  # need to remove "Type", but only if it's not a valid variable name
  if (!is.null(by_cols) && !"Type" %in% by_cols) {
    out$Type <- NULL
  }

  # find at-variables, by their temporary names
  at_variables <- insight::compact_character(c(
    marginaleffects::components(model, "variable_names_by"),
    marginaleffects::components(model, "variable_names_by_hypothesis")
  ))
  temporary <- names(by_names)[match(at_variables, by_names)]
  at_variables[!is.na(temporary)] <- temporary[!is.na(temporary)]

  # find cofficient name - differs for Bayesian models
  coef_name <- intersect(c("Predicted", "Coefficient"), colnames(out))[1]
  if (
    !is.null(at_variables) && !is.na(coef_name) && all(at_variables %in% colnames(out))
  ) {
    out <- datawizard::data_relocate(out, select = at_variables, after = coef_name)
  }

  # extract response, remove from data frame
  reg_model <- marginaleffects::components(model, "model")
  if (!is.null(reg_model) && insight::is_model(reg_model)) {
    resp <- insight::find_response(reg_model)
    # check if response could be extracted
    if (!is.null(resp)) {
      # for some models, like brms-special response formula, we have multiple
      # values in "resp", so we iterate all of them separately
      for (r in resp) {
        out[[r]] <- NULL
      }
    }
  }

  out <- .safe(
    .add_model_parameters_attributes(
      out,
      model = model,
      ci = ci,
      exponentiate = exponentiate,
      verbose = verbose,
      ...
    ),
    out
  )

  attr(out, "object_name") <- insight::safe_deparse_symbol(substitute(model))
  attr(out, "coefficient_name") <- "Predicted"
  attr(out, "no_caption") <- TRUE

  # exponentiate coefficients and SE/CI, if requested
  out <- .exponentiate_parameters(out, model = NULL, exponentiate)

  # restore names of "by" variables, after the "CI" column was added
  out <- .restore_by_columns(out, by_names)

  class(out) <- c("parameters_model", "see_parameters_model", class(out))
  out
}


.rename_reserved_marginaleffects <- function(model, focal_terms = NULL) {
  # we might escape column names where focal terms equal "reserved" names,
  # like t- or z-statistic, i.e. names that "standardize_names()" would change
  focal_terms <- intersect(focal_terms, colnames(model))
  if (!length(focal_terms)) {
    return(model)
  }
  standardized <- colnames(insight::standardize_names(
    as.data.frame(model)[0, focal_terms, drop = FALSE],
    style = "easystats"
  ))
  reserved <- focal_terms[focal_terms != standardized]

  # any focal terms equals reserved words? if so, rename
  if (length(reserved)) {
    model <- datawizard::data_rename(
      model,
      select = reserved,
      replacement = paste0(reserved, "#####")
    )
  }
  model
}


# temporary names for the columns of "by" variables, as a named vector: the
# names are the temporary names, the values are the original names
.by_column_names <- function(x, model, is_bayesian = FALSE) {
  if (is_bayesian) {
    return(NULL)
  }
  by_cols <- union(
    marginaleffects::components(model, "variable_names_by"),
    marginaleffects::components(model, "variable_names_by_hypothesis")
  )
  by_cols <- intersect(by_cols, colnames(x))
  if (!length(by_cols)) {
    return(NULL)
  }
  stats::setNames(by_cols, paste0("..by_variable_", seq_along(by_cols)))
}


# give "by" variables their original names back. If an output column or
# another "by" variable already has that name, the variable gets the suffix
# ".1" (or ".2", ..., if that name is taken, too)
.restore_by_columns <- function(x, by_names) {
  for (temporary in names(by_names)) {
    original <- by_names[[temporary]]
    taken <- c(setdiff(colnames(x), names(by_names)), setdiff(by_names, original))
    new_name <- original
    i <- 0
    while (new_name %in% taken) {
      i <- i + 1
      new_name <- paste0(original, ".", i)
    }
    colnames(x)[colnames(x) == temporary] <- new_name
  }
  x
}


.fix_duplicated_by_columns <- function(x, by_cols) {
  duplicated_names <- grep(
    paste0("(", paste0(by_cols, "\\.\\d+$", collapse = "|"), ")"),
    colnames(x),
    value = TRUE
  )
  # if we have duplicated "by" columns, we want to remove those as well
  if (length(duplicated_names) > 0) {
    x[duplicated_names] <- NULL
  }
  x
}


.keep_me_columns <- function(model) {
  # columns we want to keep
  by_cols <- union(
    marginaleffects::components(model, "variable_names_by"),
    marginaleffects::components(model, "variable_names_by_hypothesis")
  )
  # and newdata, if specified
  if (!is.null(marginaleffects::components(model, "call")$newdata)) {
    by_cols <- union(by_cols, colnames(marginaleffects::components(model, "newdata")))
  }
  by_cols
}
