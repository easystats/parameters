#' Type of model parameters
#'
#' In a regression model, the parameters do not all have the meaning. For
#' instance, the intercept has to be interpreted as theoretical outcome value
#' under some conditions (when predictors are set to 0), whereas other
#' coefficients are to be interpreted as amounts of change. Others, such as
#' interactions, represent changes in another of the parameter. The
#' `parameters_type` function attempts to retrieve information and meaning
#' of parameters. It outputs a dataframe of information for each parameters,
#' such as the `Type` (whether the parameter corresponds to a factor or a
#' numeric predictor, or whether it is a (regular) interaction or a nested
#' one), the `Link` (whether the parameter can be interpreted as a mean
#' value, the slope of an association or a difference between two levels) and,
#' in the case of interactions, which other parameters is impacted by which
#' parameter.
#'
#' @param model A statistical model.
#' @param ... Arguments passed to or from other methods.
#'
#' @examples
#' library(parameters)
#'
#' model <- lm(Sepal.Length ~ Petal.Length + Species, data = iris)
#' parameters_type(model)
#'
#' model <- lm(Sepal.Length ~ Species + poly(Sepal.Width, 2), data = iris)
#' parameters_type(model)
#'
#' model <- lm(Sepal.Length ~ Species + poly(Sepal.Width, 2, raw = TRUE), data = iris)
#' parameters_type(model)
#'
#' # Interactions
#' model <- lm(Sepal.Length ~ Sepal.Width * Species, data = iris)
#' parameters_type(model)
#'
#' model <- lm(Sepal.Length ~ Sepal.Width * Species * Petal.Length, data = iris)
#' parameters_type(model)
#'
#' model <- lm(Sepal.Length ~ Species * Sepal.Width, data = iris)
#' parameters_type(model)
#'
#' model <- lm(Sepal.Length ~ Species / Sepal.Width, data = iris)
#' parameters_type(model)
#'
#'
#' # Complex interactions
#' data <- iris
#' data$fac2 <- ifelse(data$Sepal.Width > mean(data$Sepal.Width), "A", "B")
#' model <- lm(Sepal.Length ~ Species / fac2 / Petal.Length, data = data)
#' parameters_type(model)
#'
#' model <- lm(Sepal.Length ~ Species / fac2 * Petal.Length, data = data)
#' parameters_type(model)
#' @return A data frame.
#' @export
parameters_type <- function(model, ...) {
  .parameters_type_model(model)
}


#' @keywords internal
.parameters_type_model <- function(model, remove_brms_prefix = FALSE) {
  # Get info
  params <- data.frame(
    Parameter = insight::find_parameters(model, effects = "fixed", flatten = TRUE),
    stringsAsFactors = FALSE
  )

  # Special case
  if (inherits(model, c("polr", "svyolr"))) {
    params$Parameter <- gsub("Intercept: ", "", params$Parameter, fixed = TRUE)
  }

  # Special case
  if (inherits(model, "bracl")) {
    params$Parameter <- gsub("(.*):(.*)", "\\2", params$Parameter)
  }

  # Special case
  if (inherits(model, "DirichletRegModel")) {
    cf <- stats::coef(model)
    if (model$parametrization == "common") {
      pattern <- paste0("(", paste(model$varnames, collapse = "|"), ")\\.(.*)")
      params$Parameter <- gsub(pattern, "\\2", names(unlist(cf)))
    } else {
      params$Parameter <- gsub("(.*)\\.(.*)\\.(.*)", "\\3", names(unlist(cf)))
    }
  }

  # Remove "as.factor()", "log()" etc. from parameter names but save original parameter before
  original_parameter <- params$Parameter
  if (remove_brms_prefix) {
    params$Parameter <- .remove_brms_prefix(params$Parameter, model)
  }
  params$Parameter <- .clean_parameter_names(params$Parameter, full = TRUE)

  ## TODO can we get rid of the count_ / zero_ prefix here?
  if (inherits(model, c("zeroinfl", "hurdle", "zerocount"))) {
    params$Parameter <- gsub("^(count_|zero_)", "", params$Parameter)
  }

  data <- insight::get_data(model, source = "mf", verbose = FALSE)
  if (is.null(data) || inherits(data, "ts") || nrow(data) == 0) {
    return(NULL)
  }

  # convert on-the-fly-factors back from numeric to factors
  data[] <- lapply(data, function(i) {
    if (isTRUE(attributes(i)$factor)) {
      as.factor(i)
    } else {
      i
    }
  })

  reference <- .list_factors_numerics(data, model)

  # Get types
  main <- .parameters_type_table(names = params$Parameter, data, reference)
  secondary <- .parameters_type_table(names = main$Secondary_Parameter, data, reference)
  names(secondary) <- paste0("Secondary_", names(secondary))
  names(secondary)[
    names(secondary) == "Secondary_Secondary_Parameter"
  ] <- "Tertiary_Parameter"

  out <- cbind(params, main, secondary)

  # Deal with nested interactions
  for (i in unique(paste0(
    out[out$Type == "interaction", "Variable"],
    out[out$Type == "interaction", "Secondary_Variable"]
  ))) {
    interac <- out[paste0(out$Variable, out$Secondary_Variable) == i, ]
    if (!all(interac$Term %in% out$Parameter)) {
      out[paste0(out$Variable, out$Secondary_Variable) == i, "Type"] <- "nested"
    }
    if (all(interac$Term %in% out$Parameter)) {
      interac_sec_term <- interac$Secondary_Term[!is.na(interac$Secondary_Term)]
      if (length(interac_sec_term) && !all(interac_sec_term %in% out$Parameter)) {
        out[paste0(out$Variable, out$Secondary_Variable) == i, "Type"] <- "simple"
      }
    }
  }

  for (i in unique(out$Secondary_Parameter)) {
    if (!is.na(i) && i %in% out$Parameter) {
      .param_type <- out[!is.na(out$Parameter) & out$Parameter == i, "Type"]
      .param_secondary_type <- out[
        !is.na(out$Secondary_Parameter) & out$Secondary_Parameter == i,
        "Secondary_Type"
      ]
      if (
        length(.param_type) == length(.param_secondary_type) || length(.param_type) == 1
      ) {
        out[
          !is.na(out$Secondary_Parameter) & out$Secondary_Parameter == i,
          "Secondary_Type"
        ] <- .param_type
      }
    }
  }

  out$Parameter <- original_parameter
  # factor levels for coefficients of contrast matrices with index-named columns
  attr(out, "level_labels") <- reference$level_labels
  out
}


#' @keywords internal
.parameters_type_table <- function(names, data, reference) {
  out <- lapply(names, .parameters_type, data = data, reference = reference)
  out <- as.data.frame(do.call(rbind, out), stringsAsFactors = FALSE)
  names(out) <- c("Type", "Link", "Term", "Variable", "Level", "Secondary_Parameter")
  out
}


#' @keywords internal
.parameters_type <- function(name, data, reference) {
  # Split, ignoring colons inside function calls
  var <- .split_interaction(name)

  if (length(var) <= 1) {
    return(.parameters_type_basic(name, data, reference))
  }

  if (length(var) > 2) {
    var <- c(utils::tail(var, 1), paste0(utils::head(var, -1), collapse = ":"))
  } else {
    var <- rev(var)
  }

  # Check if any is factor
  types <- unlist(lapply(
    var,
    function(x, data, reference) .parameters_type_basic(x, data, reference)[1],
    data = data,
    reference = reference
  ))
  link <- ifelse(any("factor" %in% types), "Difference", "Association")
  # Get type
  main <- .parameters_type_basic(var[1], data, reference)
  c("interaction", link, main[3], main[4], main[5], var[2])
}


#' @keywords internal
.parameters_type_basic <- function(name, data, reference, brackets = c("[", "]")) {
  if (is.na(name)) {
    return(c(NA, NA, NA, NA, NA, NA))
  }

  # parameter type is determined here. for formatting / printing,
  # refer to ".format_parameter()". Make sure that pattern
  # processed here are not "cleaned" (i.e. removed) in
  # ".clean_parameter_names()"

  cleaned_name <- .clean_parameter_names(name, full = TRUE)
  cleaned_ordered_name <- gsub("(.*)((\\.|\\^).*)", "\\1", cleaned_name)

  # Intercept
  if (.in_intercepts(cleaned_name)) {
    return(c("intercept", "Mean", "(Intercept)", NA, NA, NA))

    # Numeric
  } else if (cleaned_name %in% reference$numeric) {
    return(c("numeric", "Association", name, name, NA, NA))

    # Logicals
  } else if (sub("TRUE$", "", cleaned_name) %in% reference$logical) {
    cleaned_name <- sub("TRUE$", "", cleaned_name)
    return(c("logical", "Difference", name, cleaned_name, "TRUE", NA))

    # Ordered factors
  } else if (is.ordered(data[[cleaned_ordered_name]])) {
    fac <- reference$levels_parent[match(cleaned_name, reference$levels)]
    return(c(
      "ordered",
      "Association",
      name,
      fac,
      .format_ordered(gsub(fac, "", name, fixed = TRUE), brackets = brackets),
      NA
    ))

    # Factors
  } else if (cleaned_name %in% reference$levels) {
    fac <- reference$levels_parent[match(cleaned_name, reference$levels)]
    return(c("factor", "Difference", name, fac, gsub(fac, "", name, fixed = TRUE), NA))

    # Polynomials
  } else if (grepl("poly(", name, fixed = TRUE)) {
    if (grepl(", raw = TRUE", name, fixed = TRUE)) {
      name <- gsub(", raw = TRUE", "", name, fixed = TRUE)
      type <- "poly_raw"
    } else {
      type <- "poly"
    }
    var <- .poly_info(name, "name")
    degree <- .poly_info(name, "degree")
    return(c(type, "Association", name, var, degree, NA))

    # Splines
  } else if (grepl("(bs|ns|psline|lspline|rcs|mSpline)\\(", name)) {
    type <- "spline"
    var <- gsub("(bs|ns|psline|lspline|rcs|mSpline)\\((.*)\\)(\\d)", "\\2", name)
    if (grepl(",", var, fixed = TRUE)) {
      var <- substr(var, start = 0, stop = regexpr(",", var, fixed = TRUE) - 1)
    }
    degree <- gsub("(bs|ns|psline|lspline|rcs|mSpline)\\((.*)\\)(\\d)", "\\3", name)
    return(c(type, "Association", name, var, degree, NA))

    # log-transformation
  } else if (grepl("^(log|logb|log1p|log2|log10)\\(", name)) {
    type <- "logarithm"
    var <- gsub("(log|logb|log1p|log2|log10)\\((.*)\\)", "\\2", name)
    if (grepl(",", var, fixed = TRUE)) {
      var <- substr(var, start = 0, stop = regexpr(",", var, fixed = TRUE) - 1)
    }
    return(c(type, "Association", name, var, NA, NA))

    # exp-transformation
  } else if (grepl("^(exp|expm1)\\(", name)) {
    type <- "exponentiation"
    var <- gsub("(exp|expm1)\\((.*)\\)", "\\2", name)
    if (grepl(",", var, fixed = TRUE)) {
      var <- substr(var, start = 0, stop = regexpr(",", var, fixed = TRUE) - 1)
    }
    return(c(type, "Association", name, var, NA, NA))

    # sqrt-transformation
  } else if (startsWith(name, "sqrt(")) {
    type <- "squareroot"
    var <- gsub("sqrt\\((.*)\\)", "\\1", name)
    if (grepl(",", var, fixed = TRUE)) {
      var <- substr(var, start = 0, stop = regexpr(",", var, fixed = TRUE) - 1)
    }
    return(c(type, "Association", name, var, NA, NA))

    # As Is
  } else if (startsWith(name, "I(")) {
    type <- "asis"
    var <- gsub("^I\\((.*)\\)", "\\1", name)
    return(c(type, "Association", name, var, NA, NA))

    # Smooth
  } else if (startsWith(name, "s(")) {
    return(c("smooth", "Association", name, NA, NA, NA))

    # Smooth
  } else if (startsWith(name, "smooth_")) {
    return(c(
      "smooth",
      "Association",
      gsub("^smooth_(.*)\\[(.*)\\]", "\\2", name),
      NA,
      NA,
      NA
    ))
  } else {
    return(c("unknown", NA, NA, NA, NA, NA))
  }
}


#' @keywords internal
.poly_info <- function(x, what = "degree") {
  if (what == "degree") {
    subs <- "\\4"
  } else {
    subs <- "\\2"
  }
  p <- "(.*)poly\\((.*),\\s(.*)\\)(.*)"
  .safe(insight::trim_ws(sub(p, replacement = subs, x)), 1)
}


#' @keywords internal
.list_factors_numerics <- function(data, model) {
  out <- list()

  # retrieve numerics
  .check_for_numerics <- function(x) {
    is.numeric(x) && !isTRUE(attributes(x)$factor)
  }
  out$numeric <- names(data)[vapply(data, .check_for_numerics, TRUE)]

  # get contrast coding
  contrast_coding <- .get_contrast_coding(model)

  # clean names from on-the-fly conversion, like "as.ordered(x)"
  if (!is.null(contrast_coding) && !is.null(names(contrast_coding))) {
    names(contrast_coding) <- gsub(
      "(as\\.ordered|ordered|as\\.factor|factor)\\((.*)\\)",
      "\\2",
      names(contrast_coding)
    )
  }

  # contrast matrices without column names, e.g. `contr.treatment(3)`, get the
  # level indices as column names. Remember the matrices, so that the indices
  # can be replaced by the factor levels in parameter labels
  contrast_matrices <- Filter(is.array, as.list(contrast_coding))

  # if contrasts are given as matrix, find related contrast name
  if (!is.null(contrast_coding)) {
    contrast_coding <- lapply(contrast_coding, function(i) {
      if (is.array(i)) {
        cn <- colnames(i)
        if (is.null(cn)) {
          if (rowMeans(i)[1] == -1) {
            i <- "contr.helmert"
          } else {
            i <- "contr.sum"
          }
        } else if (cn[1] == ".L") {
          i <- "contr.poly"
        } else if (cn[1] == "2") {
          i <- "contr.treatment2"
        } else if (cn[1] == "1") {
          i <- "contr.SAS2"
        } else {
          i <- "contr.custom"
          attr(i, "column_names") <- cn
        }
      }
      i
    })
  }

  # Ordered factors
  out$ordered <- names(data)[vapply(data, is.ordered, TRUE)]

  # Factors
  out$factor <- names(data)[
    vapply(data, is.factor, TRUE) | vapply(data, is.character, TRUE)
  ]

  out$levels <- NA
  out$levels_parent <- NA
  out$level_labels <- NULL

  # clean names from on-the-fly conversion, like "as.ordered(x)"
  if (!is.null(contrast_coding) && !is.null(names(contrast_coding))) {
    names(contrast_coding) <- gsub(
      "(as\\.ordered|ordered|as\\.factor|factor)\\((.*)\\)",
      "\\2",
      names(contrast_coding)
    )
  }

  for (fac in out$factor) {
    if (
      (fac %in% out$ordered && is.null(contrast_coding[[fac]])) ||
        (!is.null(contrast_coding[[fac]]) &&
          any(contrast_coding[[fac]] %in% "contr.poly"))
    ) {
      levels <- paste0(
        fac,
        c(".L", ".Q", ".C", paste0("^", 4:1000))[seq_along(unique(data[[fac]]))]
      )
    } else if (
      !is.null(contrast_coding[[fac]]) &&
        any(
          contrast_coding[[fac]] %in%
            c("contr.SAS2", "contr.sum", "contr.bayes", "contr.helmert")
        )
    ) {
      levels <- paste0(fac, seq_along(unique(data[[fac]])))
    } else if (
      !is.null(contrast_coding[[fac]]) &&
        any(contrast_coding[[fac]] %in% "contr.treatment2")
    ) {
      levels <- paste0(fac, 2:length(unique(data[[fac]])))
    } else if (
      !is.null(contrast_coding[[fac]]) && any(contrast_coding[[fac]] %in% "contr.SAS")
    ) {
      levels <- paste0(fac, rev(unique(data[[fac]])))
    } else if (
      !is.null(contrast_coding[[fac]]) && any(contrast_coding[[fac]] %in% "contr.custom")
    ) {
      levels <- paste0(fac, attributes(contrast_coding[[fac]])$column_names)
    } else {
      levels <- paste0(fac, unique(data[[fac]]))
    }
    out$levels_parent <- c(out$levels_parent, rep(fac, length(levels)))
    out$levels <- c(out$levels, levels)

    # labels for coefficients of index-named contrast matrices
    if (!is.null(contrast_matrices[[fac]])) {
      out$level_labels <- c(
        out$level_labels,
        .contrast_level_labels(fac, contrast_matrices[[fac]], data[[fac]])
      )
    }
  }
  out$levels <- out$levels[!is.na(out$levels)]
  out$levels_parent <- out$levels_parent[!is.na(out$levels_parent)]

  # Logical
  out$logical <- names(data)[vapply(data, is.logical, TRUE)]

  out
}


# contrast coding of a model. Mixed models of class `merMod` have no
# `$contrasts` element, so we use the contrasts of the model matrix, but only
# keep contrast matrices
.get_contrast_coding <- function(model) {
  out <- .safe(model$contrasts)
  if (is.null(out) && inherits(model, "merMod")) {
    out <- .safe(attr(stats::model.matrix(model), "contrasts"))
    out <- Filter(is.array, out)
    if (length(out) == 0L) {
      out <- NULL
    }
  }
  out
}


# Factor levels for coefficients of contrast matrices with index-named columns.
# For `contr.treatment(3)`, the columns are named "2" and "3", which are the
# level indices and not the levels. The row names of the matrix are the factor
# levels. For a column that indicates one level (a single 1, else 0), the
# level is the row with the 1. Columns that are named like their level are
# not relabelled.
.contrast_level_labels <- function(fac, cm, x) {
  cn <- colnames(cm)
  if (is.null(cn) || !all(grepl("^[0-9]+$", cn))) {
    return(NULL)
  }
  lv <- rownames(cm)
  if (is.null(lv)) {
    lv <- if (is.factor(x)) levels(x) else as.character(sort(unique(x)))
  }
  if (length(lv) != nrow(cm)) {
    return(NULL)
  }
  col_labels <- vapply(
    seq_along(cn),
    function(j) {
      hit <- which(cm[, j] == 1)
      if (length(hit) == 1L && all(cm[-hit, j] == 0)) lv[hit] else NA_character_
    },
    character(1)
  )
  keep <- !is.na(col_labels) & col_labels != cn
  if (!any(keep)) {
    return(NULL)
  }
  stats::setNames(col_labels[keep], paste0(fac, cn[keep]))
}
