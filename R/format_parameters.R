#' @title Parameter names formatting
#' @name format_parameters
#'
#' @description This functions formats the names of model parameters (coefficients)
#'   to make them more human-readable.
#'
#' @param model A statistical model.
#' @param brackets A character vector of length two, indicating the opening and closing brackets.
#' @param ... Currently not used.
#'
#' @section Interpretation of Interaction Terms:
#' Note that the *interpretation* of interaction terms depends on many
#' characteristics of the model. The number of parameters, and overall
#' performance of the model, can differ *or not* between `a * b`,
#' `a : b`, and `a / b`, suggesting that sometimes interaction terms
#' give different parameterizations of the same model, but other times it gives
#' completely different models (depending on `a` or `b` being factors
#' of covariates, included as main effects or not, etc.). Their interpretation
#' depends of the full context of the model, which should not be inferred
#' from the parameters table alone - rather, we recommend to use packages
#' that calculate estimated marginal means or marginal effects, such as
#' \CRANpkg{modelbased}, \CRANpkg{emmeans}, \CRANpkg{ggeffects}, or
#' \CRANpkg{marginaleffects}. To raise awareness for this issue, you may use
#' `print(...,show_formula=TRUE)` to add the model-specification to the output
#' of the [`print()`][print.parameters_model] method for `model_parameters()`.
#'
#' @examples
#' model <- lm(Sepal.Length ~ Species * Sepal.Width, data = iris)
#' format_parameters(model)
#'
#' model <- lm(Sepal.Length ~ Petal.Length + (Species / Sepal.Width), data = iris)
#' format_parameters(model)
#'
#' model <- lm(Sepal.Length ~ Species + poly(Sepal.Width, 2), data = iris)
#' format_parameters(model)
#'
#' model <- lm(Sepal.Length ~ Species + poly(Sepal.Width, 2, raw = TRUE), data = iris)
#' format_parameters(model)
#' @return A (names) character vector with formatted parameter names. The value
#' names refer to the original names of the coefficients.
#' @export
format_parameters <- function(model, ...) {
  UseMethod("format_parameters")
}


#' @rdname format_parameters
#' @export
format_parameters.default <- function(model, brackets = c("[", "]"), ...) {
  # check for valid input
  .is_model_valid(model)
  .safe(.format_parameter_default(model, brackets = brackets, ...))
}


#' @export
format_parameters.parameters_model <- function(model, ...) {
  if (!is.null(attributes(model)$pretty_names)) {
    model$Parameter <- attributes(model)$pretty_names[model$Parameter]
  }
  model
}


# Utilities ---------------------------------------------------------------

.format_parameter_default <- function(
  model,
  effects = "fixed",
  brackets = c("[", "]"),
  ...
) {
  original_names <- parameter_names <- insight::find_parameters(
    model,
    effects = effects,
    flatten = TRUE
  )

  # save some time, if model info is passed as argument
  dot_args <- list(...)
  if (is.null(dot_args$model_info)) {
    info <- insight::model_info(model, verbose = FALSE)
  } else {
    info <- dot_args$model_info
  }

  ## TODO remove is.list() when insight 0.8.3 on CRAN
  if (is.null(info) || !is.list(info)) {
    info <- list(family = "unknown", link_function = "unknown")
  }

  # quick fix, for multivariate response models, we use
  # info from first model only
  if (
    insight::is_multivariate(model) &&
      !"is_zero_inflated" %in% names(info) &&
      !inherits(model, c("vgam", "vglm"))
  ) {
    info <- info[[1]]
  }

  # Type-specific changes
  types <- parameters_type(model)
  if (is.null(types)) {
    return(NULL)
  }
  level_labels <- attr(types, "level_labels")
  types$Parameter <- .clean_parameter_names(types$Parameter, full = TRUE)

  # special handling hurdle- and zeroinfl-models ---------------------
  if (isTRUE(info$is_zero_inflated) || isTRUE(info$is_hurdle)) {
    parameter_names <- gsub("^(count_|zero_)", "", parameter_names)
    types$Parameter <- gsub("^(count_|zero_)", "", types$Parameter)
  }

  # special handling polr ---------------------
  if (inherits(model, c("polr", "svyolr"))) {
    original_names <- gsub("Intercept: ", "", original_names, fixed = TRUE)
    parameter_names <- gsub("Intercept: ", "", parameter_names, fixed = TRUE)
  }

  # special handling bracl ---------------------
  if (inherits(model, "bracl")) {
    parameter_names <- gsub("(.*):(.*)", "\\2", parameter_names)
  }

  # special handling DirichletRegModel ---------------------
  dirich_names <- NULL
  if (inherits(model, "DirichletRegModel")) {
    cf <- stats::coef(model)
    if (model$parametrization == "common") {
      pattern <- paste0("(", paste(model$varnames, collapse = "|"), ")\\.(.*)")
      dirich_names <- parameter_names <- gsub(pattern, "\\2", names(unlist(cf)))
    } else {
      dirich_names <- parameter_names <- gsub(
        "(.*)\\.(.*)\\.(.*)",
        "\\3",
        names(unlist(cf))
      )
    }
    original_names <- parameter_names
    if (!is.null(dirich_names)) {
      types$Parameter <- dirich_names
    }
  }

  # remove "as.factor()", "log()" etc. from parameter names
  parameter_names <- .clean_parameter_names(parameter_names)

  for (i in seq_len(nrow(types))) {
    name <- types$Parameter[i]

    if (types$Type[i] %in% c("interaction", "nested", "simple")) {
      # Interaction or nesting

      # for "serp" models, coefficients end with ":1", ":2", etc. - we need
      # to take this into account when splitting the name into components.
      if (inherits(model, "serp")) {
        pattern <- "(:(?![0-9]+$))"
        components <- unlist(strsplit(name, pattern, perl = TRUE), use.names = FALSE)
      } else {
        components <- .split_interaction(name)
      }
      is_nested <- types$Type[i] == "nested"
      is_simple <- types$Type[i] == "simple"

      for (j in seq_along(components)) {
        if (components[j] %in% types$Parameter) {
          type <- types[types$Parameter == components[j], ]

          ## TODO check if this is ok...

          # for models with multiple response categories, we might have same
          # variable for each response, thus we have multiple rows here,
          # where only one row is required.

          if (nrow(type) > 1) {
            type <- type[1, ]
          }

          components[j] <- .format_parameter(
            components[j],
            variable = type$Variable,
            type = type$Type,
            level = type$Level,
            brackets = brackets,
            level_label = level_labels[components[j]]
          )
        } else if (components[j] %in% types$Secondary_Parameter) {
          type <- types[
            !is.na(types$Secondary_Parameter) &
              types$Secondary_Parameter == components[j],
          ]
          components[j] <- .format_parameter(
            components[j],
            variable = type[1, ]$Secondary_Variable,
            type = type[1, ]$Secondary_Type,
            level = type[1, ]$Secondary_Level,
            brackets = brackets,
            level_label = level_labels[components[j]]
          )
        }
      }
      parameter_names[i] <- .format_interaction(
        components = components,
        type = types[i, "Type"],
        is_nested = is_nested,
        is_simple = is_simple,
        ...
      )
    } else {
      # No interaction
      type <- types[i, ]
      parameter_names[i] <- .format_parameter(
        name,
        variable = type$Variable,
        type = type$Type,
        level = type$Level,
        brackets = brackets,
        level_label = level_labels[name]
      )
    }
  }

  # do some final formatting, like replacing underscores or dots with whitespace.
  parameter_names <- gsub("(\\.|_)(?![^\\[]*\\])", " ", parameter_names, perl = TRUE)
  # remove double spaces
  parameter_names <- gsub("  ", " ", parameter_names, fixed = TRUE)

  # "types$Parameter" here is cleaned, i.e. patterns like "log()", "as.factor()"
  # etc. are removed. However, these patterns are needed in "format_table()",
  # code-line x$Parameter <- attributes(x)$pretty_names[x$Parameter]
  # when we use "types$Parameter" here, matching of pretty names does not work,
  # so output will be NA resp. blank fields... Thus, I think we should use
  # the original parameter-names here.

  names(parameter_names) <- original_names # types$Parameter
  parameter_names
}


#' @keywords internal
.format_parameter <- function(
  name,
  variable,
  type,
  level,
  brackets = brackets,
  level_label = NULL
) {
  # Factors
  if (type == "factor") {
    name <- .format_factor(
      name = name,
      variable = variable,
      brackets = brackets,
      level = level_label
    )
  }

  # Logical
  if (type == "logical") {
    name <- .format_logical(name = name, brackets = brackets)
  }

  # Polynomials
  if (type %in% c("poly", "poly_raw")) {
    name <- .format_poly(
      name = name,
      variable = variable,
      type = type,
      degree = level,
      brackets = brackets
    )
  }

  # Splines
  if (type == "spline") {
    name <- .format_poly(
      name = name,
      variable = variable,
      type = type,
      degree = level,
      brackets = brackets
    )
  }

  # log-transformation
  if (type == "logarithm") {
    name <- .format_log(
      name = name,
      variable = variable,
      type = type,
      brackets = brackets
    )
  }

  # exp-transformation
  if (type == "exponentiation") {
    name <- .format_log(
      name = name,
      variable = variable,
      type = type,
      brackets = brackets
    )
  }

  # log-transformation
  if (type == "squareroot") {
    name <- .format_log(
      name = name,
      variable = variable,
      type = type,
      brackets = brackets
    )
  }

  # As Is
  if (type == "asis") {
    name <- variable
  }

  # Smooth
  if (type == "smooth") {
    name <- gsub("^smooth_(.*)\\[(.*)\\]", "\\2", name)
    name <- gsub("s(", "Smooth term (", name, fixed = TRUE)
  }

  # Ordered
  if (type == "ordered") {
    name <- paste(variable, level)
  }

  name
}


#' @keywords internal
.format_interaction <- function(
  components,
  type,
  is_nested = FALSE,
  is_simple = FALSE,
  interaction_mark = NULL,
  ...
) {
  # sep <- ifelse(is_nested | is_simple, " : ", " * ")
  # sep <- ifelse(is_nested, " / ", " * ")
  # sep <- ifelse(is_simple, " : ", ifelse(is_nested, " / ", " * "))
  if (is.null(interaction_mark)) {
    if (.unicode_symbols()) {
      sep <- "\u00D7"
    } else {
      sep <- "*"
    }
  } else {
    sep <- interaction_mark
  }

  # either use argument, or override with options
  sep <- paste0(" ", getOption("parameters_interaction", insight::trim_ws(sep)), " ")

  if (length(components) > 2) {
    if (type == "interaction") {
      components <- paste0(
        "(",
        paste(utils::head(components, -1), collapse = sep),
        ")",
        sep,
        utils::tail(components, 1)
      )
    } else {
      components <- paste(components, collapse = sep)
    }
  } else {
    components <- paste(components, collapse = sep)
  }
  components
}


# format classes -----------------------------

#' @keywords internal
.format_factor <- function(name, variable, brackets = c("[", "]"), level = NULL) {
  default_level <- sub(variable, "", name, fixed = TRUE)
  # `level` differs from the coefficient name without the variable name for
  # contrast matrices without column names, where it is the factor level
  # instead of the level index
  if (
    is.null(level) ||
      length(level) != 1L ||
      is.na(level) ||
      identical(level, gsub(variable, "", name, fixed = TRUE))
  ) {
    level <- default_level
  }

  # special handling for "cut()"
  pattern_cut_right <- "^\\((.*),(.*)\\]$"
  pattern_cut_left <- "^\\[(.*),(.*)\\)$"

  if (all(grepl(pattern_cut_right, level))) {
    lower_bounds <- gsub(pattern_cut_right, "\\1", level)
    upper_bounds <- gsub(pattern_cut_right, "\\2", level)
    level <- paste0(">", as.numeric(lower_bounds), "-", upper_bounds)
  } else if (all(grepl(pattern_cut_left, level))) {
    lower_bounds <- gsub(pattern_cut_left, "\\1", level)
    upper_bounds <- gsub(pattern_cut_left, "\\2", level)
    level <- paste0(lower_bounds, "-<", as.numeric(upper_bounds))
  }
  paste0(variable, " ", brackets[1], level, brackets[2])
}


#' @keywords internal
.format_poly <- function(name, variable, type, degree, brackets = c("[", "]")) {
  paste0(
    variable,
    " ",
    brackets[1],
    format_order(as.numeric(degree), textual = FALSE),
    " degree",
    brackets[2]
  )
}


#' @keywords internal
.format_logical <- function(name, brackets = c("[", "]")) {
  paste0(sub("TRUE$", "", name), " ", brackets[1], "TRUE", brackets[2])
}


#' @keywords internal
.format_log <- function(name, variable, type, brackets = c("[", "]")) {
  paste0(variable, " ", brackets[1], gsub("(.*)\\((.*)\\)", "\\1", name), brackets[2])
}


#' @keywords internal
.format_ordered <- function(degree, brackets = c("[", "]")) {
  switch(
    degree,
    .L = paste0(brackets[1], "linear", brackets[2]),
    .Q = paste0(brackets[1], "quadratic", brackets[2]),
    .C = paste0(brackets[1], "cubic", brackets[2]),
    paste0(
      brackets[1],
      parameters::format_order(
        as.numeric(gsub("^", "", degree, fixed = TRUE)),
        textual = FALSE
      ),
      " degree",
      brackets[2]
    )
  )
}


# replace pretty names with value labels, when present ---------------

.format_value_labels <- function(params, model = NULL) {
  pretty_labels <- NULL
  if (is.null(model)) {
    model <- .get_object(params)
  }
  if (inherits(model, "glht")) {
    return(.format_glht_labels(params, model))
  }

  # validation check
  if (!is.null(model) && insight::is_regression_model(model) && !is.data.frame(model)) {
    # get data, but exclude response - we have no need for that label
    mf <- insight::get_data(model, source = "mf", verbose = FALSE)
    # sanity check - any labels (value labels)?
    has_labels <- vapply(
      mf,
      function(i) !is.null(attr(i, "labels", exact = TRUE)),
      logical(1)
    )
    # if we don't have value labels, we try to get data from environment
    # (which may preserve variable labels set via the labelled package)
    if (!any(has_labels)) {
      mf <- insight::get_data(model, source = "environment", verbose = FALSE)
      # for on-the-fly factor conversions in the formula (e.g., factor(cyl)),
      # insight::get_data() returns the original column (e.g., "cyl"), not the
      # expression column (e.g., "factor(cyl)"). Use insight::find_terms() to
      # detect such conversions and manually add converted columns, mirroring
      # the approach in .find_factor_levels(). Only add when the original
      # variable has a variable label, to preserve format_parameters formatting
      # for unlabelled on-the-fly factors (e.g., "as.factor(am)1" → "am [1]").
      if (!is.null(mf)) {
        model_terms <- .safe(insight::find_terms(model, verbose = FALSE))
        if (!is.null(model_terms[["conditional"]])) {
          factor_terms <- grep(
            "(as\\.factor|factor|as\\.character)",
            model_terms[["conditional"]],
            value = TRUE
          )
          cleaned_terms <- gsub(
            "(as\\.factor|factor|as\\.character)\\((.*)\\)",
            "\\2",
            factor_terms
          )
          for (k in seq_along(factor_terms)) {
            ft <- factor_terms[k] # e.g. "factor(cyl)"
            orig <- cleaned_terms[k] # e.g. "cyl"
            if (orig %in% colnames(mf) && !ft %in% colnames(mf)) {
              orig_label <- attr(mf[[orig]], "label", exact = TRUE)
              if (!is.null(orig_label)) {
                mf[[ft]] <- as.factor(mf[[orig]])
                attr(mf[[ft]], "label") <- orig_label
              }
            }
          }
        }
      }
    }
    # for some models (e.g., Arima), the data is a time series, not a data
    # frame. There are no labels then, so we keep the default pretty names
    if (!is.data.frame(mf)) {
      mf <- data.frame()
    }
    resp <- insight::find_response(model, combine = FALSE)
    mf <- mf[, setdiff(colnames(mf), resp), drop = FALSE]

    # return variable labels, and for factors/characters, add labels for each level.
    # character variables must be handled like factors (creating one entry per unique
    # value), otherwise the lengths of lbs and preds will differ and setNames() fails,
    # causing ALL labels to be lost (fix for issue #1142).
    lbs <- lapply(colnames(mf), function(i) {
      vec <- mf[[i]]
      if (is.factor(vec) || is.character(vec)) {
        variable_label <- attr(vec, "label", exact = TRUE)
        value_labels <- names(attr(vec, "labels", exact = TRUE))
        if (is.null(variable_label)) {
          variable_label <- i
        }
        if (is.null(value_labels)) {
          if (is.character(vec)) {
            value_labels <- levels(as.factor(vec))
          } else {
            value_labels <- levels(vec)
          }
        }
        out <- paste0(variable_label, " [", value_labels, "]")
      } else {
        out <- attr(vec, "label", exact = TRUE)
      }
      if (is.null(out)) {
        i
      } else {
        out
      }
    })

    # coefficient names (not labels)
    preds <- lapply(colnames(mf), function(i) {
      if (is.character(mf[[i]])) {
        mf[[i]] <- as.factor(mf[[i]])
      }
      if (is.factor(mf[[i]])) {
        i <- paste0(i, levels(mf[[i]]))
      }
      i
    })

    # name elements
    names(lbs) <- names(preds) <- colnames(mf)
    pretty_labels <- .safe(stats::setNames(
      unlist(lbs, use.names = FALSE),
      unlist(preds, use.names = FALSE)
    ))

    # retrieve pretty names attribute
    pn <- attributes(params)$pretty_names
    # replace former pretty names with labels, if we have any labels
    # (else, default pretty names are returned)
    if (!is.null(pretty_labels)) {
      # for models from pscl, we have "count_" and "zero_" prefixes, which
      # we need to add to the "pretty_labels" names, so that we can match
      # them with the parameters
      if (inherits(model, c("zeroinfl", "hurdle"))) {
        pretty_labels <- c(
          stats::setNames(pretty_labels, paste0("count_", names(pretty_labels))),
          stats::setNames(pretty_labels, paste0("zero_", names(pretty_labels)))
        )
      }
      # check if we have any interactions, and if so, create combined labels
      interactions <- pn[lengths(lapply(names(pn), .split_interaction)) > 1]
      if (length(interactions)) {
        labs <- NULL
        for (i in names(interactions)) {
          # extract single coefficient names from interaction term
          out <- .split_interaction(i)
          # combine labels; fall back to pretty_names when a component has no
          # label entry (e.g. for on-the-fly factor conversions like factor(kid5))
          labs <- c(
            labs,
            paste(
              vapply(
                out,
                function(l) {
                  lbl <- pretty_labels[l]
                  if (is.na(lbl)) {
                    lbl <- pn[l]
                  }
                  lbl
                },
                character(1)
              ),
              collapse = " * "
            )
          )
        }
        # add interaction terms to labels string
        names(labs) <- names(interactions)
        pretty_labels <- c(pretty_labels, labs)
      }
      # make sure "invalid" labels are ignored
      common_labels <- intersect(names(pretty_labels), names(pn))
      pn[common_labels] <- pretty_labels[common_labels]
    }
    pretty_labels <- pn
  }

  # missing labels return original parameter name (e.g., variance components in mixed models)
  out <- stats::setNames(params$Parameter, params$Parameter)
  pretty_labels <- pretty_labels[names(pretty_labels) %in% params$Parameter]
  label_idx <- match(params$Parameter, names(pretty_labels))
  has_label <- !is.na(label_idx)
  out[has_label] <- pretty_labels[label_idx[has_label]]

  out
}


.format_glht_labels <- function(params, model) {
  out <- stats::setNames(params$Parameter, params$Parameter)
  terms <- names(model$coef)
  if (!length(terms)) {
    return(out)
  }
  term_table <- .data_frame(Parameter = terms)
  attr(term_table, "pretty_names") <- stats::setNames(terms, terms)
  labels <- .format_value_labels(term_table, model$model)

  keys <- paste(rownames(model$linfct), model$rhs)
  keys[duplicated(keys) | duplicated(keys, fromLast = TRUE)] <- NA_character_
  rows <- match(sub(" (==|<=|>=) ([^ ]+)$", " \\2", out), keys)
  out[] <- vapply(
    seq_along(out),
    function(i) {
      original <- out[[i]]
      if (is.na(rows[i])) {
        return(original)
      }
      used <- terms[which(model$linfct[rows[i], ] != 0)]
      if (!length(used) || identical(unname(labels[used]), used)) {
        return(original)
      }

      # Match whole coefficient names, with longer expressions before their parts.
      used <- used[order(nchar(used), decreasing = TRUE)]
      escaped <- gsub("([][{}()+*^$|\\\\?.])", "\\\\\\1", used)
      pattern <- paste0(
        "(?<![[:alnum:]_.])(?:",
        paste(escaped, collapse = "|"),
        ")(?![[:alnum:]_.])"
      )
      locations <- gregexpr(pattern, original, perl = TRUE)
      matches <- regmatches(original, locations)[[1]]

      # Matrix contrasts can carry arbitrary names. Relabel complete expressions.
      masked <- original
      regmatches(masked, locations) <- list(rep("0", length(matches)))
      if (!setequal(matches, used) || !grepl("^[[:space:]0-9.eE+*/():<>=-]+$", masked)) {
        return(original)
      }
      regmatches(original, locations) <- list(unname(labels[matches]))
      original
    },
    character(1)
  )
  out
}


# helper -------------------

.unicode_symbols <- function() {
  # symbols only work on windows from R 4.2 and higher
  win_os <- tryCatch(
    {
      si <- Sys.info()
      if (is.null(si["sysname"])) {
        FALSE
      } else {
        si["sysname"] == "Windows" || startsWith(R.version$os, "mingw")
      }
    },
    error = function(e) {
      TRUE
    }
  )
  l10n_info()[["UTF-8"]] &&
    ((win_os && getRversion() >= "4.2") || (!win_os && getRversion() >= "4.0"))
}
