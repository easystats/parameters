#' This function adds meta-information to the returned parameters data frame,
#' usually used for printing etc. Prettifying names can be time consuming, if
#' it is not necessary to have pretty names, set `pretty_names = FALSE`
#'
#' @keywords internal
#' @noRd
.add_model_parameters_attributes <- function(
  params,
  model,
  ci,
  exponentiate = FALSE,
  bootstrap = FALSE,
  iterations = 1000,
  ci_method = NULL,
  p_adjust = NULL,
  include_info = FALSE,
  verbose = TRUE,
  group_level = FALSE,
  wb_component = FALSE,
  modelinfo = NULL,
  effects = NULL,
  ...
) {
  # these models only have a single table component, hence, we need no caption
  # like "fixed effects" or similar.
  # fmt: skip
  .models_with_no_caption <- c(
    "mediate", "emmGrid", "emm_list", "summary_emm", "lm", "averaging",
    "glm", "coxph", "bfsl", "deltaMethod", "phylolm", "phyloglm"
  )

  # capture additional arguments
  dot.arguments <- list(...)

  # model info
  if (is.null(modelinfo)) {
    info <- .safe(suppressWarnings(insight::model_info(model, verbose = FALSE)))
  } else {
    info <- modelinfo
  }

  if (is.null(info)) {
    info <- list(family = "unknown", link_function = "unknown")
  }

  # for simplicity, we just use the model information from the first formula
  # when we have multivariate response models...
  if (
    insight::is_multivariate(model) &&
      !"is_zero_inflated" %in% names(info) &&
      !inherits(model, c("vgam", "vglm"))
  ) {
    info <- info[[1]]
  }

  # add regular attributes
  if (isFALSE(dot.arguments$pretty_names)) {
    attr(params, "pretty_names") <- params$Parameter
  } else if (is.null(attr(params, "pretty_names", exact = TRUE))) {
    attr(params, "pretty_names") <- suppressWarnings(format_parameters(
      model,
      model_info = info,
      ...
    ))
  }

  # update vcov, if not supported, so we don't save wrong attribute
  if (!.check_vcov_supported(model, dot.arguments$vcov, verbose = FALSE)) {
    dot.arguments$vcov <- dot.arguments$vcov_args <- NULL
  }

  attr(params, "ci") <- ci
  attr(params, "ci_method") <- .format_ci_method_name(ci_method)
  attr(params, "df_method") <- .format_ci_method_name(ci_method)
  attr(params, "verbose") <- verbose
  attr(params, "exponentiate") <- exponentiate
  attr(params, "ordinal_model") <- isTRUE(info$is_ordinal) || isTRUE(info$is_multinomial)
  attr(params, "linear_model") <- isTRUE(info$is_linear)
  attr(params, "mixed_model") <- isTRUE(info$is_mixed)
  attr(params, "n_obs") <- info$n_obs
  attr(params, "model_class") <- as.character(class(model))
  attr(params, "bootstrap") <- bootstrap
  attr(params, "iterations") <- iterations
  attr(params, "p_adjust") <- .valid_p_adjust(p_adjust, model)
  attr(params, "robust_vcov") <- !is.null(dot.arguments$vcov)
  attr(params, "robust_vcov_type") <- dot.arguments$vcov
  attr(params, "ignore_group") <- isFALSE(group_level)
  attr(params, "ran_pars") <- isFALSE(group_level)
  # some methods resolve the "grouplevel" alias into effects = "random" plus
  # group_level = TRUE early on; undo that here so the attribute always
  # records what the user asked for
  if (isTRUE(group_level) && identical(effects, "random")) {
    effects <- "grouplevel"
  }
  attr(params, "effects") <- effects
  attr(params, "show_summary") <- isTRUE(include_info)
  attr(params, "log_link") <- isTRUE(grepl("log", info$link_function, fixed = TRUE))
  attr(params, "logit_link") <- isTRUE(identical(info$link_function, "logit"))

  # save model call
  attr(params, "model_call") <- .safe(insight::get_call(model))

  # use tryCatch, these might fail...
  attr(params, "test_statistic") <- .safe(insight::find_statistic(model))
  attr(params, "log_response") <- .safe(isTRUE(grepl(
    "log",
    insight::find_transformation(model),
    fixed = TRUE
  )))
  attr(params, "log_predictors") <- .safe(any(grepl(
    "log",
    unlist(insight::find_terms(model, verbose = FALSE)[c(
      "conditional",
      "zero_inflated",
      "instruments"
    )]),
    fixed = TRUE
  )))

  # save if model is multivariate response model
  if (isTRUE(info$is_multivariate)) {
    attr(params, "multivariate_response") <- TRUE
  }

  # if we have a complex random-within-between model, don't show first title element
  if (
    isTRUE(wb_component) &&
      !is.null(params$Component) &&
      any(c("within", "between") %in% params$Component)
  ) {
    attr(params, "no_caption") <- TRUE
  }

  # for additional infos, add R2, RMSE
  if (isTRUE(include_info) && requireNamespace("performance", quietly = TRUE)) {
    rsq <- .safe(suppressWarnings(performance::r2(model)))
    attr(params, "r2") <- rsq
    rmse <- .safe(performance::performance_rmse(model))
    attr(params, "rmse") <- rmse
  }

  # Models for which titles should be removed - here we add exceptions for
  # objects that should not have a table headline like "# Fixed Effects", when
  # there is nothing else than fixed effects (redundant title)
  if (inherits(model, .models_with_no_caption)) {
    attr(params, "no_caption") <- TRUE
    attr(params, "title") <- ""
  }

  # weighted nobs
  weighted_nobs <- .safe({
    w <- insight::get_weights(model, remove_na = TRUE, null_as_ones = TRUE)
    round(sum(w))
  })
  attr(params, "weighted_nobs") <- weighted_nobs

  # model formula
  model_formula <- .safe(insight::safe_deparse(
    insight::find_formula(model, verbose = FALSE)$conditional
  )) # nolint
  attr(params, "model_formula") <- model_formula

  # column name for coefficients - for emm_list, we can have
  # multiple different names for the parameter column. for other
  # models, check whether we have coefficient, odds ratios, IRR etc.
  if (inherits(model, "emm_list")) {
    coef_col1 <- .find_coefficient_type(info, exponentiate, model[[1]])
    coef_col2 <- .find_coefficient_type(info, exponentiate, model[[2]])
    attr(params, "coefficient_name") <- coef_col1
    attr(params, "coefficient_name2") <- coef_col2
  } else {
    coef_col <- .find_coefficient_type(info, exponentiate, model)
    attr(params, "coefficient_name") <- coef_col
    attr(params, "zi_coefficient_name") <- if (isTRUE(exponentiate)) {
      "Odds Ratio"
    } else {
      "Log-Odds"
    }
  }

  # special handling for meta analysis. we need additional
  # information about study weights
  if (inherits(model, c("rma", "rma.uni"))) {
    rma_data <- .safe(insight::get_data(model, verbose = FALSE))
    attr(params, "data") <- rma_data
    attr(params, "study_weights") <- 1 / model$vi
  }

  # special handling for meta analysis again, but these objects save the
  # inverse weighting information in a different column.
  if (inherits(model, c("meta_random", "meta_fixed", "meta_bma"))) {
    rma_data <- .safe(insight::get_data(model, verbose = FALSE))
    attr(params, "data") <- rma_data
    attr(params, "study_weights") <- 1 / params$SE^2
  }

  # should coefficients be grouped?
  if ("groups" %in% names(dot.arguments)) {
    attr(params, "coef_groups") <- dot.arguments[["groups"]]
  }

  # now comes all the digits stuff...
  defaults <- list(digits = 2, ci_digits = NULL, p_digits = 3, footer_digits = 3)

  for (arg in names(defaults)) {
    if (arg %in% names(dot.arguments)) {
      attr(params, arg) <- dot.arguments[[arg]]
    } else {
      attr(params, arg) <- defaults[[arg]]
    }
  }

  if ("s_value" %in% names(dot.arguments)) {
    attr(params, "s_value") <- dot.arguments[["s_value"]]
  }

  # pd?
  if (isTRUE(dot.arguments[["pd"]]) && !is.null(params[["p"]])) {
    params$pd <- bayestestR::p_to_pd(params[["p"]])
  }

  # add CI, and reorder
  if (!"CI" %in% colnames(params) && length(ci) == 1) {
    params$CI <- ci
    ci_pos <- grep("CI_low", colnames(params), fixed = TRUE)
    if (length(ci_pos)) {
      if (length(ci_pos) > 1) {
        ci_pos <- ci_pos[1]
      }
      a <- attributes(params)
      params <- params[c(1:(ci_pos - 1), ncol(params), ci_pos:(ncol(params) - 1))]
      attributes(params) <- utils::modifyList(a, attributes(params))
    }
  }

  # include reference level?
  if (isTRUE(dot.arguments[["include_reference"]])) {
    a <- attributes(params)
    params <- .safe(.add_reference_level(params, model), params)
    attributes(params) <- utils::modifyList(a, attributes(params))
  }

  # add parameters with value and variable
  params <- .add_parameter_labels(params, model, dot.arguments$pretty_names)

  row.names(params) <- NULL
  params
}


.add_parameter_labels <- function(params, model, pretty_names) {
  if (isFALSE(pretty_names)) {
    return(params)
  }
  attr(params, "pretty_labels") <- .format_value_labels(params, model)
  group_labels <- .find_random_group_labels(params, model)
  if (identical(pretty_names, "labels")) {
    params <- .label_random_groups(params, group_labels)
  } else if (length(group_labels)) {
    attr(params, "pretty_group_labels") <- group_labels
  }
  params
}


.find_random_group_labels <- function(params, model) {
  random <- which(params$Effects == "random" & !is.na(params$Group))
  if (!length(random)) {
    return(NULL)
  }

  variables <- intersect(
    params$Group[random],
    .safe(insight::find_random(model, flatten = TRUE))
  )
  if (!length(variables)) {
    return(NULL)
  }

  model_data <- .safe(insight::get_data(model, source = "environment", verbose = FALSE))
  if (!is.data.frame(model_data)) {
    return(NULL)
  }

  variable_labels <- vapply(
    variables,
    function(variable) {
      label <- attr(model_data[[variable]], "label", exact = TRUE)
      if (is.character(label) && length(label) == 1L && !is.na(label) && nzchar(label)) {
        label
      } else {
        NA_character_
      }
    },
    character(1)
  )
  variable_labels[!is.na(variable_labels)]
}


.label_random_groups <- function(params, group_labels) {
  if (!length(group_labels)) {
    return(params)
  }

  groups <- as.character(params$Group)
  # A grouping variable can also be named "Residual".
  residual <- groups == "Residual" & params$Parameter == "SD (Observations)"
  rows <- which(params$Effects == "random" & !residual & groups %in% names(group_labels))
  if (length(rows)) {
    groups[rows] <- group_labels[groups[rows]]
    params$Group <- groups
  }
  params
}


.apply_parameter_labels <- function(params) {
  attr(params, "pretty_names") <- attr(params, "pretty_labels", exact = TRUE)
  .label_random_groups(params, attr(params, "pretty_group_labels", exact = TRUE))
}


#' Format CI method name when stored as an attribute
#'
#' @keywords internal
#' @noRd
.format_ci_method_name <- function(ci_method) {
  if (is.null(ci_method)) {
    return(NULL)
  }

  switch(
    tolower(ci_method),
    # abbreviations
    eti = ,
    hdi = ,
    si = toupper(ci_method),
    # named after people
    satterthwaite = ,
    kenward = ,
    wald = insight::format_capitalize(ci_method),
    # special cases
    bci = ,
    bcai = "BCa",
    # no change otherwise
    ci_method
  )
}


#' This function formats the column name of the printed output, to reflect
#' the correct type of coefficient.
#'
#' @keywords internal
#' @noRd
.find_coefficient_type <- function(info, exponentiate, model = NULL) {
  # handle emmeans
  if (!is.null(model) && inherits(model, "emmGrid")) {
    s <- summary(model)
    name <- attributes(s)$estName
    if (!is.null(name)) {
      coef_col <- switch(
        name,
        prob = "Probability",
        odds.ratio = "Odds Ratio",
        emmean = "Marginal Means",
        rate = "Estimated Counts",
        ratio = "Ratio",
        "Coefficient"
      )
    }
    return(coef_col)
  }

  # no information about coefficient
  if (is.null(info) || info$family == "unknown") {
    return("Coefficient")
  }

  # find name when argument `exponentiate = TRUE`
  if (isTRUE(exponentiate)) {
    return(.name_for_exponentiated(info))
  }

  .name_for_nonexponentiated(info)
}


.name_for_exponentiated <- function(info, coef_col = "Coefficient") {
  if (info$is_exponential && identical(info$link_function, "log")) {
    coef_col <- "Prevalence Ratio"
  } else if (info$is_probit) {
    coef_col <- "Coefficient"
  } else if (
    (info$is_binomial && info$is_logit) ||
      info$is_ordinal ||
      info$is_multinomial ||
      info$is_categorical
  ) {
    coef_col <- "Odds Ratio"
  } else if (info$is_binomial && !info$is_logit) {
    if (identical(info$link_function, "identity")) {
      coef_col <- "Exp. Risk"
    } else if (identical(info$link_function, "log")) {
      coef_col <- "Risk Ratio"
    }
  } else if (
    info$is_count && (is.null(info$link_function) || identical(info$link_function, "log"))
  ) {
    coef_col <- "IRR"
  }
  coef_col
}


.name_for_nonexponentiated <- function(info, coef_col = "Coefficient") {
  if (info$is_exponential && identical(info$link_function, "log")) {
    coef_col <- "Log-Prevalence"
  } else if (info$is_probit) {
    coef_col <- "Z-Score"
  } else if (
    (info$is_binomial && info$is_logit) ||
      info$is_ordinal ||
      info$is_multinomial ||
      info$is_categorical
  ) {
    coef_col <- "Log-Odds"
  } else if (info$is_binomial && !info$is_logit) {
    if (identical(info$link_function, "identity")) {
      coef_col <- "Risk"
    } else if (identical(info$link_function, "log")) {
      coef_col <- "Log-Risk"
    }
  } else if (
    info$is_count && (is.null(info$link_function) || identical(info$link_function, "log"))
  ) {
    coef_col <- "Log-Mean"
  }
  coef_col
}


.is_valid_exponentiate_argument <- function(exponentiate) {
  isTRUE(exponentiate) || identical(exponentiate, "nongaussian")
}


#' This function exponentiates coefficients, e.g. to return odds ratios instead
#' of log-odds ratios.
#'
#' @keywords internal
#' @noRd
.exponentiate_parameters <- function(params, model = NULL, exponentiate = TRUE) {
  # "exponentiate" must be
  # - TRUE, will always exponentiate all coefficients
  # - "nongaussian", will exponentiate all coefficients for models with non-gaussian family
  if (!.is_valid_exponentiate_argument(exponentiate)) {
    return(params)
  }

  # check if non-gaussian applies
  if (
    !is.null(model) &&
      insight::model_info(model, verbose = FALSE)$is_linear &&
      identical(exponentiate, "nongaussian")
  ) {
    return(params)
  }

  # pattern for marginaleffects objects
  if (is.null(attr(params, "coefficient_name"))) {
    pattern <- "^(Coefficient|Mean|Median|MAP|Std_Coefficient|CI_|Std_CI)"
  } else {
    pattern <- sprintf(
      "^(Coefficient|Mean|Median|MAP|Std_Coefficient|%s|CI_|Std_CI)",
      attr(params, "coefficient_name")
    )
  }

  columns <- grepl(pattern = pattern, colnames(params))
  if (any(columns)) {
    if (inherits(model, "mvord")) {
      rows <- params$Component != "correlation"
    } else if (is.null(params$Component)) {
      rows <- seq_len(nrow(params))
    } else {
      # don't exponentiate dispersion
      rows <- !tolower(params$Component) %in% c("dispersion", "residual")
    }
    params[rows, columns] <- exp(params[rows, columns])
    if (all(c("Coefficient", "SE") %in% names(params))) {
      params$SE[rows] <- params$Coefficient[rows] * params$SE[rows]
    }
  }
  params
}


#' this function extracts the table with cleaned parameter names, extracted
#' from `insight::clean_parameters()`. it first checks whether this object
#' is saved as attribute, and if not, calls `insight::clean_parameters()`.
#'
#' @keywords internal
#' @noRd
.get_cleaned_parameters <- function(params, model) {
  # check if we have cleaned parameters as attributes
  cp <- attributes(params)$clean_parameters
  # if not, add
  if (is.null(cp)) {
    cp <- insight::clean_parameters(model)
  }
  cp
}


#' this function extract "prettified" parameter names, using
#' `insight::clean_parameters()`, and matches them with the parameter names.
#' the result is a named vector, added as attributes to the output
#'
#' @keywords internal
#' @noRd
.add_pretty_names <- function(params, model) {
  attr(params, "model_class") <- class(model)
  # check if we have cleaned parameters as attributes
  cp <- .get_cleaned_parameters(params, model)
  clean_params <- cp[cp$Parameter %in% params$Parameter, ]

  named_clean_params <- stats::setNames(
    clean_params$Cleaned_Parameter[match(params$Parameter, clean_params$Parameter)],
    params$Parameter
  )

  # add Group variable
  if (!is.null(clean_params$Group) && any(nzchar(clean_params$Group, keepNA = TRUE))) {
    params$Group <- .safe(gsub("(.*): (.*)", "\\2", clean_params$Group))
  }

  # add Response variable for categorical and multinomial models (#1277), so
  # coefficients can be assigned to their response level
  if (
    !"Response" %in% colnames(params) &&
      !is.null(clean_params$Response) &&
      !all(is.na(clean_params$Response))
  ) {
    params$Response <- clean_params$Response[match(params$Parameter, clean_params$Parameter)]
  }

  attr(params, "cleaned_parameters") <- named_clean_params
  attr(params, "pretty_names") <- named_clean_params

  params
}


#' @keywords internal
.add_anova_attributes <- function(
  params,
  model,
  ci,
  test = NULL,
  alternative = NULL,
  p_adjust = NULL,
  ...
) {
  dot.arguments <- lapply(match.call(expand.dots = FALSE)$`...`, function(x) x) # nolint

  attr(params, "ci") <- ci
  attr(params, "model_class") <- class(model)
  attr(params, "anova_type") <- .anova_type(model)
  attr(params, "text_alternative") <- .anova_alternative(params, alternative)
  attr(params, "p_adjust") <- .valid_p_adjust(p_adjust, model)

  if (inherits(model, "Anova.mlm") && !identical(test, "univariate")) {
    attr(params, "anova_test") <- model$test
  }

  # some tweaks for MANOVA, so outputs of manova(model) and car::Manova(model)
  # look the same, see #833
  if (inherits(model, "maov") && is.null(test) && "Pillai" %in% names(params)) {
    attr(params, "anova_test") <- "Pillai"
    names(params)[names(params) == "Pillai"] <- "Statistic"
  }

  # here we add exception for objects that should not have a table headline
  if (inherits(model, c("aov", "anova", "lm"))) {
    attr(params, "title") <- ""
  }

  if ("digits" %in% names(dot.arguments)) {
    attr(params, "digits") <- eval(dot.arguments[["digits"]])
  } else {
    attr(params, "digits") <- 2
  }

  if ("ci_digits" %in% names(dot.arguments)) {
    attr(params, "ci_digits") <- eval(dot.arguments[["ci_digits"]])
  } else {
    attr(params, "ci_digits") <- NULL
  }

  if ("p_digits" %in% names(dot.arguments)) {
    attr(params, "p_digits") <- eval(dot.arguments[["p_digits"]])
  } else {
    attr(params, "p_digits") <- 3
  }

  if ("s_value" %in% names(dot.arguments)) {
    attr(params, "s_value") <- eval(dot.arguments[["s_value"]])
  }

  params
}


.additional_arguments <- function(x, value, default) {
  add_args <- attributes(x)$additional_arguments

  if (length(add_args) > 0 && value %in% names(add_args)) {
    out <- add_args[[value]]
  } else {
    out <- attributes(x)[[value]]
  }

  if (is.null(out)) {
    out <- default
  }

  out
}


#' checks for valid inputs in model_parameters(). E.g., some models don't support
#' the "vcov" argument - this should not be silently ignored, but rather the user
#' should be informed that robust SE are not available for that model.
#'
#' @keywords internal
#' @noRd
.check_dots <- function(
  dots,
  not_allowed,
  model_class,
  function_name = "model_parameters",
  verbose = TRUE
) {
  # remove arguments that are NULL
  dots <- insight::compact_list(dots)

  # return if no args
  if (!length(dots) || is.null(dots)) {
    return(NULL)
  }

  not_allowed <- not_allowed[which(not_allowed %in% names(dots))]
  if (length(not_allowed)) {
    if (verbose) {
      not_allowed_string <- datawizard::text_concatenate(not_allowed)
      # silently dropping a requested vcov changes the inference the user
      # asked for, so this deserves a warning rather than a message
      if (any(c("vcov", "vcov_args") %in% not_allowed)) {
        alert_fun <- insight::format_warning
      } else {
        alert_fun <- insight::format_alert
      }
      alert_fun(
        sprintf(
          "Following arguments are not supported in %s() for models of class %s and will be ignored: %s",
          sQuote(function_name),
          sQuote(model_class),
          dQuote(not_allowed_string)
        ),
        sprintf(
          "In case you obtain expected results, please run %s() again without specifying the above mentioned arguments.",
          sQuote(function_name)
        )
      )
    }
    dots[not_allowed] <- NULL
    if (!length(dots)) {
      dots <- NULL
    }
  }
  dots
}


# Many `standard_error()` methods accept `...` but never use `vcov`. Returns
# `TRUE` if the method for this model can use `vcov`, and warns otherwise.
.check_vcov_supported <- function(model, vcov, verbose = TRUE) {
  if (is.null(vcov)) {
    return(TRUE)
  }

  # some model classes already compute robust SE, which we will return here
  if (inherits(model, "gee")) {
    if (verbose) {
      insight::format_warning(
        "Models of class `gee` only return one type of robust standard errors and the `vcov` type is ignored."
      )
    }
    return(TRUE)
  }

  ns <- asNamespace("parameters")
  method <- NULL

  for (cl in c(class(model), "default")) {
    method <- utils::getS3method("standard_error", cl, optional = TRUE, envir = ns)
    if (!is.null(method)) break
  }

  supported <- "vcov" %in%
    names(formals(method)) ||
    any(c("standard_error.default", ".check_vcov_args") %in% all.names(body(method)))

  if (!supported && isTRUE(verbose)) {
    insight::format_warning(sprintf(
      "The `vcov` argument is not supported for models of class %s and will be ignored.",
      sQuote(class(model)[1])
    ))
  }
  supported
}


# functions to check if necessary default argument was provided ------------

.is_model_valid <- function(model) {
  if (missing(model) || is.null(model)) {
    insight::format_error(paste0(
      "You must provide a model-object. Argument ",
      sQuote("model"),
      " cannot be missing or ",
      sQuote("NULL"),
      "."
    ))
  }
}
