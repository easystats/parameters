# output-format helper  -------------------------

# global definitions of coefficient types and names

# The coefficient column in the printed output is renamed, based on the model.
# But for instance, for random effects, however, which are on a different scale,
# we want a different name for this column. Since print.parameters_model() splits
# components into different tables, we change the column name for those "tables"
# that contain the random effects or zero-inflation parameters
.all_coefficient_types <- c(
  "Odds Ratio",
  "Risk Ratio",
  "Prevalence Ratio",
  "IRR",
  "Log-Odds",
  "Log-Mean",
  "Log-Ratio",
  "Log-Prevalence",
  "Probability",
  "Marginal Means",
  "Estimated Counts",
  "Ratio",
  "Z-Score",
  "exp(Z-Score)"
)

.all_coefficient_names <- c(
  "Coefficient",
  "Std_Coefficient",
  "Estimate",
  "Median",
  "Mean",
  "MAP"
)

# global definition of valid "style" shortcuts
.style_shortcuts <- c("ci_p2", "ci", "ci_p", "se", "se_p", "se_p2", "est", "coef")
.select_shortcuts <- c("minimal", "short")


# ------------------------------------------------------------------------
# Converts a style shortcut (like "ci_p") into a glue-compatible string --
# ------------------------------------------------------------------------

.convert_to_glue_syntax <- function(style, linesep = NULL) {
  # set default line separator
  if (is.null(linesep)) {
    linesep <- " "
  }

  # Map style shortcuts to specific glue formatting strings
  if (is.null(style)) {
    style <- "ci_p2"
  }

  style <- switch(
    style,
    # style: estimate and CI, p-value in separate column
    minimal = ,
    ci_p2 = paste0("{estimate}", linesep, "({ci})|{p}"),
    # style: estimate and CI, no p
    ci = paste0("{estimate}", linesep, "({ci})"),
    # style: estimate, p-stars and CI
    ci_p = paste0("{estimate}{stars}", linesep, "({ci})"),
    # style: estimate and SE, no p
    se = paste0("{estimate}", linesep, "({se})"),
    # style: estimate, p-stars and SE
    se_p = paste0("{estimate}{stars}", linesep, "({se})"),
    # style: estimate and SE, p-value in separate column
    short = paste0("{estimate}", linesep, "({se})|{p}"),
    se_p2 = paste0("{estimate}", linesep, "({se})|{p}"),
    # style: only estimate
    est = ,
    coef = "{estimate}",
    style
  )

  # replace \n for now with default line-separators
  gsub("\n", linesep, style, fixed = TRUE)
}


# -----------------------------------------------------------------------------
# Appends a row containing the number of observations at the bottom of the table
# -----------------------------------------------------------------------------

.add_obs_row <- function(x, att, style) {
  # Extract standard and weighted observation counts from attributes list
  observations <- unlist(lapply(att, function(i) {
    if (is.null(i$n_obs)) {
      NA
    } else {
      i$n_obs
    }
  }))
  weighted_observations <- unlist(lapply(att, function(i) {
    if (is.null(i$weighted_nobs)) {
      NA
    } else {
      i$weighted_nobs
    }
  }))

  # check if model had weights, and if due to missing values n of weighted
  # observations differs from "raw" observations. If so, alert and use weighted.
  if (!all(is.na(weighted_observations)) && !all(is.na(observations))) {
    if (!isTRUE(all.equal(as.vector(weighted_observations), as.vector(observations)))) {
      insight::format_alert(
        "Number of weighted observations differs from number of unweighted observations."
      )
    }
    observations <- weighted_observations
  }

  if (!all(is.na(observations))) {
    # add empty row, as separator
    x[nrow(x) + 1, ] <- NA
    x[nrow(x) + 1, ] <- NA # Second empty row, for number of observations

    # Calculate spacing to evenly distribute observation counts across columns
    steps <- (ncol(x) - 1) / length(observations)
    x[nrow(x), 1] <- "Observations"
    insert_at <- seq(2, ncol(x), by = steps)

    for (i in seq_along(insert_at)) {
      x[nrow(x), insert_at[i]] <- observations[i]
    }
  }
  x
}


# other helper ------------------------

# -----------------------------------------------------------------------------
# Formats a basic, single-component parameter table ---------------------------
# -----------------------------------------------------------------------------

.format_columns_single_component <- function(
  x,
  pretty_names,
  digits = 2,
  ci_digits = digits,
  p_digits = 3,
  ci_width = "auto",
  ci_brackets = TRUE,
  format = NULL,
  coef_name = NULL,
  zap_small = FALSE,
  include_reference = FALSE,
  style = NULL,
  ...
) {
  # default brackets are parenthesis for HTML / MD
  if (
    (is.null(ci_brackets) || isTRUE(ci_brackets)) &&
      (identical(format, "html") || identical(format, "markdown"))
  ) {
    brackets <- c("(", ")")
  } else if (is.null(ci_brackets) || isTRUE(ci_brackets)) {
    brackets <- c("[", "]")
  } else {
    brackets <- ci_brackets
  }

  # Standardize the coefficient column name for random effects
  if (
    !is.null(x$Effects) &&
      all(x$Effects == "random") &&
      any(colnames(x) %in% .all_coefficient_types)
  ) {
    colnames(x)[colnames(x) %in% .all_coefficient_types] <- "Coefficient"
  }

  # Standardize the coefficient column name for mixed count and zi pars
  if (
    !is.null(x$Component) &&
      sum(c("conditional", "zero_inflated", "dispersion") %in% x$Component) >= 2 &&
      any(colnames(x) %in% .all_coefficient_types)
  ) {
    colnames(x)[colnames(x) %in% .all_coefficient_types] <- "Coefficient"
  }

  # random pars with level? combine into parameter column
  if (all(c("Parameter", "Level") %in% colnames(x))) {
    x$Parameter <- paste0(x$Parameter, " ", brackets[1], x$Level, brackets[2])
    x$Level <- NULL
  }

  # add the coefficient for the base-(reference)-level of factors?
  if (include_reference) {
    x <- .add_reference_level(x)
  }

  # Pass everything down to insight's formatter
  insight::format_table(
    x,
    pretty_names = pretty_names,
    digits = digits,
    ci_width = ci_width,
    ci_brackets = ci_brackets,
    ci_digits = ci_digits,
    p_digits = p_digits,
    zap_small = zap_small,
    select = style,
    ...
  )
}


# -----------------------------------------------------------------------------
# Modifies parameter names for random effects (e.g., changes "SD (var)" to "SD
# (var: group)")
# -----------------------------------------------------------------------------

.format_ranef_parameters <- function(x) {
  if (!is.null(x$Group) && !is.null(x$Effects)) {
    ran_pars <- which(x$Effects == "random")
    stddevs <- startsWith(x$Parameter[ran_pars], "SD (")
    x$Parameter[ran_pars[stddevs]] <- paste0(
      gsub("(.*)\\)", "\\1", x$Parameter[ran_pars[stddevs]]),
      ": ",
      x$Group[ran_pars[stddevs]],
      ")"
    )
    corrs <- startsWith(x$Parameter[ran_pars], "Cor (")
    x$Parameter[ran_pars[corrs]] <- paste0(
      gsub("(.*)\\)", "\\1", x$Parameter[ran_pars[corrs]]),
      ": ",
      x$Group[ran_pars[corrs]],
      ")"
    )
    x$Parameter[x$Parameter == "SD (Observations: Residual)"] <- "SD (Residual)"
    x$Group <- NULL
  }
  x
}


# -----------------------------------------------------------------------------
# Retrieves reference levels for factors used in the model and injects an empty
# row for them
# -----------------------------------------------------------------------------

.add_reference_level <- function(params, model = NULL) {
  if (is.null(model)) {
    # check if we have a model object, if not provided by user
    model <- .get_object(params)
  }
  # no model object provided? Try to get data from model call
  if (is.null(model)) {
    # get data from model call
    model_data <- .safe(eval(attributes(params)$model_call$data))
  } else {
    # get data from model object
    model_data <- insight::get_data(model, verbose = FALSE)
  }

  # check if we have model data, else return parameter table
  if (is.null(model_data)) {
    return(params)
  }

  # find factors and factor levels and check if we have any factors in the data
  factors <- .find_factor_levels(
    model_data,
    model,
    model_call = attributes(params)$model_call
  )
  if (!length(factors)) {
    # in case of "on-the-fly" factors, e.g.:
    # m <- lm(mpg ~ cut(wt, c(0, 2.5, 3, 5)), data = mtcars)
    # we need to receive the data from the model frame, in order to find factors
    model_data <- insight::get_data(model, source = "mf", verbose = FALSE)
    if (!is.null(model_data)) {
      factors <- .find_factor_levels(
        model_data,
        model,
        model_call = attributes(params)$model_call
      )
    }
    # if we still didn't find anything, quit...
    if (!length(factors)) {
      return(params)
    }
  }
  # next, check contrasts of factors. including the reference level makes
  # only sense if there are contrasts that are all zeros, which means that
  # the reference level is not included in the model matrix
  remove_contrasts <- .remove_reference_contrasts(model)

  # keep only factors with valid contrasts
  if (!is.null(remove_contrasts) && length(remove_contrasts)) {
    factors <- factors[setdiff(names(factors), remove_contrasts)]
  }

  # for zeroinfl/hurdle models (e.g., pscl package), parameter names have
  # "count_" and "zero_" prefixes (e.g., "count_femWomen", "zero_femWomen").
  # We need to create prefixed versions of the factor levels so that they
  # can be matched against the parameter names in pretty_names. For these
  # models all fixed-effect parameters carry a prefix, so we replace the
  # unprefixed factors entirely — unprefixed names would never match and
  # only produce spurious no-op lookups.
  if (!is.null(model) && inherits(model, c("zeroinfl", "hurdle"))) {
    factors_prefixed <- list()
    for (fn in names(factors)) {
      for (prefix in c("count_", "zero_")) {
        factors_prefixed[[paste0(prefix, fn)]] <- paste0(prefix, factors[[fn]])
      }
    }
    factors <- factors_prefixed
  }

  # we need some more information about prettified labels etc.
  pretty_names <- attributes(params)$pretty_names
  coef_name <- attributes(params)$coefficient_name
  if (is.null(coef_name)) {
    coef_name <- "Coefficient"
  }
  zi_coef_name <- attributes(params)$zi_coefficient_name
  if (is.null(zi_coef_name)) {
    zi_coef_name <- "Coefficient"
  }

  # copy object, so we save original data
  out <- params

  # sanity check - is pretty_names NULL? If so, use Parameters as pretty_names
  if (is.null(pretty_names)) {
    pretty_names <- stats::setNames(params$Parameter, params$Parameter)
  }

  # if we use "include_reference" and set "pretty_names = FALSE", pretty_names
  # is no named vector. So we need to make sure we have a named vector
  if (is.null(names(pretty_names))) {
    pretty_names <- stats::setNames(pretty_names, params$Parameter)
  }

  # if we use "keep" or "drop", we have less parameters in our data frame,
  # so we need to make sure we only have those pretty_names, which names match
  # the parameters in the data frame
  pretty_names <- pretty_names[names(pretty_names) %in% params$Parameter]

  # iterate all factors in the data and check if any factor was used in the model
  for (fn in names(factors)) {
    f <- factors[[fn]]
    # "f" contains all combinations of factor name and levels from the data,
    # which we can match with the names of the pretty_names vector
    found <- which(names(pretty_names) %in% f)
    # if we have a match, we add the reference level to the pretty_names vector
    if (length(found)) {
      # the reference level is *not* in the pretty names yet
      reference_level <- f[!f %in% names(pretty_names)]

      # for on-the-fly conversion of factors, the names of the factors can
      # can also contain "factor()" or "as.factor()" - we need to remove these
      if (any(grepl("(as\\.factor|factor|as\\.character)", fn))) {
        fn_clean <- gsub("(as\\.factor|factor|as\\.character)\\((.*)\\)", "\\2", fn)
      } else {
        fn_clean <- fn
      }
      # strip zeroinfl/hurdle component prefixes ("count_", "zero_") for display
      fn_clean <- gsub("^(count_|zero_)", "", fn_clean)
      # create a pretty level for the reference category
      # fmt: skip
      pretty_level <- paste0(fn_clean, " [", sub(fn, "", reference_level, fixed = TRUE), "]")
      pretty_level <- gsub("_", " ", pretty_level, fixed = TRUE)

      # special handling for "cut()" bounds translations
      pattern_cut_right <- "(.*)\\((.*),(.*)\\]\\]$"
      pattern_cut_left <- "(.*)\\[(.*),(.*)\\)\\]$"
      if (all(grepl(pattern_cut_right, pretty_level))) {
        lower_bounds <- gsub(pattern_cut_right, "\\2", pretty_level)
        upper_bounds <- gsub(pattern_cut_right, "\\3", pretty_level)
        pretty_level <- gsub(
          pattern_cut_right,
          paste0("\\1>", as.numeric(lower_bounds), "-", upper_bounds, "]"),
          pretty_level
        )
      } else if (all(grepl(pattern_cut_left, pretty_level))) {
        lower_bounds <- gsub(pattern_cut_left, "\\2", pretty_level)
        upper_bounds <- gsub(pattern_cut_left, "\\3", pretty_level)
        pretty_level <- gsub(
          pattern_cut_left,
          paste0("\\1", as.numeric(lower_bounds), "-<", upper_bounds, "]"),
          pretty_level
        )
      }

      # insert new pretty level at the correct position in "pretty_names"
      pretty_names <- .insert_element_at(
        pretty_names,
        stats::setNames(pretty_level, reference_level),
        min(found)
      )

      # now we need to update the data as well (i.e. the parameters table)
      row_data <- data.frame(
        Parameter = reference_level,
        Coefficient = as.numeric(attributes(params)$exponentiate),
        stringsAsFactors = FALSE
      )

      # coefficient name can also be "Odds Ratio" etc., so make sure we
      # have the correct column name in the data row we want to insert
      if (coef_name %in% colnames(out)) {
        colnames(row_data)[2] <- coef_name
      } else if (zi_coef_name %in% colnames(out)) {
        colnames(row_data)[2] <- zi_coef_name
      }
      out <- .insert_row_at(out, row_data, min(found))
      # for zeroinfl/hurdle models, .insert_row_at sets Component from data[1],
      # which is "conditional". Fix so the inserted reference row inherits the
      # Component from the adjacent non-reference row (e.g., "zero_inflated").
      if ("Component" %in% colnames(out) && nrow(out) > min(found)) {
        out$Component[min(found)] <- out$Component[min(found) + 1]
      }
    }
  }

  if (length(pretty_names)) {
    # update pretty_names attribute
    attr(out, "pretty_names") <- pretty_names
    # update pretty_labels attribute - for mixed models, we need to add the random
    # effects stuff from pretty_labels to pretty_names first, else, matching will fail
    pretty_labels <- attributes(out)$pretty_labels
    # fmt: skip
    if (!is.null(pretty_labels)) {
      re_labels <- startsWith(names(pretty_labels), "SD (") | startsWith(names(pretty_labels), "Cor (")
      if (any(re_labels)) {
        pretty_names <- c(pretty_names, pretty_labels[re_labels])
      }
      pretty_names[stats::na.omit(match(names(pretty_labels), names(pretty_names)))] <- pretty_labels
      if (length(re_labels) == length(pretty_names)) {
        pretty_names <- pretty_names[!re_labels]
      }
    }
    attr(out, "pretty_labels") <- pretty_names
  }

  out
}


# -----------------------------------------------------------------------------
# Standardizes specific parameter names from Bayesian models (brms and rstanarm)
# -----------------------------------------------------------------------------

.format_stan_parameters <- function(out, dist_params = NULL) {
  has_component <- !is.null(out$Component)

  # brms random intercepts or random slope variances
  ran_sd <- startsWith(out$Parameter, "sd_") & out$Effects == "random"
  # fmt: skip
  if (any(ran_sd)) {
    out$Parameter[ran_sd] <- gsub("^sd_(.*?)__(.*)", "SD \\(\\2\\)", out$Parameter[ran_sd])
    if (has_component && !is.null(dist_params)) {
      for (dp in dist_params) {
        ran_dpars_sd <- ran_sd & out$Component == dp
        if (any(ran_dpars_sd)) {
          out$Parameter[ran_dpars_sd] <- gsub(paste0(dp, "_"), "", out$Parameter[ran_dpars_sd], fixed = TRUE)
        }
      }
    }
  }

  # brms random slope-intercepts correlation
  ran_cor <- startsWith(out$Parameter, "cor_") & out$Effects == "random"
  # fmt: skip
  if (any(ran_cor)) {
    out$Parameter[ran_cor] <- gsub("^cor_(.*?)__(.*)__(.*)", "Cor \\(\\2~\\3\\)", out$Parameter[ran_cor])
    if (has_component && !is.null(dist_params)) {
      for (dp in dist_params) {
        ran_dpars_cor <- ran_cor & out$Component == dp
        if (any(ran_dpars_cor)) {
          out$Parameter[ran_dpars_cor] <- gsub(paste0(dp, "_"), "", out$Parameter[ran_dpars_cor], fixed = TRUE)
        }
      }
    }
  }

  # stanreg random effects variances
  ran_sd_cor <- startsWith(out$Parameter, "Sigma[")
  # fmt: skip
  if (any(ran_sd_cor)) {
    out$Parameter[ran_sd_cor] <- gsub("(Intercept)", "Intercept", out$Parameter[ran_sd_cor], fixed = TRUE)
    parm1 <- gsub("^Sigma\\[(.*):(.*),(.*)\\]", "\\2", out$Parameter[ran_sd_cor])
    parm2 <- gsub("^Sigma\\[(.*):(.*),(.*)\\]", "\\3", out$Parameter[ran_sd_cor])

    # for random intercept or slopes, parm1 and parm2 are identical
    ran_sd <- parm1 == parm2
    ran_cor <- parm1 != parm2
    if (any(ran_sd)) {
      out$Parameter[which(ran_sd_cor)[ran_sd]] <- paste0("Sigma (", parm1[ran_sd], ")")
    }
    if (any(ran_cor)) {
      out$Parameter[which(ran_sd_cor)[ran_cor]] <- paste0("Sigma (", parm1[ran_cor], "~", parm2[ran_cor], ")")
    }
  }

  out
}


# -----------------------------------------------------------------------------
# helper to format the header / subheader of different model components -------
# -----------------------------------------------------------------------------

.format_model_component_header <- function(
  x,
  type,
  split_column,
  is_zero_inflated,
  is_ordinal_model,
  is_multivariate = FALSE,
  ran_pars,
  formatted_table = NULL
) {
  # prepare component names
  .conditional_fixed_text <- if (is_zero_inflated) {
    "Fixed Effects (Count Model)"
  } else {
    "Fixed Effects"
  }
  .conditional_random_text <- if (ran_pars) {
    "Random Effects Variances"
  } else if (is_zero_inflated) {
    "Random Effects (Count Model)"
  } else {
    "Random Effects"
  }

  # remove trailing dots
  if (endsWith(type, ".")) {
    type <- gsub("\\.$", "", type)
  }
  component_name <- NULL

  # Do we have any distributional parameters?
  # this is only relevant for models from brms
  if (identical(attributes(x)$model_class, "brmsfit")) {
    # check if we can access the model
    model <- .get_object(x)
    # if yes, extract distributional parameters
    if (!is.null(model)) {
      dpars <- insight::find_auxiliary(model, verbose = FALSE)
      # if model has any distributional parameters, check if it's fixed or random
      # and create component header
      if (!is.null(dpars)) {
        type_parts <- unlist(strsplit(type, ".", fixed = TRUE))
        if (type_parts[1] %in% dpars) {
          if (identical(type_parts[2], "random")) {
            component_name <- paste(type_parts[1], "Random Effects")
          } else if (identical(type_parts[2], "fixed") || length(type_parts) < 2) {
            component_name <- paste(type_parts[1], "Parameters")
          }
        }
      }
    }
  }

  # If not brms-specific, resolve via long mapping
  if (is.null(component_name)) {
    component_name <- .component_header(
      type,
      .conditional_fixed_text,
      .conditional_random_text
    )
  }

  # Handle exception overrides for complex names
  component_name <- .re_component_header(component_name, ran_pars)
  component_name <- .zi_component_header(component_name)

  if (startsWith(component_name, "random.")) {
    component_name <- paste0("Random Effects: ", gsub("^random\\.", "", component_name))
  }

  # clean some special parameter names
  component_name <- gsub("zi", "Zero-Inflation", component_name, fixed = TRUE)
  component_name <- gsub("zoi", "Zero-One-Inflation", component_name, fixed = TRUE)
  component_name <- gsub("coi", "Conditional-One-Inflation", component_name, fixed = TRUE)

  # if we show ZI component only, make sure this appears in header
  if (
    !grepl("(Zero-Inflation Component)", component_name, fixed = TRUE) &&
      !is.null(formatted_table$Component) &&
      all(formatted_table$Component == "zero_inflated")
  ) {
    component_name <- paste0(component_name, " (Zero-Inflation Component)")
  }

  # Tweaking of sub headers
  if ("DirichletRegModel" %in% attributes(x)$model_class) {
    if (startsWith(component_name, "conditional.") || split_column == "Response") {
      s1 <- "Response level:"
      s2 <- gsub("^conditional\\.(.*)", "\\1", component_name)
    } else {
      s1 <- component_name
      s2 <- ""
    }
  } else if (
    length(split_column) > 1 && "Response" %in% split_column && is_multivariate
  ) {
    # This here only applies to brms multivariate response models
    component_name <- gsub("^conditional\\.(.*)", "Response level: \\1", component_name)
    component_name <- gsub(
      "^sigma\\.(.*)",
      "Auxiliary parameters, response level: \\1",
      component_name
    )
    component_name <- gsub("(.*)fixed\\.(.*)", "\\1\\2", component_name)
    component_name <- gsub("(.*)random\\.(.*)", "Random effects, \\1\\2", component_name)
    s1 <- component_name
    s2 <- ""
  } else if (
    length(split_column) > 1 ||
      split_column %in% c("Subgroup", "Type", "Group") ||
      grepl(tolower(split_column), tolower(component_name), fixed = TRUE) ||
      component_name %in%
        c("Within-Effects", "Between-Effects", "(Cross-Level) Interactions")
  ) {
    s1 <- component_name
    s2 <- ""
  } else if (split_column == "Response" && is_ordinal_model) {
    s1 <- "Response level:"
    s2 <- component_name
  } else {
    s1 <- component_name
    if (tolower(split_column) == "component") {
      s2 <- ""
    } else {
      s2 <- split_column
    }
  }

  list(name = component_name, subheader1 = s1, subheader2 = s2)
}

# generate component sub-headers ------

.component_header <- function(type, .conditional_fixed_text, .conditional_random_text) {
  switch(
    type,
    mu = ,
    fixed = ,
    fixed. = ,
    conditional = "Fixed Effects",
    random. = ,
    random = "Random Effects",
    conditional.fixed = .conditional_fixed_text,
    conditional.random = .conditional_random_text,
    zero_inflated = "Zero-Inflation",
    zero_inflated.fixed = "Fixed Effects (Zero-Inflation Component)",
    zero_inflated.random = "Random Effects (Zero-Inflation Component)",
    survival = ,
    survival.fixed = "Survival",
    dispersion.fixed = ,
    dispersion = "Dispersion",
    marginal = "Marginal Effects",
    emmeans = "Estimated Marginal Means",
    contrasts = "Contrasts",
    simplex.fixed = ,
    simplex = "Monotonic Effects",
    smooth_sd = "Smooth Terms (SD)",
    smooth_terms = "Smooth Terms",
    sigma.fixed = ,
    sigma = "Sigma",
    thresholds = "Thresholds",
    correlation = "Correlation",
    `SD/Cor` = "SD / Correlation",
    Loading = "Loading",
    location = ,
    location.fixed = "Location Parameters",
    scale = ,
    scale.fixed = "Scale Parameters",
    extra = ,
    extra.fixed = "Extra Parameters",
    nu = "Nu",
    tau = "Tau",
    meta = "Meta-Parameters",
    studies = "Studies",
    within = "Within-Effects",
    between = "Between-Effects",
    interactions = "(Cross-Level) Interactions",
    precision = "Precision",
    infrequent_purchase = "Infrequent Purchase",
    auxiliary = "Auxiliary",
    residual = "Residual",
    intercept = "Intercept",
    regression = "Regression",
    latent = "Latent",
    time_dummies = "Time Dummies",
    type
  )
}

# handle component sub-headers exceptions for random effects ------

.re_component_header <- function(component_name, ran_pars) {
  if (grepl("^conditional\\.(r|R)andom_variances", component_name)) {
    component_name <- insight::trim_ws(gsub(
      "^conditional\\.(r|R)andom_variances(\\.)*",
      "",
      component_name
    ))
    if (nzchar(component_name, keepNA = TRUE)) {
      component_name <- paste0("Random Effects Variances: ", component_name)
    } else {
      component_name <- "Random Effects Variances"
    }
  }
  if (grepl("^conditional\\.(r|R)andom", component_name)) {
    component_name <- insight::trim_ws(gsub(
      "^conditional\\.(r|R)andom(\\.)*",
      "",
      component_name
    ))
    if (nzchar(component_name, keepNA = TRUE)) {
      component_name <- paste0("Random Effects (Count Model): ", component_name)
    } else {
      component_name <- ifelse(
        ran_pars,
        "Random Effects Variances",
        "Random Effects (Count Model)"
      )
    }
  }
  component_name
}

# handle component sub-headers exceptions for zi effects ------

.zi_component_header <- function(component_name) {
  if (grepl("^zero_inflated\\.(r|R)andom", component_name)) {
    component_name <- insight::trim_ws(gsub(
      "^zero_inflated\\.(r|R)andom(\\.)*",
      "",
      component_name
    ))
    if (nzchar(component_name, keepNA = TRUE)) {
      component_name <- paste0(
        "Random Effects (Zero-Inflation Component): ",
        component_name
      )
    } else {
      component_name <- "Random Effects (Zero-Inflation Component)"
    }
  }
  component_name
}


.prepare_x_for_print <- function(x, select, coef_name, s_value) {
  # minor fix for nested Anovas
  if ("Group" %in% colnames(x) && sum(x$Parameter == "Residuals") > 1) {
    colnames(x)[which(colnames(x) == "Group")] <- "Subgroup"
  }

  # filter data frame for specifically requested columns
  if (!is.null(select)) {
    if (all(select == "minimal")) {
      select <- c(
        "Parameter",
        "Coefficient",
        "Std_Coefficient",
        "CI",
        "CI_low",
        "CI_high",
        "p"
      )
    } else if (all(select == "short")) {
      select <- c("Parameter", "Coefficient", "Std_Coefficient", "SE", "p")
    } else if (is.numeric(select)) {
      select <- colnames(x)[select]
    }

    # Ensure mandatory grouping/identification columns are never dropped
    # (including columns marked as identifiers via the "idvars" attribute)
    select <- union(
      select,
      c("Parameter", "Component", "Effects", "Response", "Subgroup", attributes(x)$idvars)
    )
    # for emmGrid objects, we save specific parameter names as attribute
    parameter_names <- attributes(x)$parameter_names
    if (!is.null(parameter_names)) {
      select <- c(parameter_names, select)
    }
    to_remove <- setdiff(colnames(x), select)
    x[to_remove] <- NULL
  }

  # remove columns that have only NA or Inf (e.g. CI bands that couldn't be calculated)
  to_remove <- vapply(
    colnames(x),
    function(col) {
      all(is.na(x[[col]]) | is.infinite(x[[col]])) &&
        !grepl("CI_", col, fixed = TRUE) &&
        !col %in% attributes(x)$idvars
    },
    TRUE
  )
  if (any(to_remove)) {
    x[to_remove] <- NULL
  }

  # For Bayesian models, we need to prettify parameter names here...
  mc <- attributes(x)$model_class
  cp <- attributes(x)$cleaned_parameters
  if (!is.null(mc) && !is.null(cp) && any(mc %in% c("stanreg", "stanmvreg", "brmsfit"))) {
    match_params <- stats::na.omit(match(names(cp), x$Parameter))
    if (any(match_params)) {
      x$Parameter[match_params] <- cp[x$Parameter[match_params]]
    }
    attr(x, "pretty_names") <- FALSE
    attr(x, "cleaned_parameters") <- NULL
  }

  # for bayesian meta, remove ROPE_CI
  if (isTRUE(attributes(x)$is_bayes_meta)) {
    x$CI <- NULL
    x$ROPE_CI <- NULL
    x$ROPE_low <- NULL
    x$ROPE_high <- NULL
  }

  if (!is.null(coef_name)) {
    colnames(x)[which(colnames(x) == "Coefficient")] <- coef_name
    colnames(x)[which(colnames(x) == "Std_Coefficient")] <- paste0("Std_", coef_name)
  }

  # cpmpute s- instead of p-value?
  # see 10.1186/s12874-020-01105-9
  if (isTRUE(s_value) && "p" %in% colnames(x)) {
    colnames(x)[colnames(x) == "p"] <- "s"
    x[["s"]] <- log2(1 / x[["s"]])
  }

  x
}


.prepare_splitby_for_print <- function(x) {
  if (!is.null(attributes(x)$model_class) && any(attributes(x)$model_class == "mvord")) {
    x$Response <- NULL
  }

  # Accumulate grouping names where there is actual variation (> 1 unique value)
  split_by <- ""
  if ("Component" %in% names(x) && insight::n_unique(x$Component) > 1) {
    split_by <- c(split_by, "Component")
  }
  if ("Effects" %in% names(x) && insight::n_unique(x$Effects) > 1) {
    split_by <- c(split_by, "Effects")
  }
  if ("Response" %in% names(x) && insight::n_unique(x$Response) > 1) {
    split_by <- c(split_by, "Response")
  }
  if ("Group" %in% names(x) && insight::n_unique(x$Group) > 1) {
    split_by <- c(split_by, "Group")
  }
  if ("Subgroup" %in% names(x) && insight::n_unique(x$Subgroup) > 1) {
    split_by <- c(split_by, "Subgroup")
  }
  split_by <- split_by[nzchar(split_by, keepNA = TRUE)]
  split_by
}


# -----------------------------------------------------------------------------
# this function is actually similar to "insight::print_parameters()", but more
# sophisticated, to ensure nicely outputs even for complicated or complex models,
# or edge cases...
# -----------------------------------------------------------------------------

.format_columns_multiple_components <- function(
  x,
  pretty_names,
  split_column = "Component",
  digits = 2,
  ci_digits = digits,
  p_digits = 3,
  coef_column = NULL,
  format = NULL,
  ci_width = "auto",
  ci_brackets = TRUE,
  zap_small = FALSE,
  include_reference = FALSE,
  style = NULL,
  ...
) {
  final_table <- list()

  ignore_group <- isTRUE(attributes(x)$ignore_group)
  ran_pars <- isTRUE(attributes(x)$ran_pars)
  is_fixest_multi <- identical(attributes(x)$model_class, "fixest_multi")

  # name of "Parameter" column - usually the first column
  parameter_column <- "Parameter"

  # default brackets are parenthesis for HTML / MD
  if (
    (is.null(ci_brackets) || isTRUE(ci_brackets)) &&
      (identical(format, "html") || identical(format, "markdown"))
  ) {
    ci_brackets <- c("(", ")")
  } else if (is.null(ci_brackets) || isTRUE(ci_brackets)) {
    ci_brackets <- c("[", "]")
  }

  # Extract model flags
  is_ordinal_model <- isTRUE(attributes(x)$ordinal_model)
  is_multivariate <- isTRUE(attributes(x)$multivariate_response)

  # zero-inflation stuff
  is_zero_inflated <- (!is.null(x$Component) & "zero_inflated" %in% x$Component)
  zi_coef_name <- attributes(x)$zi_coefficient_name

  # other special model-components, like emm_list
  coef_name2 <- attributes(x)$coefficient_name2

  # make sure we have correct order of levels from split-factor
  if (
    !is.null(attributes(x)$model_class) && all(attributes(x)$model_class == "mediate")
  ) {
    x$Component <- factor(
      x$Component,
      levels = c("control", "treated", "average", "Total Effect")
    )
    x$Parameter <- insight::trim_ws(gsub("(.*)\\((.*)\\)$", "\\1", x$Parameter))
  } else {
    x[split_column] <- lapply(x[split_column], function(i) {
      if (!is.factor(i)) {
        i <- factor(i, levels = unique(i))
      }
      i
    })
  }

  # fix column output for lavaan/SEM outputs
  if (
    inherits(attributes(x)[["model"]], c("lavaan", "blavaan")) && "Label" %in% colnames(x)
  ) {
    x$From <- ifelse(
      !nzchar(as.character(x$Label), keepNA = TRUE) | x$Label == x$To,
      x$From,
      paste0(x$From, " (", x$Label, ")")
    )
    x$Label <- NULL
  }

  if (
    inherits(attributes(x)[["model"]], c("lavaan", "blavaan")) &&
      !"Parameter" %in% colnames(x)
  ) {
    parameter_column <- colnames(x)[1]
  }

  if (
    inherits(attributes(x)[["model"]], c("lavaan", "blavaan")) &&
      "Defined" %in% x$Component
  ) {
    x$From[x$Component == "Defined"] <- ""
    x$Operator[x$Component == "Defined"] <- ""
    x$To <- ifelse(x$Component == "Defined", paste0("(", x$To, ")"), x$To)
  }

  # set up split-factor
  if (length(split_column) > 1) {
    split_by <- lapply(split_column, function(i) x[[i]])
  } else {
    split_by <- list(x[[split_column]])
  }
  names(split_by) <- split_column

  # make sure we have correct sorting here...
  tables <- split(x, f = split_by)

  # validation check - only preserve tables with any data in data frames
  tables <- tables[vapply(tables, nrow, numeric(1)) > 0]

  # fix table names for random effects, when we only have random
  # effects. in such cases, the wrong header (fixed effects) is chosen
  # to prevent this, we "fake" the name of the splitted components by
  # prefixing them with "random." - the Effects column may already have
  # been removed when it carried a single unique value, so group-level
  # estimates are additionally detected from the saved "effects" argument
  if (
    ((!is.null(x$Effects) && all(x$Effects == "random")) ||
      identical(attributes(x)$effects, "grouplevel")) &&
      !all(startsWith(names(tables), "random."))
  ) {
    wrong_names <- !startsWith(names(tables), "random.")
    names(tables)[wrong_names] <- paste0("random.", names(tables)[wrong_names])
  }

  # fixest_multi models can have a special structure, with multiple responses
  # and multiple rhs of formulas. We fix headers here
  if (is_fixest_multi && length(split_column) > 1) {
    old_names <- unique(paste0(x$Response, ".", x$Group))
    new_names <- unique(paste0(x$Response, " ~ ", x$Group))
    names(tables) <- new_names[match(names(tables), old_names)]
  }

  # Iterate over all components/tables split from the original object
  for (type in names(tables)) {
    # do we have emmeans emlist? and contrasts?
    model_class <- attributes(tables[[type]])$model_class
    em_list_coef_name <- (!is.null(model_class) &&
      "emm_list" %in% model_class &&
      "contrasts" %in% tables[[type]]$Component)

    # Don't print Component column
    for (i in split_column) {
      tables[[type]][[i]] <- NULL
    }

    # Smooth terms statistics
    if ("t / F" %in% names(tables[[type]])) {
      if (type == "smooth_terms") {
        names(tables[[type]])[names(tables[[type]]) == "t / F"] <- "F"
      }
      if (type == "conditional") {
        names(tables[[type]])[names(tables[[type]]) == "t / F"] <- "t"
      }
    } else if (type == "smooth_terms" && "t" %in% names(tables[[type]])) {
      names(tables[[type]])[names(tables[[type]]) == "t"] <- "F"
    }

    if ("z / Chi2" %in% names(tables[[type]])) {
      if (type == "smooth_terms") {
        names(tables[[type]])[names(tables[[type]]) == "z / Chi2"] <- "Chi2"
      }
      if (type == "conditional") {
        names(tables[[type]])[names(tables[[type]]) == "z / Chi2"] <- "z"
      }
    }

    # Don't print se and ci if all are missing
    if (all(is.na(tables[[type]]$SE))) {
      tables[[type]]$SE <- NULL
    }
    if (all(is.na(tables[[type]]$CI_low)) && all(is.na(tables[[type]]$CI_high))) {
      tables[[type]]$CI_low <- NULL
      tables[[type]]$CI_high <- NULL
    }

    # Don't print if empty col
    tables[[type]][vapply(
      colnames(tables[[type]]),
      function(x) {
        column <- tables[[type]][[x]]
        (!any(nzchar(as.character(column), keepNA = TRUE)) | all(is.na(column))) &&
          !grepl("_CI_(high|low)$", x)
      },
      logical(1)
    )] <- NULL

    attr(tables[[type]], "digits") <- digits
    attr(tables[[type]], "ci_digits") <- ci_digits
    attr(tables[[type]], "p_digits") <- p_digits

    # random pars with level? combine into parameter column
    if (all(c("Parameter", "Level") %in% colnames(tables[[type]]))) {
      tables[[type]]$Parameter <- paste0(
        tables[[type]]$Parameter,
        " ",
        ci_brackets[1],
        tables[[type]]$Level,
        ci_brackets[2]
      )
      tables[[type]]$Level <- NULL
    }

    # rename columns for emmeans contrast part
    # fmt: skip
    if (em_list_coef_name && !is.null(coef_column)) {
      colnames(tables[[type]])[which(colnames(tables[[type]]) == coef_column)] <- coef_name2
    }

    # rename columns for zero-inflation part
    # fmt: skip
    if (startsWith(type, "zero") && !is.null(zi_coef_name) && !is.null(coef_column)) {
      colnames(tables[[type]])[which(colnames(tables[[type]]) == coef_column)] <- zi_coef_name
      colnames(tables[[type]])[which(colnames(tables[[type]]) == paste0("Std_", coef_column))] <- paste0("Std_", zi_coef_name)
    }

    # rename columns for correlation, location or scale part
    # fmt: skip
    if (type %in% c("correlation", "scale", "location") && !is.null(coef_column)) {
      colnames(tables[[type]])[which(colnames(tables[[type]]) == coef_column)] <- "Estimate"
    }

    # rename columns for dispersion part
    # fmt: skip
    if (startsWith(type, "dispersion") && !is.null(coef_column)) {
      colnames(tables[[type]])[which(colnames(tables[[type]]) == coef_column)] <- "Coefficient"
    }

    # rename columns for random part
    # fmt: skip
    if (
      grepl("random", type, fixed = TRUE) &&
        any(colnames(tables[[type]]) %in% .all_coefficient_types)
    ) {
      colnames(tables[[type]])[colnames(tables[[type]]) %in% .all_coefficient_types] <- "Coefficient"
    }

    if (grepl("random", type, fixed = TRUE) && isTRUE(ran_pars)) {
      tables[[type]]$CI <- NULL
    }

    # add the coefficient for the base-(reference)-level of factors?
    if (include_reference) {
      tables[[type]] <- .add_reference_level(tables[[type]])
    }

    # Format numeric properties utilizing insight
    formatted_table <- insight::format_table(
      tables[[type]],
      digits = digits,
      ci_digits = ci_digits,
      p_digits = p_digits,
      pretty_names = pretty_names,
      ci_width = ci_width,
      ci_brackets = ci_brackets,
      zap_small = zap_small,
      select = style,
      ...
    )

    # Establish titles and contexts for each subtable
    component_header <- .format_model_component_header(
      x,
      type,
      split_column,
      is_zero_inflated,
      is_ordinal_model,
      is_multivariate,
      ran_pars,
      formatted_table
    )

    # exceptions for random effects
    if (insight::has_single_value(formatted_table$Group, remove_na = TRUE)) {
      component_header$subheader1 <- paste0(
        component_header$subheader1,
        " (",
        formatted_table$Group,
        ")"
      )
      formatted_table$Group <- NULL
    }

    # remove non-necessary columns
    if (insight::has_single_value(formatted_table$Component, remove_na = TRUE)) {
      formatted_table$Component <- NULL
    }

    # no column with CI-level in output
    if (
      !is.null(formatted_table$CI) &&
        insight::has_single_value(formatted_table$CI, remove_na = TRUE)
    ) {
      formatted_table$CI <- NULL
    }

    # Setup the visual caption depending on format target
    table_caption <- NULL
    if (is.null(format) || format == "text") {
      # Print
      if (component_header$name != "rewb-contextual") {
        table_caption <- c(
          sprintf(
            "# %s %s",
            component_header$subheader1,
            tolower(component_header$subheader2)
          ),
          "blue"
        )
      }
    } else if (format %in% c("markdown", "html")) {
      # Print
      if (component_header$name != "rewb-contextual") {
        table_caption <- sprintf(
          "%s %s",
          component_header$subheader1,
          tolower(component_header$subheader2)
        )
      }
      # replace brackets by parenthesis
      # fmt: skip
      if (!is.null(parameter_column) && parameter_column %in% colnames(formatted_table)) {
        formatted_table[[parameter_column]] <- gsub("[", ci_brackets[1], formatted_table[[parameter_column]], fixed = TRUE)
        formatted_table[[parameter_column]] <- gsub("]", ci_brackets[2], formatted_table[[parameter_column]], fixed = TRUE)
      }
    }

    if (identical(format, "html")) {
      formatted_table$Component <- table_caption
    } else {
      attr(formatted_table, "table_caption") <- table_caption
    }

    # remove unique columns
    if (insight::has_single_value(formatted_table$Effects, remove_na = TRUE)) {
      formatted_table$Effects <- NULL
    }
    if (insight::has_single_value(formatted_table$Group, remove_na = TRUE)) {
      formatted_table$Group <- NULL
    }

    final_table[[type]] <- formatted_table
  }

  # compact list
  final_table <- insight::compact_list(final_table)

  if (identical(format, "html")) {
    # fix non-equal length of columns
    final_table <- .fix_nonmatching_columns(
      final_table,
      is_lavaan = inherits(attributes(x)[["model"]], c("lavaan", "blavaan"))
    )
    do.call(rbind, final_table)
  } else {
    insight::compact_list(final_table)
  }
}


# -----------------------------------------------------------------------------
# helper to fix unequal number of columns for list of data frames,
# when used for HTML printing. Injects `NA` values where missing.
# -----------------------------------------------------------------------------

.fix_nonmatching_columns <- function(final_table, is_lavaan = FALSE) {
  # fix for lavaan here
  if (is_lavaan) {
    for (i in seq_along(final_table)) {
      if (
        !is.null(final_table[[i]]$Link) &&
          !is.null(final_table[[i]]$To) &&
          all(is.na(final_table[[i]]$Link))
      ) {
        final_table[[i]]$Link <- final_table[[i]]$To
        final_table[[i]]$To <- NA
      }
      colnames(final_table[[i]])[1] <- "Parameter"
      if (!is.null(final_table[[i]]$To) && all(is.na(final_table[[i]]$To))) {
        final_table[[i]]$To <- NULL
      }
    }
  }

  # then check for correct column length
  col_len <- vapply(final_table, function(i) length(colnames(i)), numeric(1))

  # remove non matching columns
  if (!all(col_len == max(col_len))) {
    all_columns <- unique(unlist(lapply(final_table, colnames)))
    for (i in seq_along(final_table)) {
      missing_columns <- setdiff(all_columns, colnames(final_table[[i]]))
      if (length(missing_columns)) {
        a <- attributes(final_table[[i]])
        final_table[[i]][missing_columns] <- NA
        final_table[[i]] <- final_table[[i]][match(
          all_columns,
          colnames(final_table[[i]])
        )]
        attributes(final_table[[i]]) <- utils::modifyList(a, attributes(final_table[[i]]))
      }
    }
  }

  final_table
}
