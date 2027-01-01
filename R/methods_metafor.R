# package metafor

####### .rma -----------------

#' Parameters from Meta-Analysis
#'
#' Extract and compute indices and measures to describe parameters of meta-analysis models.
#'
#' @param include_studies Logical, if `TRUE` (default), includes parameters for
#' all studies. Else, only parameters for overall-effects are shown.
#' @inheritParams model_parameters.default
#' @inheritParams model_parameters.glimML
#'
#' @examples
#' library(parameters)
#' mydat <<- data.frame(
#'   effectsize = c(-0.393, 0.675, 0.282, -1.398),
#'   stderr = c(0.317, 0.317, 0.13, 0.36)
#' )
#' if (require("metafor", quietly = TRUE)) {
#'   model <- rma(yi = effectsize, sei = stderr, method = "REML", data = mydat)
#'   model_parameters(model)
#' }
#' \donttest{
#' # with subgroups
#' if (require("metafor", quietly = TRUE)) {
#'   data(dat.bcg)
#'   dat <- escalc(
#'     measure = "RR",
#'     ai = tpos,
#'     bi = tneg,
#'     ci = cpos,
#'     di = cneg,
#'     data = dat.bcg
#'   )
#'   dat$alloc <- ifelse(dat$alloc == "random", "random", "other")
#'   d <<- dat
#'   model <- rma(yi, vi, mods = ~alloc, data = d, digits = 3, slab = author)
#'   model_parameters(model)
#' }
#'
#' if (require("metaBMA", quietly = TRUE)) {
#'   data(towels)
#'   m <- suppressWarnings(meta_random(logOR, SE, study, data = towels))
#'   model_parameters(m)
#' }
#' }
#'
#' @details
#' For random-effects and mixed-effects models fitted with [metafor::rma.uni()],
#' the table contains the heterogeneity estimates `tau2` (between-study
#' variance), `tau` (its square root), `I2` (percentage of total variability
#' that is due to heterogeneity) and `H2` (ratio of total to sampling
#' variability) as rows with `Effects = "random"`. For models with moderators,
#' these describe the residual heterogeneity. The point estimates are taken
#' from the model object. Confidence intervals are computed by
#' [metafor::confint.rma.uni()], which uses the Q-profile method for the
#' default `method = "REML"` and the other estimators supported by `metafor`.
#' `I2` is reported in percent, as in `metafor`. The rows are not added for
#' fixed-effects models, for models with a fixed `tau2`, or when `standardize`
#' is used, because the heterogeneity estimates are then not on the scale of the
#' reported coefficients. They are not affected by `exponentiate`, and they are
#' always on the scale of the effect size measure of the model.
#'
#' @return A data frame of indices related to the model's parameters.
#' @export
model_parameters.rma <- function(
  model,
  ci = 0.95,
  bootstrap = FALSE,
  iterations = 1000,
  standardize = NULL,
  exponentiate = FALSE,
  include_studies = TRUE,
  keep = NULL,
  drop = NULL,
  verbose = TRUE,
  ...
) {
  # handle ci-level that was defined in function call...
  ci_level <- parse(text = insight::safe_deparse(model$call))[[1]]$level
  if (!is.null(ci_level) && missing(ci)) {
    ci <- ci_level / 100
  }

  meta_analysis_overall <- .model_parameters_generic(
    model = model,
    ci = ci,
    bootstrap = bootstrap,
    iterations = iterations,
    merge_by = "Parameter",
    standardize = standardize,
    exponentiate = exponentiate,
    keep_parameters = keep,
    drop_parameters = drop,
    verbose = verbose,
    ...
  )

  subgroups <- NULL
  group_variable <- NULL

  # subgroup analyses?
  if (!is.null(model$formula.mods)) {
    group_variable <- deparse(model$formula.mods[[2]])[1]
    model_data <- insight::get_data(model, verbose = FALSE)
    if (group_variable %in% colnames(model_data)) {
      moderator <- model_data[[group_variable]]
      if (is.factor(moderator) || is.character(moderator)) {
        subgroups <- sort(unique(moderator))
      }
    }
  }

  # only use subgroup labels when they match the number of coefficients
  if (length(subgroups) != nrow(meta_analysis_overall)) {
    subgroups <- NULL
  }

  if (nrow(meta_analysis_overall) > 1 && !is.null(subgroups)) {
    meta_analysis_overall$Subgroup <- subgroups
    meta_analysis_overall$Parameter <- "(Intercept)"
  }

  alpha <- (1 + ci) / 2

  rma_parameters <- if (!is.null(model$slab) && !is.numeric(model$slab)) {
    sprintf("%s", model$slab)
  } else {
    sprintf("Study %i", 1:model[["k"]])
  }

  # find missing
  if (!is.null(model$yi.f) && anyNA(model$yi.f)) {
    rma_parameters <- rma_parameters[match(model$yi, model$yi.f)]
  }

  rma_coeffients <- as.vector(model$yi)
  rma_se <- as.vector(sqrt(model$vi))
  rma_ci_low <- rma_coeffients - rma_se * stats::qt(alpha, df = Inf)
  rma_ci_high <- rma_coeffients + rma_se * stats::qt(alpha, df = Inf)
  rma_statistic <- rma_coeffients / rma_se
  rma_ci_p <- 2 * stats::pt(abs(rma_statistic), df = Inf, lower.tail = FALSE)

  meta_analysis_studies <- data.frame(
    Parameter = rma_parameters,
    Coefficient = rma_coeffients,
    SE = rma_se,
    CI = ci,
    CI_low = rma_ci_low,
    CI_high = rma_ci_high,
    z = rma_statistic,
    df_error = NA,
    p = rma_ci_p,
    Weight = 1 / as.vector(model$vi),
    stringsAsFactors = FALSE
  )

  # subgroup analyses?
  if (!is.null(subgroups)) {
    meta_analysis_studies$Subgroup <- insight::get_data(model, verbose = FALSE)[[
      group_variable
    ]]
  }

  if (isFALSE(include_studies)) {
    meta_analysis_studies <- meta_analysis_studies[0L, , drop = FALSE]
  }

  original_attributes <- attributes(meta_analysis_overall)
  out <- merge(meta_analysis_studies, meta_analysis_overall, all = TRUE, sort = FALSE)

  # fix intercept name
  out$Parameter[out$Parameter == "(Intercept)"] <- "Overall"

  # heterogeneity (random effects variance components)?
  heterogeneity <- .metafor_heterogeneity(model, ci, standardize)
  if (!is.null(heterogeneity)) {
    out$Effects <- "fixed"
    out <- .metafor_add_heterogeneity(out, heterogeneity)
  }

  original_attributes$names <- names(out)
  original_attributes$row.names <- seq_len(nrow(out))
  original_attributes$pretty_names <- stats::setNames(out$Parameter, out$Parameter)
  attributes(out) <- original_attributes

  # no df
  out$df_error <- NULL
  attr(out, "object_name") <- insight::safe_deparse_symbol(substitute(model))
  attr(out, "measure") <- model$measure

  if (!"Method" %in% names(out)) {
    out$Method <- "Meta-analysis using 'metafor'"
  }
  # heterogeneity rows have no method, use the method of the other rows
  if (anyNA(out$Method) && !all(is.na(out$Method))) {
    out$Method[is.na(out$Method)] <- out$Method[!is.na(out$Method)][1]
  }

  attr(out, "title") <- unique(out$Method)

  out
}


# heterogeneity estimates (tau2, tau, I2, H2) of random-effects models fitted
# with `rma.uni()`. Estimates come from the model object, confidence intervals
# from `confint()`. Returns `NULL` if not available.
.metafor_heterogeneity <- function(model, ci, standardize = NULL) {
  if (
    !inherits(model, "rma.uni") ||
      length(ci) != 1L ||
      is.na(ci) ||
      !is.null(standardize) ||
      isTRUE(model$method %in% c("FE", "EE", "CE")) ||
      isTRUE(model$tau2.fix) ||
      is.null(model$tau2) ||
      is.null(model$I2) ||
      is.null(model$H2)
  ) {
    return(NULL)
  }

  ci_random <- tryCatch(
    suppressWarnings(stats::confint(model, level = 100 * ci)$random),
    error = function(e) NULL
  )
  if (is.null(ci_random) || nrow(ci_random) != 4L) {
    ci_random <- matrix(
      NA_real_,
      nrow = 4L,
      ncol = 3L,
      dimnames = list(NULL, c("estimate", "ci.lb", "ci.ub"))
    )
  }

  out <- data.frame(
    Parameter = c("tau2", "tau", "I2", "H2"),
    Coefficient = c(model$tau2, sqrt(model$tau2), model$I2, model$H2),
    CI = ci,
    CI_low = as.vector(ci_random[, "ci.lb"]),
    CI_high = as.vector(ci_random[, "ci.ub"]),
    stringsAsFactors = FALSE
  )
  out$Effects <- "random"
  out
}


# append heterogeneity rows to the table of fixed effects, columns that are
# not available for heterogeneity estimates are filled with `NA`
.metafor_add_heterogeneity <- function(out, heterogeneity) {
  heterogeneity$Group <- "Heterogeneity"
  # models with subgroups are printed by subgroup
  if ("Subgroup" %in% names(out)) {
    heterogeneity$Subgroup <- "Heterogeneity"
  }
  out$Group <- ""
  missing_columns <- setdiff(names(out), names(heterogeneity))
  heterogeneity[missing_columns] <- NA
  rbind(out, heterogeneity[names(out)])
}


#' @export
p_value.rma <- function(model, ...) {
  params <- insight::get_parameters(model)
  .data_frame(Parameter = .remove_backticks_from_string(params$Parameter), p = model$pval)
}


#' @export
ci.rma <- function(x, ci = 0.95, ...) {
  params <- insight::get_parameters(x)
  out <- tryCatch(
    {
      tmp <- lapply(ci, function(i) {
        model <- stats::update(x, level = i)
        .data_frame(
          Parameter = params$Parameter,
          CI = i,
          CI_low = as.vector(model$ci.lb),
          CI_high = as.vector(model$ci.ub)
        )
      })
      insight::text_remove_backticks(do.call(rbind, tmp), verbose = FALSE)
    },
    error = function(e) {
      NULL
    }
  )
  if (is.null(out)) {
    se <- standard_error(x)
    out <- lapply(ci, function(i) {
      alpha <- (1 + i) / 2
      fac <- stats::qnorm(alpha)
      .data_frame(
        Parameter = params$Parameter,
        CI = i,
        CI_low = params$Estimate - as.vector(se$SE) * fac,
        CI_high = params$Estimate + as.vector(se$SE) * fac
      )
    })
    out <- insight::text_remove_backticks(do.call(rbind, out), verbose = FALSE)
  }
  out
}


#' @export
standard_error.rma <- function(model, ...) {
  params <- insight::get_parameters(model)
  .data_frame(
    Parameter = .remove_backticks_from_string(params$Parameter),
    SE = model[["se"]]
  )
}


#' @export
format_parameters.rma <- function(model, ...) {
  params <- insight::find_parameters(model, flatten = TRUE)
  names(params) <- params
  params
}
