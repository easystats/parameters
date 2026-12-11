#' @title Compare a model with models that drop one term or parameter
#' @name compare_nested
#'
#' @description
#' Refits a model repeatedly, each time without one term (or one parameter) of
#' the fixed effects part, and compares each reduced model with the full model.
#' By default, the comparison is a likelihood ratio test (LRT), which gives
#' a p-value for each term or parameter. Custom comparison functions can be
#' supplied via `fn`.
#'
#' @param model A model object that can be updated with a new formula and new
#'   data, and for which [`insight::get_modelmatrix()`], [`insight::get_data()`]
#'   and [`insight::find_formula()`] work (for example `lm`, `glm`, `lmerMod`,
#'   or `glmmTMB` models).
#' @param by Should models be reduced by `"term"` (all columns of the model
#'   matrix that belong to one term, e.g. all dummy variables of a factor, are
#'   dropped together), or by `"parameter"` (one model matrix column at a time)?
#' @param fn `NULL` (default) for a likelihood ratio test, or a function, or a
#'   (named) list of functions. Each function takes two arguments, the full
#'   model and the reduced model (in that order).
#' @param intercept Logical, if `TRUE`, the intercept is also dropped.
#' @param ... Currently not used.
#'
#' @details
#' The likelihood ratio test uses maximum likelihood estimates, so
#' models fitted with REML are compared via their ML log-likelihood
#' ([`insight::get_loglikelihood()`] with `estimator = "ML"`).
#' For linear models, the LRT is an asymptotic chi-squared test and differs
#' slightly from the F-test of [`stats::anova()`].
#'
#' Terms are dropped from the model matrix, regardless of marginality. For a
#' model with an interaction, dropping a main effect removes only the columns
#' of that main effect, and the interaction columns stay in the model. The
#' resulting test is therefore a test of the main effect in the presence of the
#' interaction under the coding of the model matrix, and depends on the coding
#' of predictors (e.g., centering, contrasts). Use centered numeric predictors
#' and sum-to-zero contrasts for a meaningful test.
#'
#' The reduced models are fitted on the data returned by
#' [`insight::get_data()`] and the model matrix. Models that use `weights`,
#' `offset` or other arguments that refer to variables outside of the formula
#' may not be supported.
#'
#' @return If `fn = NULL`, a data frame with one row per term or parameter and
#' the columns `Term` (or `Parameter`), `Chi2`, `df` and `p`. Otherwise, a named
#' list with one element per term or parameter. Each element holds the result of
#' `fn` (or a list of results if `fn` is a list of functions).
#'
#' @seealso [`stats::drop1()`], [`stats::anova()`]
#'
#' @examples
#' data(mtcars)
#' mtcars$cyl <- factor(mtcars$cyl)
#' m <- lm(mpg ~ cyl + wt, data = mtcars)
#' compare_nested(m)
#' compare_nested(m, by = "parameter")
#'
#' # custom comparison: difference in AIC
#' compare_nested(m, fn = function(full, reduced) AIC(reduced) - AIC(full))
#' @export
compare_nested <- function(
  model,
  by = c("term", "parameter"),
  fn = NULL,
  intercept = FALSE,
  ...
) {
  by <- match.arg(by)

  if (is.null(fn)) {
    fn <- list(.compare_nested_lrt)
    default_fn <- TRUE
  } else {
    default_fn <- FALSE
    single_fn <- is.function(fn)
    if (single_fn) {
      fn <- list(fn)
    }
    if (!is.list(fn) || !all(vapply(fn, is.function, logical(1)))) {
      insight::format_error("`fn` must be `NULL`, a function, or a list of functions.")
    }
  }

  mm <- insight::get_modelmatrix(model)
  if (is.null(mm) || is.null(attr(mm, "assign"))) {
    insight::format_error("Could not extract the model matrix with term assignments from `model`.")
  }
  has_intercept <- colnames(mm)[1] == "(Intercept)"
  if (has_intercept) {
    colnames(mm)[1] <- "Intercept"
  }

  mf <- insight::get_data(model, verbose = FALSE)
  # model matrix columns replace variables of the same name
  new_dat <- cbind(mf[setdiff(colnames(mf), colnames(mm))], as.data.frame(mm))

  m_formula <- insight::find_formula(model, verbose = FALSE)
  assign_id <- attr(mm, "assign")

  # random effects part, e.g. "(1 | Subject)", is kept in all reduced models
  random_terms <- NULL
  if (!is.null(m_formula$random)) {
    random <- m_formula$random
    if (!is.list(random)) {
      random <- list(random)
    }
    random_terms <- vapply(
      random,
      function(i) paste0("(", sub("^~", "", insight::safe_deparse(i)), ")"),
      character(1)
    )
  }

  if (by == "term") {
    term_labels <- attr(stats::terms(m_formula$conditional), "term.labels")
    term_names <- if (has_intercept) c("Intercept", term_labels) else term_labels
    groups <- lapply(unique(assign_id), function(i) colnames(mm)[assign_id == i])
    names(groups) <- term_names
    label <- "Term"
  } else {
    groups <- as.list(colnames(mm))
    names(groups) <- colnames(mm)
    label <- "Parameter"
  }
  if (!intercept && has_intercept) {
    groups <- groups[names(groups) != "Intercept"]
  }

  out <- lapply(groups, function(drop_cols) {
    keep_cols <- setdiff(colnames(mm), drop_cols)
    lhs <- insight::safe_deparse(m_formula$conditional[[2]])
    rhs <- if (length(keep_cols)) {
      paste0("`", keep_cols, "`", collapse = " + ")
    } else {
      "1"
    }
    reduced_formula <- stats::as.formula(
      paste(c(paste(lhs, "~ 0 +", rhs), random_terms), collapse = " + "),
      env = environment(m_formula$conditional)
    )
    reduced <- stats::update(
      model,
      formula = reduced_formula,
      data = new_dat
    )
    res <- lapply(fn, function(f) f(model, reduced))
    if (default_fn || length(res) == 1L && single_fn) res[[1]] else res
  })

  if (default_fn) {
    out <- data.frame(
      names(out),
      do.call(rbind, out),
      row.names = NULL,
      stringsAsFactors = FALSE
    )
    colnames(out)[1] <- label
  }
  out
}


.compare_nested_lrt <- function(full, reduced) {
  ll_full <- insight::get_loglikelihood(full, estimator = "ML")
  ll_reduced <- insight::get_loglikelihood(reduced, estimator = "ML")
  df_diff <- attr(ll_full, "df") - attr(ll_reduced, "df")
  chi2 <- 2 * (as.numeric(ll_full) - as.numeric(ll_reduced))
  data.frame(
    Chi2 = chi2,
    df = df_diff,
    p = stats::pchisq(chi2, df_diff, lower.tail = FALSE)
  )
}
