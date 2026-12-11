#' Automated selection of model parameters
#'
#' This function performs an automated selection of the 'best' parameters,
#' updating and returning the "best" model.
#'
#' @param model A statistical model (of class `lm`, `glm`, `merMod` or
#'   `stanreg`).
#' @param ... Arguments passed to or from other methods.
#'
#' @section Classical lm and glm:
#' For frequentist GLMs, `select_parameters()` performs an AIC-based stepwise
#' selection.
#'
#' @section Mixed models:
#' For mixed-effects models of class `merMod`, stepwise selection is based on
#' [`cAIC4::stepcAIC()`]. This step function only searches the "best" model
#' based on the random-effects structure, i.e. `select_parameters()` adds or
#' excludes random-effects until the cAIC can't be improved further.
#'
#' @section Bayesian models:
#' For models of class `stanreg` (**rstanarm**), `select_parameters()` uses
#' a projection predictive variable selection with the **projpred** package
#' ([`projpred::varsel()`] or, with `cross_validation = TRUE`,
#' [`projpred::cv_varsel()`]). The size of the submodel is chosen by
#' [`projpred::suggest_size()`]. By default, the model is refitted with the
#' selected predictor terms. With `refit = FALSE`, the function returns the
#' projection ([`projpred::project()`]), which contains the projected posterior
#' draws of the submodel. In contrast to a refit, the projected draws keep the
#' uncertainty of the reference model.
#'
#' @examplesIf requireNamespace("lme4")
#' model <- lm(mpg ~ ., data = mtcars)
#' select_parameters(model)
#'
#' model <- lm(mpg ~ cyl * disp * hp * wt, data = mtcars)
#' select_parameters(model)
#' \donttest{
#' # lme4 -------------------------------------------
#' model <- lme4::lmer(
#'   Sepal.Width ~ Sepal.Length * Petal.Width * Petal.Length + (1 | Species),
#'   data = iris
#' )
#' select_parameters(model)
#' }
#'
#' @return The model refitted with optimal number of parameters.
#' @export
select_parameters <- function(model, ...) {
  UseMethod("select_parameters")
}


#' @rdname select_parameters
#' @param k The multiple of the number of degrees of freedom used for the penalty.
#' Only `k = 2` gives the genuine AIC: `k = log(n)` is sometimes referred to as
#' BIC or SBC.
#' @inheritParams stats::step
#' @export
select_parameters.lm <- function(model,
                                 direction = "both",
                                 steps = 1000,
                                 k = 2,
                                 ...) {
  junk <- utils::capture.output({
    best <- stats::step(
      model,
      trace = 0,
      direction = direction,
      steps = steps,
      k = k,
      ...
    )
  })

  best
}


#' @rdname select_parameters
#' @export
select_parameters.merMod <- function(model,
                                     direction = "backward",
                                     steps = 1000,
                                     ...) {
  insight::check_if_installed("cAIC4")

  # Find slope and group candidates
  # data <- insight::get_data(model)
  # factors <- names(data[sapply(data, is.factor)])
  # if(length(factors) == 0){
  #   factors <- NULL
  # }
  # nums <- names(data[sapply(data, is.numeric)])
  # if(length(nums) == 0){
  #   nums <- NULL
  # }

  factors <- unique(c(
    insight::find_random(model, split_nested = FALSE, flatten = TRUE),
    insight::find_random(model, split_nested = TRUE, flatten = TRUE)
  ))
  factors <- gsub(":", "/", factors, fixed = TRUE)


  best <- suppressMessages(
    suppressWarnings(
      cAIC4::stepcAIC(
        model,
        # slopeCandidates = nums,
        groupCandidates = factors,
        direction = direction,
        steps = steps,
        allowUseAcross = TRUE
      )$finalModel
    )
  )


  # Using MuMIn's dredge(): works nicely BUT throws unnecessary warnings and
  # requires to set global options for na.action even tho no NaNs.
  # The code is here: https://github.com/cran/MuMIn/blob/master/R/dredge.R Maybe it could be reimplemented?
  # insight::check_if_installed("MuMIn")
  # model <- lmer(
  #  Sepal.Width ~ Sepal.Length * Petal.Width * Petal.Length + (1 | Species),
  #  data = iris,
  #  na.action = na.fail
  # )
  # summary(MuMIn::get.models(MuMIn::dredge(model), 1)[[1]])

  best
}


#' @rdname select_parameters
#' @param method The search method of the projection predictive selection. Can
#'   be `NULL` (the default of **projpred**), `"forward"` or `"L1"`. See
#'   [`projpred::varsel()`].
#' @param cross_validation Logical, if `TRUE`, the selection is cross-validated
#'   with [`projpred::cv_varsel()`].
#' @param refit Logical. If `TRUE`, the model is refitted with the selected
#'   predictor terms. If `FALSE`, the projection from [`projpred::project()`]
#'   is returned.
#' @export
select_parameters.stanreg <- function(model,
                                      method = NULL,
                                      cross_validation = FALSE,
                                      refit = TRUE,
                                      ...) {
  insight::check_if_installed("projpred")

  if (cross_validation) {
    selection <- projpred::cv_varsel(model, method = method, ...)
  } else {
    selection <- projpred::varsel(model, method = method, ...)
  }

  # submodel of the suggested size and its projected posterior draws
  projection <- projpred::project(selection, nterms = projpred::suggest_size(selection))
  if (!refit) {
    return(projection)
  }

  # refit the model with the selected predictor terms
  selected_terms <- projpred::predictor_terms(projection)
  if (!length(selected_terms)) {
    selected_terms <- "1"
  }
  new_formula <- stats::as.formula(paste(
    insight::find_response(model, combine = TRUE),
    "~",
    paste(selected_terms, collapse = " + ")
  ))
  suppressWarnings(stats::update(model, formula = new_formula, refresh = 0))
}
