#' Automated selection of model parameters
#'
#' This function performs an automated selection of the 'best' parameters,
#' updating and returning the "best" model.
#'
#' @param model A statistical model (of class `lm`, `glm`, `merMod`, `stanreg`,
#' `gamsel`, or `cv.gamsel`).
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
#' @section Generalized additive models (gamsel):
#' For models from [`gamsel::gamsel()`] and [`gamsel::cv.gamsel()`], the
#' selection is part of the fit. **gamsel** fits a regularization path and sets
#' the linear and nonlinear components of predictors to zero. Neither `gamsel`
#' nor `cv.gamsel` models store the data, so `select_parameters()` does not
#' refit a model. It returns a data frame with one row per predictor and the
#' selected `Type` at one point of the path: `"excluded"`, `"linear"` (only the
#' linear component is non-zero) or `"nonlinear"` (the nonlinear component is
#' non-zero). For `cv.gamsel` models, the point is `lambda.1se` or `lambda.min`
#' (argument `lambda`). For `gamsel` models, the point is the argument `index`.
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
#'
#' # gamsel -----------------------------------------
#' if (requireNamespace("gamsel", quietly = TRUE)) {
#'   set.seed(123)
#'   x <- matrix(rnorm(300 * 6), ncol = 6)
#'   y <- 2 * x[, 1] + sin(2 * x[, 2]) + rnorm(300, sd = 0.5)
#'   cv_fit <- gamsel::cv.gamsel(x, y, nfolds = 5)
#'   select_parameters(cv_fit, variable_names = paste0("x", 1:6))
#' }
#' }
#'
#' @return The model refitted with optimal number of parameters. For `gamsel`
#' and `cv.gamsel` models, a data frame of the selected type of each predictor
#' (see section 'Generalized additive models (gamsel)').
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


#' @rdname select_parameters
#' @param index Index of the lambda value on the regularization path of a
#' `gamsel` model. If `NULL`, the last (least penalized) index is used.
#' @param variable_names Optional character vector with the names of the
#' predictors. **gamsel** does not store the column names of the predictor
#' matrix. If `NULL`, the names are `"V1"`, `"V2"`, ...
#' @export
select_parameters.gamsel <- function(model, index = NULL, variable_names = NULL, ...) {
  p <- length(model$degrees)
  if (is.null(index)) {
    index <- length(model$lambdas)
  }
  if (length(index) != 1L || !index %in% seq_along(model$lambdas)) {
    insight::format_error("`index` must be a single number between 1 and the number of lambda values.")
  }
  if (is.null(variable_names)) {
    variable_names <- paste0("V", seq_len(p))
  } else if (length(variable_names) != p) {
    insight::format_error(
      sprintf("`variable_names` must have length %i, the number of predictors of the model.", p)
    )
  }

  linear <- seq_len(p) %in% unlist(gamsel::getActive(model, index = index, type = "linear"))
  nonlinear <- seq_len(p) %in% unlist(gamsel::getActive(model, index = index, type = "nonlinear"))
  out <- data.frame(
    Parameter = variable_names,
    Type = c("excluded", "linear", "nonlinear")[1L + linear + 2L * nonlinear - linear * nonlinear],
    stringsAsFactors = FALSE
  )
  attr(out, "index") <- index
  attr(out, "lambda") <- model$lambdas[index]
  attr(out, "model") <- model
  out
}


#' @rdname select_parameters
#' @param lambda For `cv.gamsel` models, the value of lambda used for the
#' selection. Either `"lambda.1se"` (largest lambda with a cross-validated error
#' within one standard error of the minimum) or `"lambda.min"` (lambda with the
#' minimum cross-validated error).
#' @export
select_parameters.cv.gamsel <- function(model,
                                        lambda = "lambda.1se",
                                        variable_names = NULL,
                                        ...) {
  lambda <- insight::validate_argument(lambda, c("lambda.1se", "lambda.min"))
  out <- select_parameters(
    model$gamsel.fit,
    index = model[[paste0("index.", sub("lambda.", "", lambda, fixed = TRUE))]],
    variable_names = variable_names,
    ...
  )
  attr(out, "model") <- model
  out
}
