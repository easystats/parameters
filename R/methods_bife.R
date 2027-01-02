#' @export
standard_error.bife <- function(model, ...) {
  cs <- summary(model)
  se <- cs$cm[, 2]
  .data_frame(
    Parameter = .remove_backticks_from_string(rownames(cs$cm)),
    SE = as.vector(se)
  )
}


#' @export
p_value.bife <- function(model, ...) {
  cs <- summary(model)
  p <- cs$cm[, 4]
  .data_frame(
    Parameter = .remove_backticks_from_string(rownames(cs$cm)),
    p = as.vector(p)
  )
}


#' @export
model_parameters.bifeAPEs <- function(model, ci = 0.95, ...) {
  est <- model[["delta"]]
  se <- sqrt(diag(model[["vcov"]]))
  .bifeapes_parameters(est, se, ci)
}


# `summary()` of a `bifeAPEs` object is a matrix with columns estimate,
# standard error, z value and p-value, of class `summary.bifeAPEs`
#' @export
model_parameters.summary.bifeAPEs <- function(model, ci = 0.95, ...) {
  est <- stats::setNames(model[, 1], rownames(model))
  se <- model[, 2]
  .bifeapes_parameters(est, se, ci)
}


.bifeapes_parameters <- function(est, se, ci = 0.95) {
  z <- est / se
  p <- 2 * stats::pnorm(-abs(z))
  nms <- names(est)

  out <- data.frame(nms, est, se, z, p)
  colnames(out) <- c("Parameter", "Coefficient", "Std. error", "z value", "p")
  rownames(out) <- NULL

  # Wald confidence intervals, based on the standard normal distribution
  if (!is.null(ci)) {
    crit <- stats::qnorm((1 + ci[1]) / 2)
    ci_cols <- data.frame(
      CI = ci[1],
      CI_low = as.vector(est - crit * se),
      CI_high = as.vector(est + crit * se)
    )
    out <- cbind(out[1:3], ci_cols, out[4:5])
  }
  out <- as.data.frame(out)

  class(out) <- c("parameters_model", "see_parameters_model", class(out))
  out
}
