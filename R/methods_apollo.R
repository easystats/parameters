#' @export
standard_error.apollo <- function(model, vcov = NULL, verbose = TRUE, ...) {
  # summary.apollo() prints to the console and returns NULL, so the standard
  # errors come from the covariance matrix
  vc <- insight::get_varcov(model, vcov = vcov, verbose = verbose)
  .data_frame(
    Parameter = colnames(vc),
    SE = unname(sqrt(diag(vc)))
  )
}
