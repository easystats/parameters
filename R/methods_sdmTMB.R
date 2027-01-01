# classes: .sdmTMB


#' @export
model_parameters.sdmTMB <- function(
  model,
  ci = 0.95,
  ci_method = NULL,
  bootstrap = FALSE,
  iterations = 1000,
  component = "all",
  standardize = NULL,
  exponentiate = FALSE,
  p_adjust = NULL,
  vcov = NULL,
  vcov_args = NULL,
  include_info = getOption("parameters_info", FALSE),
  keep = NULL,
  drop = NULL,
  verbose = TRUE,
  ...
) {
  # delta models have the components "conditional" and "delta", which must be
  # part of the merge columns
  out <- .model_parameters_generic(
    model = model,
    ci = ci,
    ci_method = ci_method,
    bootstrap = bootstrap,
    iterations = iterations,
    merge_by = c("Parameter", "Component"),
    standardize = standardize,
    exponentiate = exponentiate,
    component = component,
    p_adjust = p_adjust,
    include_info = include_info,
    keep_parameters = keep,
    drop_parameters = drop,
    vcov = vcov,
    vcov_args = vcov_args,
    verbose = verbose,
    ...
  )

  attr(out, "object_name") <- insight::safe_deparse_symbol(substitute(model))
  out
}


# The default method calls `summary()`, which prints the model. The covariance
# matrix of `insight::get_varcov()` has the order of the parameters in
# `insight::get_parameters()`. `vcov` is not an argument, so that a robust
# covariance matrix is reported as unsupported.
#' @export
standard_error.sdmTMB <- function(model, component = "all", verbose = TRUE, ...) {
  params <- insight::get_parameters(model, component = component, verbose = FALSE)
  vc <- insight::get_varcov(model, component = component, verbose = FALSE)

  .data_frame(
    Parameter = params$Parameter,
    SE = unname(sqrt(diag(vc))),
    Component = params$Component
  )
}
