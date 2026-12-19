.onLoad <- function(libname, pkgname) {
  if (requireNamespace("emmeans", quietly = TRUE)) {
    emmeans::.emm_register(c("bootstrap_model", "bootstrap_parameters"), pkgname)
  }

  # register the "easystats" tinyplot theme, now or whenever tinyplot is loaded
  if (isNamespaceLoaded("tinyplot")) {
    .safe(.register_tinytheme())
  } else {
    setHook(
      packageEvent("tinyplot", "onLoad"),
      function(...) .safe(.register_tinytheme())
    )
  }

  # session warnings
  options("parameters_warning_exponentiate" = TRUE)
}

.onUnload <- function(libpath) {
  options("parameters_warning_exponentiate" = NULL)
}
