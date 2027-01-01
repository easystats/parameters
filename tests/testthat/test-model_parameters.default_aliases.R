# Classes handled by the default method that have an exported alias (#746).
# Each entry holds the required package and a function that fits the model.
aliased <- list(
  aareg = list("survival", function() survival::aareg(survival::Surv(time, status) ~ age + sex, survival::lung)),
  Arima = list("stats", function() arima(lh, order = c(1, 0, 0))),
  clm = list("ordinal", function() ordinal::clm(factor(gear) ~ wt, data = mtcars)),
  coxph = list("survival", function() survival::coxph(survival::Surv(time, status) ~ age + sex, survival::lung)),
  drc = list("drc", function() drc::drm(weight ~ Time, data = ChickWeight[ChickWeight$Chick == 1, ], fct = drc::LL.3())),
  felm = list("lfe", function() lfe::felm(mpg ~ wt | cyl, mtcars)),
  glmRob = list("robust", function() robust::glmRob(am ~ wt, family = binomial(), data = mtcars)),
  ivreg = list("AER", function() AER::ivreg(mpg ~ wt | hp + disp, data = mtcars)),
  lm = list("stats", function() lm(mpg ~ wt + hp, mtcars)),
  lm.beta = list("lm.beta", function() lm.beta::lm.beta(lm(mpg ~ wt, mtcars))),
  lmRob = list("robust", function() robust::lmRob(mpg ~ wt, data = mtcars)),
  lmrob = list("robustbase", function() robustbase::lmrob(mpg ~ wt, mtcars)),
  nlrq = list("quantreg", function() quantreg::nlrq(mpg ~ a * exp(b * wt), data = mtcars, start = list(a = 40, b = -0.3))),
  nls = list("stats", function() nls(mpg ~ a * exp(b * wt), mtcars, start = list(a = 40, b = -0.3))),
  plm = list("plm", function() {
    env <- new.env()
    utils::data("Grunfeld", package = "plm", envir = env)
    plm::plm(inv ~ value + capital, data = env$Grunfeld, index = c("firm", "year"))
  }),
  rlm = list("MASS", function() MASS::rlm(mpg ~ wt + hp, mtcars)),
  rq = list("quantreg", function() quantreg::rq(mpg ~ wt, data = mtcars)),
  speedglm = list("speedglm", function() speedglm::speedglm(am ~ wt, mtcars, family = binomial())),
  speedlm = list("speedglm", function() speedglm::speedlm(mpg ~ wt + hp, mtcars)),
  summary.lm = list("stats", function() summary(lm(mpg ~ wt, mtcars))),
  survreg = list("survival", function() survival::survreg(survival::Surv(time, status) ~ age + sex, survival::lung)),
  tobit = list("AER", function() AER::tobit(mpg ~ wt, data = mtcars))
)

# Classes without a fit in this file. Their methods are registered as well.
other_classes <- c("Sarlm", "crr", "ergm", "garch", "mlogit")

test_that("model_parameters() has exported methods for classes handled by the default method", {
  for (cl in c(names(aliased), other_classes)) {
    method <- utils::getS3method("model_parameters", cl, optional = TRUE)
    expect_false(is.null(method), info = cl)
    expect_identical(method, model_parameters.default, info = cl)
  }
})

for (cl in names(aliased)) {
  local({
    cl <- cl
    test_that(paste0("model_parameters() returns the same output through the exported method for ", cl), {
      skip_if_not_installed(aliased[[cl]][[1]])
      m <- aliased[[cl]][[2]]()
      set.seed(123)
      out <- model_parameters(m)
      set.seed(123)
      ref <- model_parameters.default(m)
      expect_s3_class(out, "parameters_model")
      expect_gt(nrow(out), 0L)
      expect_equal(out, ref, ignore_attr = TRUE)
    })
  })
}
