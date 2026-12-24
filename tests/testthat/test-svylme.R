skip_on_cran()
skip_on_os(c("mac", "solaris"))

skip_if_not_installed("withr")
skip_if_not_installed("survey")
skip_if_not_installed("lme4")
skip_if_not_installed("svylme")

withr::with_environment(
  new.env(),
  test_that("model_parameters svylme", {
    data(api, package = "survey")
    # two-stage cluster sample
    dclus2 <- survey::svydesign(id = ~ dnum + snum, fpc = ~ fpc1 + fpc2, data = apiclus2)
    m <- svylme::svy2lme(
      api00 ~ ell + mobility + api99 + (1 + api99 | dnum),
      design = dclus2,
      method = "nested"
    )
    mp <- model_parameters(m)
    fixed <- mp[mp$Effects == "fixed", ]
    expect_identical(fixed$Parameter, names(coef(m)))
    # the estimates differ between platforms and versions of svylme
    expect_equal(fixed$Coefficient, coef(m), tolerance = 1e-6, ignore_attr = TRUE)
    expect_equal(fixed$SE, sqrt(diag(vcov(m))), tolerance = 1e-6, ignore_attr = TRUE)
    out <- capture.output(print(mp))
    expect_true("# Fixed Effects" %in% out)
    expect_true("# Random Effects" %in% out)
    expect_true(any(startsWith(out, "SD (Residual)")))
  })
)
