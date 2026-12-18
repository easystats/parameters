skip_on_cran()


test_that("model_parameters, p-adjust", {
  data(mtcars)
  model <- lm(mpg ~ wt * cyl + am + log(hp), data = mtcars)
  mp <- model_parameters(model)
  expect_equal(mp$p, c(0, 0.00304, 0.02765, 0.65851, 0.01068, 0.02312), tolerance = 1e-3)
  mp <- model_parameters(model, p_adjust = "BH")
  expect_equal(mp$p, c(0, 0.00912, 0.03318, 0.65851, 0.02137, 0.03318), tolerance = 1e-3)
  mp <- model_parameters(model, p_adjust = "bonferroni")
  expect_equal(mp$p, c(0, 0.01824, 0.16588, 1, 0.06411, 0.13869), tolerance = 1e-3)
  mp <- model_parameters(model, p_adjust = "scheffe")
  expect_equal(mp$p, c(0, 0.1425, 0.50499, 0.99981, 0.30911, 0.46396), tolerance = 1e-3)
  mp <- model_parameters(model, p_adjust = "tukey")
  expect_equal(mp$p, c(0, 0.00304, 0.02765, 0.65851, 0.01068, 0.02312), tolerance = 1e-3)
  mp <- model_parameters(model, p_adjust = "sidak")
  expect_equal(mp$p, c(0, 0.0181, 0.15483, 0.99841, 0.06242, 0.13092), tolerance = 1e-3)
})


test_that("model_parameters, p-adjust after keep/drop", {
  model <- lm(mpg ~ wt + cyl + gear + hp, data = mtcars)
  mp <- model_parameters(model, p_adjust = "bonferroni")
  expect_equal(
    mp[["p"]],
    p.adjust(coef(summary(model))[, 4], "bonferroni"),
    tolerance = 1e-4,
    ignore_attr = TRUE
  )

  expect_message(
    {
      mp <- model_parameters(
        model,
        include_info = TRUE,
        keep = c("wt", "hp"),
        p_adjust = "bonferroni"
      )
    },
    "more than 1 element"
  )
  expect_equal(
    mp[["p"]],
    p.adjust(coef(summary(model))[c(2, 5), 4], "bonferroni"),
    tolerance = 1e-4,
    ignore_attr = TRUE
  )

  expect_message(
    {
      mp <- model_parameters(
        model,
        include_info = TRUE,
        keep = c("cyl", "gear"),
        p_adjust = "bonferroni"
      )
    },
    "more than 1 element"
  )
  expect_equal(
    mp[["p"]],
    p.adjust(coef(summary(model))[3:4, 4], "bonferroni"),
    tolerance = 1e-4,
    ignore_attr = TRUE
  )
})


test_that("model_parameters, emmeans, p-adjust", {
  data(iris)
  skip_if_not_installed("emmeans")
  m <- pairs(emmeans::emmeans(aov(Sepal.Width ~ Species, data = iris), ~Species))
  mp <- model_parameters(m)
  expect_equal(mp$p, as.data.frame(m)$p.value, tolerance = 1e-4)

  m <- pairs(
    emmeans::emmeans(aov(Sepal.Width ~ Species, data = iris), ~Species),
    adjust = "scheffe"
  )
  mp <- model_parameters(m, p_adjust = "scheffe")
  expect_equal(mp$p, as.data.frame(m)$p.value, tolerance = 1e-4)

  m <- pairs(
    emmeans::emmeans(aov(Sepal.Width ~ Species, data = iris), ~Species),
    adjust = "tukey"
  )
  mp <- model_parameters(m, p_adjust = "tukey")
  expect_equal(mp$p, as.data.frame(m)$p.value, tolerance = 1e-4)

  data(warpbreaks)
  warp.lm <- lm(breaks ~ wool * tension, data = warpbreaks)

  myc <- pairs(emmeans::emmeans(warp.lm, ~ wool + tension))
  mp <- model_parameters(myc, p_adjust = "tukey")
  expect_equal(mp$p, as.data.frame(myc)$p.value, tolerance = 1e-4)

  skip_if(getRversion() < "4.5.0")
  data(penguins)
  m <- lm(bill_len ~ sex * species + island, data = penguins)
  emm <- pairs(emmeans::emmeans(m, ~ sex + species))
  mp <- model_parameters(emm, p_adjust = "tukey")
  expect_equal(mp$p, as.data.frame(emm)$p.value, tolerance = 1e-4)
})

test_that("model_parameters, emmeans, tukey p-adjust with by variables", {
  skip_if_not_installed("emmeans")
  data(warpbreaks)
  warp.lm <- lm(breaks ~ wool * tension, data = warpbreaks)

  pw1 <- pairs(emmeans::emmeans(warp.lm, ~ tension | wool))
  mp1 <- model_parameters(pw1)
  expect_equal(mp1$p, as.data.frame(pw1)$p.value, tolerance = 1e-6)

  pw2 <- pairs(emmeans::emmeans(warp.lm, ~ wool | tension))
  expect_no_warning({
    mp2 <- model_parameters(pw2)
  })
  expect_equal(mp2$p, as.data.frame(pw2)$p.value, tolerance = 1e-6)

  # Multiple by variables
  m_mt <- lm(mpg ~ factor(cyl) * factor(vs) * factor(am), data = mtcars)
  pw3 <- pairs(emmeans::emmeans(m_mt, ~ cyl | vs + am))
  mp3 <- model_parameters(pw3)
  expect_equal(mp3$p, as.data.frame(pw3)$p.value, tolerance = 1e-6)
})


test_that("model_parameters, p-adjust, method names in any letter case", {
  model <- lm(mpg ~ wt + cyl + gear + hp, data = mtcars)
  p_raw <- coef(summary(model))[, 4]
  mp <- model_parameters(model, p_adjust = "bh")
  expect_equal(mp$p, stats::p.adjust(p_raw, "BH"), tolerance = 1e-10, ignore_attr = TRUE)

  mp <- model_parameters(model, p_adjust = "NONE")
  expect_equal(mp$p, p_raw, tolerance = 1e-10, ignore_attr = TRUE)
  expect_false(any(grepl(
    "p-value adjustment method",
    capture.output(print(mp)),
    fixed = TRUE
  )))
})


test_that("model_parameters, emmeans, p-adjust mvt", {
  skip_if_not_installed("emmeans")
  skip_if_not_installed("mvtnorm")

  m <- lm(mpg ~ factor(cyl) + hp, data = mtcars)
  pw <- pairs(emmeans::emmeans(m, ~cyl))
  set.seed(123)
  mp <- model_parameters(pw, p_adjust = "mvt")
  set.seed(123)
  p_mvt <- summary(pw, adjust = "mvt", infer = c(FALSE, TRUE))$p.value
  expect_equal(mp$p, p_mvt, tolerance = 1e-10)
  mp_none <- model_parameters(pw, p_adjust = "none")
  # "mvt" CIs are simulated, so they match emmeans only approximately
  ci_mvt <- summary(pw, adjust = "mvt", infer = c(TRUE, FALSE))
  expect_equal(mp$CI_low, ci_mvt$lower.CL, tolerance = 0.02)
  expect_true(all(mp$CI_low < mp_none$CI_low))
  expect_true(all(mp$CI_high > mp_none$CI_high))
  out <- capture.output(print(mp))
  expect_true(any(grepl("p-value adjustment method: Multivariate t", out, fixed = TRUE)))

  # each "by" group is a separate family
  w <- lm(breaks ~ wool * tension, data = warpbreaks)
  pw_by <- pairs(emmeans::emmeans(w, ~ tension | wool))
  set.seed(123)
  mp <- model_parameters(pw_by, p_adjust = "mvt")
  set.seed(123)
  p_mvt <- summary(pw_by, adjust = "mvt", infer = c(FALSE, TRUE))$p.value
  expect_equal(mp$p, p_mvt, tolerance = 1e-10)
})


test_that("model_parameters, emmeans, CIs are adjusted like p-values", {
  skip_if_not_installed("emmeans")

  m <- lm(mpg ~ factor(cyl), data = mtcars)
  em <- emmeans::emmeans(m, pairwise ~ cyl)
  for (method in c("bonferroni", "tukey", "sidak", "scheffe", "holm")) {
    mp <- model_parameters(em$contrasts, p_adjust = method)
    s <- summary(em$contrasts, infer = TRUE, adjust = method)
    expect_equal(mp$CI_low, s$lower.CL, tolerance = 1e-8, info = method)
    expect_equal(mp$CI_high, s$upper.CL, tolerance = 1e-8, info = method)
    expect_equal(mp$p, s$p.value, tolerance = 1e-8, info = method)
  }

  # adjustment stored in the object
  mp <- model_parameters(em$contrasts)
  s <- summary(em$contrasts, infer = TRUE)
  expect_equal(mp$CI_low, s$lower.CL, tolerance = 1e-8)
  expect_equal(mp$CI_high, s$upper.CL, tolerance = 1e-8)

  # no adjustment
  mp <- model_parameters(em$contrasts, p_adjust = "none")
  s <- summary(em$contrasts, infer = TRUE, adjust = "none")
  expect_equal(mp$CI_low, s$lower.CL, tolerance = 1e-8)

  # emm_list
  mp <- model_parameters(em, p_adjust = "bonferroni")
  s <- summary(em$contrasts, infer = TRUE, adjust = "bonferroni")
  expect_equal(mp$CI_low[mp$Component == "contrasts"], s$lower.CL, tolerance = 1e-8)
})


test_that("model_parameters, emmeans, p-adjust mvt stored in the object", {
  skip_if_not_installed("emmeans")
  skip_if_not_installed("mvtnorm")

  m <- lm(mpg ~ factor(cyl) + hp, data = mtcars)
  pw <- pairs(emmeans::emmeans(m, ~cyl), adjust = "mvt")
  set.seed(123)
  mp <- model_parameters(pw)
  set.seed(123)
  p_mvt <- summary(pw, adjust = "mvt", infer = c(FALSE, TRUE))$p.value
  expect_equal(mp$p, p_mvt, tolerance = 1e-10)
})


test_that("model_parameters, p-adjust, unsupported methods", {
  model <- lm(mpg ~ wt + cyl + gear + hp, data = mtcars)
  mp_none <- model_parameters(model)

  expect_message(
    {
      mp <- model_parameters(model, p_adjust = "mvt")
    },
    "only available for objects from package `emmeans`",
    fixed = TRUE
  )
  expect_equal(mp$p, mp_none$p, tolerance = 1e-10)
  expect_false(any(grepl(
    "p-value adjustment method",
    capture.output(print(mp)),
    fixed = TRUE
  )))

  expect_message(
    {
      mp <- model_parameters(model, p_adjust = "foo")
    },
    "`p_adjust` must be one of",
    fixed = TRUE
  )
  expect_false(any(grepl(
    "p-value adjustment method",
    capture.output(print(mp)),
    fixed = TRUE
  )))
})


test_that("model_parameters, simultaenous confidence intervals", {
  skip_if_not_installed("mvtnorm")
  m <- lm(mpg ~ wt + hp, data = mtcars)
  set.seed(123)
  out <- model_parameters(m, p_adjust = "sup-t")
  expect_snapshot(print(out, zap_small = TRUE), variant = snapshot_variant())

  skip_if_not_installed("lme4")
  data("qol_cancer")
  qol_cancer <- cbind(
    qol_cancer,
    demean(qol_cancer, select = c("phq4", "QoL"), by = "ID")
  )
  model <- lme4::lmer(
    QoL ~ time + phq4_within + phq4_between + (1 | ID),
    data = qol_cancer
  )
  set.seed(123)
  mp <- model_parameters(model, p_adjust = "sup-t")
  expect_equal(mp$p, c(0, 0.27904, 0, 0, NA, NA), tolerance = 1e-3)
  expect_equal(
    mp$CI_low,
    c(67.70195, -0.48377, -4.66802, -7.51974, 8.42651, 11.50991),
    tolerance = 1e-3
  )

  skip_if_not_installed("glmmTMB")
  data("Salamanders", package = "glmmTMB")
  model <- suppressWarnings(glmmTMB::glmmTMB(
    count ~ spp + mined + (1 | site),
    ziformula = ~ spp + mined,
    family = glmmTMB::nbinom2,
    data = Salamanders
  ))
  set.seed(123)
  mp <- model_parameters(model, p_adjust = "sup-t")
  expect_equal(
    mp$p,
    c(
      0.56769,
      0.57466,
      0.98029,
      0.83123,
      0.22681,
      0.06271,
      0.99876,
      0.00068,
      0.61786,
      0.95269,
      0.81296,
      0.60973,
      0.97504,
      0.80566,
      0.81871,
      0.00024,
      NA,
      NA
    ),
    tolerance = 1e-3
  )
  expect_equal(
    mp$CI_low,
    c(
      -1.6935,
      -2.6841,
      -0.45839,
      -1.30244,
      -0.14911,
      -0.01933,
      -0.76516,
      0.4494,
      -0.77256,
      -2.41501,
      -3.08449,
      -0.87083,
      -2.50859,
      -2.91223,
      -8.38616,
      -4.18299,
      0.92944,
      0.16671
    ),
    tolerance = 1e-3
  )
})

test_that("emmeans CIs with `by` groups use the family of the p-values", {
  skip_if_not_installed("emmeans")
  m <- lm(mpg ~ factor(cyl) * factor(am), data = mtcars)
  contr <- emmeans::emmeans(m, pairwise ~ cyl | am)$contrasts
  # methods of `stats::p.adjust()` treat all rows as one family
  out <- model_parameters(contr, p_adjust = "bonferroni")
  ref <- as.data.frame(summary(contr, infer = TRUE, adjust = "bonferroni", by = NULL))
  expect_equal(out$p, ref$p.value, tolerance = 1e-6, ignore_attr = TRUE)
  expect_equal(out$CI_low, ref$lower.CL, tolerance = 1e-6, ignore_attr = TRUE)
  expect_equal(out$CI_high, ref$upper.CL, tolerance = 1e-6, ignore_attr = TRUE)
  # Tukey adjusts within each `by` group
  out <- model_parameters(contr, p_adjust = "tukey")
  ref <- as.data.frame(summary(contr, infer = TRUE, adjust = "tukey"))
  expect_equal(out$p, ref$p.value, tolerance = 1e-6, ignore_attr = TRUE)
  expect_equal(out$CI_low, ref$lower.CL, tolerance = 1e-6, ignore_attr = TRUE)
  expect_equal(out$CI_high, ref$upper.CL, tolerance = 1e-6, ignore_attr = TRUE)
})
