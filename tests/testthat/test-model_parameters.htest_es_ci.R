test_that("one-sided effect-size intervals from hypothesis tests report their bound", {
  skip_if_not_installed("effectsize")
  tab <- matrix(c(762, 484, 86, 327, 239, 150, 468, 477, 570), nrow = 3)
  tests <- list(
    cramers_v = chisq.test(tab),
    eta = oneway.test(mpg ~ cyl, mtcars, var.equal = TRUE),
    epsilon = kruskal.test(iris$Sepal.Length ~ iris$Species),
    kendalls_w = friedman.test(datasets::state.x77)
  )

  note <- "One-sided effect-size CIs: upper bound fixed at [1.00]."
  for (es_type in names(tests)) {
    result <- model_parameters(tests[[es_type]], es_type = es_type)
    expect_identical(attr(result, "footer_text"), note)
    expect_match(
      paste(capture.output(print(result)), collapse = "\n"),
      note,
      fixed = TRUE
    )
    expect_null(attr(result, "text_alternative"))
  }

  mcnemar <- model_parameters(
    mcnemar.test(table(mtcars$am, mtcars$vs)),
    es_type = "cohens_g"
  )
  expect_true("Cohens_CI_low" %in% names(mcnemar))
  expect_null(attr(mcnemar, "footer_text"))
  expect_null(attr(model_parameters(tests$cramers_v), "footer_text"))
})

test_that("effect-size footnotes preserve hypothesis-test alternatives", {
  skip_if_not_installed("effectsize")
  t_test <- t.test(
    mtcars$mpg[mtcars$am == 0],
    mtcars$mpg[mtcars$am == 1],
    alternative = "less"
  )
  wilcoxon <- wilcox.test(
    mtcars$mpg[mtcars$am == 0],
    mtcars$mpg[mtcars$am == 1],
    alternative = "less",
    exact = FALSE
  )
  t_result <- model_parameters(t_test, es_type = "cohens_d")
  wilcoxon_result <- model_parameters(wilcoxon, es_type = "rank_biserial")

  expect_identical(
    attr(t_result, "footer_text"),
    "One-sided effect-size CIs: lower bound fixed at [-Inf]."
  )
  expect_identical(
    attr(wilcoxon_result, "footer_text"),
    "One-sided effect-size CIs: lower bound fixed at [-1.00]."
  )
  expect_identical(
    attr(t_result, "text_alternative"),
    attr(model_parameters(t_test), "text_alternative")
  )
  expect_identical(
    attr(wilcoxon_result, "text_alternative"),
    attr(model_parameters(wilcoxon), "text_alternative")
  )
})

test_that("the CI of each effect size has its own columns", {
  skip_if_not_installed("effectsize")
  tab <- table(mtcars$am, mtcars$vs)
  chi2 <- chisq.test(tab, correct = FALSE)
  goodness <- chisq.test(table(mtcars$cyl))
  welch <- oneway.test(mpg ~ cyl, mtcars, var.equal = TRUE)
  tests <- list(
    list(chi2, "cohens_w", "Cohens_w"),
    list(chi2, "tschuprows_t", "Tschuprows_t"),
    list(chi2, "cohens_h", "Cohens_h"),
    list(chi2, "oddsratio", "Odds_ratio"),
    list(chi2, "riskratio", "Risk_ratio"),
    list(goodness, "fei", "Fei"),
    list(welch, "f", "Cohens_f")
  )

  for (i in tests) {
    result <- model_parameters(i[[1]], es_type = i[[2]])
    es <- effectsize::effectsize(i[[1]], type = i[[2]])
    ci_columns <- paste0(i[[3]], c("_CI_low", "_CI_high"))
    expect_true(all(ci_columns %in% names(result)), info = i[[2]])
    expect_false(any(c("CI_low", "CI_high", "CI_low.1") %in% names(result)), info = i[[2]])
    expect_identical(result[[ci_columns[1]]], es$CI_low, info = i[[2]])
    expect_identical(result[[ci_columns[2]]], es$CI_high, info = i[[2]])
  }
})
