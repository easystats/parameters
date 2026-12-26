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


test_that("es_type = 'default' reports the default effect size of htest objects", {
  skip_if_not_installed("effectsize")
  tab <- matrix(c(762, 484, 86, 327, 239, 150, 468, 477, 570), nrow = 3)
  test <- t.test(mtcars$mpg[mtcars$vs == 0], mtcars$mpg[mtcars$vs == 1])

  # existing default output is unchanged
  expect_false("Cohens_d" %in% names(model_parameters(test)))

  out <- model_parameters(test, es_type = "default")
  expect_true("Cohens_d" %in% names(out))
  expect_equal(
    out,
    model_parameters(test, es_type = "cohens_d"),
    ignore_attr = TRUE
  )

  out <- model_parameters(chisq.test(tab), es_type = "default")
  expect_true(all(c("Cramers_v_adjusted", "Cramers_CI_low") %in% names(out)))

  out <- model_parameters(oneway.test(mpg ~ cyl, mtcars), es_type = "default")
  expect_true(all(c("Eta2", "Eta2_CI_low") %in% names(out)))

  out <- model_parameters(chisq.test(c(10, 20, 30)), es_type = "default")
  expect_true(all(c("Fei", "Fei_CI_low", "Fei_CI_high") %in% names(out)))
  expect_false(anyDuplicated(names(out)) > 0)
})

test_that("es_type = 'default' leaves tests without default effect size unchanged", {
  skip_if_not_installed("effectsize")
  m <- cor.test(mtcars$mpg, mtcars$cyl)
  expect_silent(model_parameters(m, es_type = "default"))
  out <- model_parameters(m, es_type = "default")
  expect_equal(out, model_parameters(m), ignore_attr = TRUE)
  m <- binom.test(5, 10)
  expect_silent(model_parameters(m, es_type = "default"))
  out <- model_parameters(m, es_type = "default")
  expect_equal(out, model_parameters(m), ignore_attr = TRUE)
})

test_that("default effect size warns and labels approximations", {
  skip_if_not_installed("effectsize")
  test <- local({
    htest_group_one <- mtcars$mpg[mtcars$vs == 0]
    htest_group_two <- mtcars$mpg[mtcars$vs == 1]
    t.test(htest_group_one, htest_group_two, alternative = "greater")
  })

  expect_warning(
    {
      named <- model_parameters(test, es_type = "cohens_d")
    },
    "approximate effect size"
  )
  expect_warning(
    {
      out <- model_parameters(test, es_type = "default")
    },
    "approximate effect size"
  )
  quiet <- expect_no_warning(model_parameters(test, es_type = "default", verbose = FALSE))
  expect_identical(out[["d"]], named[["d"]])
  expect_identical(out, quiet)
  footer <- attr(out, "footer_text", exact = TRUE)
  expect_match(footer, "One-sided effect-size CIs", fixed = TRUE)
  expect_match(footer, "Effect size is approximate.", fixed = TRUE)
})
