skip_if_not_installed("performance")
skip_if_not_installed("domir")
skip_if_not_installed("datawizard")

DA_test_model <- lm(mpg ~ vs + cyl + carb, data = mtcars)

DA_performance <- dominance_analysis(DA_test_model)

DA_domir <- domir::domin(
  mpg ~ vs + cyl + carb,
  lm,
  list(performance::r2, "R2"),
  data = mtcars
)

test_that("dominance_analysis$general_dominance", {
  gnrl_domir <- c(NA, DA_domir$General_Dominance)
  names(gnrl_domir) <- NULL

  gnrl_da <- DA_performance$General$General_Dominance

  expect_equal(gnrl_domir, gnrl_da, tolerance = 1e-4)
})

test_that("dominance_analysis$conditional_dominance", {
  cdl_domir <- DA_domir$Conditional_Dominance
  dimnames(cdl_domir) <- c(NULL, NULL)

  cdl_da <- as.matrix(DA_performance$Conditional[, -1])
  dimnames(cdl_da) <- c(NULL, NULL)

  expect_equal(cdl_domir, cdl_da, tolerance = 1e-4)
})

test_that("dominance_analysis$complete_dominance", {
  cpt_domir <- DA_domir$Complete_Dominance
  dimnames(cpt_domir) <- list(NULL, NULL)

  cpt_da <- t(DA_performance$Complete[, -1])
  dimnames(cpt_da) <- list(NULL, NULL)

  expect_equal(cpt_domir, cpt_da, tolerance = 1e-4)
})

DA_performance2 <- dominance_analysis(
  DA_test_model,
  all = ~vs,
  sets = c(~carb),
  complete = FALSE,
  conditional = FALSE
)

DA_domir2 <- domir::domin(
  mpg ~ cyl,
  lm,
  list(performance::r2, "R2"),
  all = "vs",
  sets = list("carb"),
  data = mtcars,
  complete = FALSE,
  conditional = FALSE
)

test_that("dominance_analysis$general_dominance with sets/all", {
  domir_all_sub_r2 <- DA_domir2$Fit_Statistic_All_Subsets
  names(domir_all_sub_r2) <- NULL

  expect_equal(
    domir_all_sub_r2,
    with(DA_performance2$General, General_Dominance[Subset == "all"]),
    tolerance = 1e-4
  )

  gnrl_domir2 <- DA_domir2$General_Dominance
  names(gnrl_domir2) <- NULL

  gnrl_da2 <- aggregate(
    DA_performance2$General$General_Dominance,
    list(DA_performance2$General$Subset),
    mean
  )
  gnrl_da2 <- gnrl_da2[which(gnrl_da2$Group.1 %in% c("cyl", "set1")), ]
  gnrl_da2 <- gnrl_da2$x
  names(gnrl_da2) <- NULL

  expect_equal(gnrl_domir2, gnrl_da2, tolerance = 1e-4)
})

test_that("dominance_analysis decomposes the R2 chosen by r2_type", {
  DA_adjusted <- dominance_analysis(DA_test_model, r2_type = "R2_adjusted")

  # general dominance statistics are the Shapley values of the adjusted R2
  predictors <- c("vs", "cyl", "carb")
  adj_r2 <- function(x) {
    if (!length(x)) {
      return(0)
    }
    summary(lm(reformulate(x, "mpg"), data = mtcars))$adj.r.squared
  }
  n_pred <- length(predictors)
  shapley <- vapply(
    predictors,
    function(p) {
      others <- setdiff(predictors, p)
      subsets <- c(
        list(character(0)),
        unlist(
          lapply(seq_along(others), function(k) {
            utils::combn(others, k, simplify = FALSE)
          }),
          recursive = FALSE
        )
      )
      sum(vapply(
        subsets,
        function(s) {
          k <- length(s)
          factorial(k) *
            factorial(n_pred - k - 1) /
            factorial(n_pred) *
            (adj_r2(c(s, p)) - adj_r2(s))
        },
        numeric(1)
      ))
    },
    numeric(1)
  )

  general <- DA_adjusted$General
  expect_equal(
    general$General_Dominance[match(predictors, general$Parameter)],
    unname(shapley),
    tolerance = 1e-6
  )
  expect_equal(
    attr(DA_adjusted, "model_R2"),
    summary(DA_test_model)$adj.r.squared,
    tolerance = 1e-6
  )
  expect_equal(sum(shapley), summary(DA_test_model)$adj.r.squared, tolerance = 1e-6)
  expect_output(print(DA_adjusted), "Model R2 Value (R2_adjusted)", fixed = TRUE)

  # the default is unchanged
  expect_equal(
    DA_performance$General$General_Dominance,
    dominance_analysis(DA_test_model, r2_type = "R2")$General$General_Dominance,
    tolerance = 1e-6
  )
  expect_error(
    dominance_analysis(DA_test_model, r2_type = "R2_Tjur"),
    "R2_adjusted",
    fixed = TRUE
  )
})

test_that("dominance_analysis defaults to the first R2 value when values have no names", {
  r2_lm <- getS3method("r2", "lm", envir = asNamespace("performance"))
  testthat::local_mocked_bindings(
    r2.lm = function(model, ...) unname(r2_lm(model, ...)),
    .package = "performance"
  )

  expect_identical(dominance_analysis(DA_test_model), DA_performance)
})
