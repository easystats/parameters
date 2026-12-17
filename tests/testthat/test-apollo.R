skip_on_cran()
skip_if_not_installed("apollo")
skip_if(
  is.null(utils::getS3method("get_varcov", "apollo", optional = TRUE, envir = asNamespace("insight"))),
  "insight without support for apollo models"
)

withr::local_package("apollo")
withr::defer(rm(
  list = intersect(c("lastFuncGrad", "lastFuncParam"), ls(globalenv())),
  envir = globalenv()
))

d <- apollo_modeChoiceData
d <- d[d$ID <= 150, ]
beta <- c(asc_bus = 0, asc_air = 0, b_time = 0, b_cost = 0)
apollo_probabilities <- function(apollo_beta, apollo_inputs, functionality = "estimate") {
  apollo_attach(apollo_beta, apollo_inputs)
  on.exit(apollo_detach(apollo_beta, apollo_inputs))
  V <- list(
    car = b_time * time_car + b_cost * cost_car,
    bus = asc_bus + b_time * time_bus + b_cost * cost_bus,
    air = asc_air + b_time * time_air + b_cost * cost_air,
    rail = b_time * time_rail + b_cost * cost_rail
  )
  mnl_settings <- list(
    alternatives = c(car = 1, bus = 2, air = 3, rail = 4),
    avail = list(car = av_car, bus = av_bus, air = av_air, rail = av_rail),
    choiceVar = choice,
    utilities = V
  )
  P <- list(model = apollo_mnl(mnl_settings, functionality))
  P <- apollo_panelProd(P, apollo_inputs, functionality)
  P <- apollo_prepareProb(P, apollo_inputs, functionality)
  P
}
invisible(utils::capture.output({
  inputs <- apollo_validateInputs(
    apollo_beta = beta,
    apollo_fixed = character(0),
    database = d,
    apollo_control = list(
      modelName = "MNL_test",
      indivID = "ID",
      outputDirectory = tempdir(),
      nCores = 1,
      noDiagnostics = TRUE
    )
  )
}))
invisible(utils::capture.output({
  m <- apollo_estimate(
    beta,
    character(0),
    apollo_probabilities,
    inputs,
    estimate_settings = list(hessianRoutine = "numDeriv", silent = TRUE, writeIter = FALSE)
  )
}))

test_that("standard_error, apollo", {
  out <- standard_error(m)
  expect_identical(out$Parameter, names(beta))
  expect_equal(out$SE, unname(m$robse[names(beta)]), tolerance = 1e-6)
  out <- standard_error(m, vcov = "classical")
  expect_equal(out$SE, unname(m$se[names(beta)]), tolerance = 1e-6)
})

test_that("model_parameters does not print the apollo summary", {
  printed <- utils::capture.output({
    out <- model_parameters(m)
  })
  expect_false(any(grepl("Apollo model summary", printed, fixed = TRUE)))
  expect_equal(out$SE, unname(m$robse[names(beta)]), tolerance = 1e-6)
})
