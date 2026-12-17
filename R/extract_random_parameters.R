.extract_random_parameters <- function(model, ...) {
  UseMethod(".extract_random_parameters")
}


.extract_random_parameters.merMod <- function(model,
                                              ci = 0.95,
                                              effects = "random",
                                              ...) {
  insight::check_if_installed("lme4")

  out <- as.data.frame(lme4::ranef(model, condVar = TRUE), stringsAsFactors = FALSE)
  colnames(out) <- c("Group", "Parameter", "Level", "Coefficient", "SE")

  # coerce to character
  out$Parameter <- as.character(out$Parameter)
  out$Level <- as.character(out$Level)
  out$Group <- as.character(out$Group)
  out$Effects <- "random"

  if (length(ci) == 1) {
    fac <- stats::qnorm((1 + ci) / 2)
    out$CI_low <- out$Coefficient - fac * out$SE
    out$CI_high <- out$Coefficient + fac * out$SE
    ci_cols <- c("CI_low", "CI_high")
  } else {
    ci_cols <- NULL
    for (i in ci) {
      fac <- stats::qnorm((1 + i) / 2)
      ci_low <- paste0("CI_low_", i)
      ci_high <- paste0("CI_high_", i)
      out[[ci_low]] <- out$Coefficient - fac * out$SE
      out[[ci_high]] <- out$Coefficient + fac * out$SE
      ci_cols <- c(ci_cols, ci_low, ci_high)
    }
  }

  stat_column <- gsub("-statistic", "", insight::find_statistic(model), fixed = TRUE)

  # to match rbind
  out[[stat_column]] <- NA
  out$df_error <- NA
  out$p <- NA

  out <- out[c("Parameter", "Level", "Coefficient", "SE", ci_cols, stat_column, "df_error", "p", "Effects", "Group")]

  if (effects == "random") {
    out[c(stat_column, "df_error", "p")] <- NULL
  }

  out
}


.extract_random_parameters.glmmTMB <- function(model,
                                               ci = 0.95,
                                               effects = "random",
                                               component = "conditional",
                                               ...) {
  insight::check_if_installed("lme4")
  out <- as.data.frame(lme4::ranef(model, condVar = TRUE))
  colnames(out) <- c("Component", "Group", "Parameter", "Level", "Coefficient", "SE")

  # filter component
  out <- switch(component,
    zi = ,
    zero_inflated = out[out$Component == "zi", ],
    cond = ,
    conditional = out[out$Component == "cond", ],
    disp = ,
    dispersion = out[out$Component == "disp", ],
    out
  )

  # coerce to character
  out$Parameter <- as.character(out$Parameter)
  out$Level <- as.character(out$Level)
  out$Group <- as.character(out$Group)
  out$Effects <- "random"

  # rename
  out$Component[out$Component == "zi"] <- "zero_inflated"
  out$Component[out$Component == "cond"] <- "conditional"
  out$Component[out$Component == "disp"] <- "dispersion"

  if (length(ci) == 1) {
    fac <- stats::qnorm((1 + ci) / 2)
    out$CI_low <- out$Coefficient - fac * out$SE
    out$CI_high <- out$Coefficient + fac * out$SE
    ci_cols <- c("CI_low", "CI_high")
  } else {
    ci_cols <- NULL
    for (i in ci) {
      fac <- stats::qnorm((1 + i) / 2)
      ci_low <- paste0("CI_low_", i)
      ci_high <- paste0("CI_high_", i)
      out[[ci_low]] <- out$Coefficient - fac * out$SE
      out[[ci_high]] <- out$Coefficient + fac * out$SE
      ci_cols <- c(ci_cols, ci_low, ci_high)
    }
  }

  stat_column <- gsub("-statistic", "", insight::find_statistic(model), fixed = TRUE)

  # to match rbind
  out[[stat_column]] <- NA
  out$df_error <- NA
  out$p <- NA

  out <- out[c(
    "Parameter", "Level", "Coefficient", "SE", ci_cols, stat_column,
    "df_error", "p", "Component", "Effects", "Group"
  )]

  if (effects == "random") {
    out[c(stat_column, "df_error", "p")] <- NULL
  }
  out
}


.extract_random_parameters.MixMod <- function(model, ...) {
  NULL
}


.extract_random_parameters.coxme <- function(model, ci = NULL, effects = "random", ...) {
  insight::check_if_installed(c("lme4", "coxme"))

  # extract random effects
  re_grp <- insight::find_random(model, split_nested = TRUE, flatten = TRUE)

  do.call(rbind, lapply(re_grp, function(grp) {
    # coerce to data frame
    out <- as.data.frame(lme4::ranef(model)[[grp]], stringsAsFactors = FALSE)
    colnames(out)[1] <- "(Intercept)"

    # reshape, to have a long format
    out$.grp <- unique(insight::get_data(model)[[grp]])
    out <- datawizard::reshape_longer(out, select = -".grp")
    out$grpvar <- grp

    # rename columns
    colnames(out) <- c("Level", "Parameter", "Coefficient", "Group")
    out$SE <- NA

    # re-order columns
    out <- out[c("Group", "Parameter", "Level", "Coefficient", "SE")]
    out$Parameter[out$Parameter == "Intercept"] <- "(Intercept)"

    # sort
    out <- datawizard::data_arrange(out, c("Group", "Parameter", "Level"))

    # coerce to character
    out$Parameter <- as.character(out$Parameter)
    out$Level <- as.character(out$Level)
    out$Group <- as.character(out$Group)
    out$Effects <- "random"

    out$CI_low <- out$CI_high <- NA
    ci_cols <- c("CI_low", "CI_high")

    stat_column <- gsub("-statistic", "", insight::find_statistic(model), fixed = TRUE)

    # to match rbind
    out[[stat_column]] <- NA
    out$df_error <- NA
    out$p <- NA

    out <- out[c("Parameter", "Level", "Coefficient", "SE", ci_cols, stat_column, "df_error", "p", "Effects", "Group")]

    if (effects == "random") {
      out[c(stat_column, "df_error", "p")] <- NULL
    }

    out
  }))
}


.extract_random_parameters.lme <- function(model, ci = 0.95, effects = "random", ...) {
  insight::check_if_installed("nlme")

  # one data frame per grouping factor. nlme returns a single data frame for
  # models with one grouping factor
  re <- nlme::ranef(model)
  if (is.data.frame(re)) {
    re <- stats::setNames(list(re), names(model$groups))
  }

  out <- do.call(rbind, lapply(names(re), function(grp) {
    x <- re[[grp]]
    .data_frame(
      Parameter = rep(colnames(x), each = nrow(x)),
      Level = rep(rownames(x), times = ncol(x)),
      Coefficient = unlist(x, use.names = FALSE),
      Group = grp
    )
  }))

  # nlme does not return conditional variances of the random effects, so
  # standard errors and confidence intervals are not available
  out$SE <- NA_real_
  out$Effects <- "random"
  ci_cols <- if (length(ci) == 1) {
    c("CI_low", "CI_high")
  } else {
    as.vector(rbind(sprintf("CI_low_%s", ci), sprintf("CI_high_%s", ci)))
  }
  out[ci_cols] <- NA_real_

  stat_column <- gsub("-statistic", "", insight::find_statistic(model), fixed = TRUE)

  # to match rbind
  out[[stat_column]] <- NA
  out$df_error <- NA
  out$p <- NA

  out <- out[c("Parameter", "Level", "Coefficient", "SE", ci_cols, stat_column, "df_error", "p", "Effects", "Group")]

  if (effects == "random") {
    out[c(stat_column, "df_error", "p")] <- NULL
  }

  out
}
