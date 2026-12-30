#' Format the name of the p-value adjustment methods
#'
#' Format the name of the p-value adjustment methods.
#'
#' @param method Name of the method.
#'
#' @examples
#' library(parameters)
#'
#' format_p_adjust("holm")
#' format_p_adjust("bonferroni")
#' @return A string with the full surname(s) of the author(s), including year of publication, for the adjustment-method.
#' @export
format_p_adjust <- function(method) {
  method <- tolower(method)

  switch(
    method,
    holm = "Holm (1979)",
    hochberg = "Hochberg (1988)",
    hommel = "Hommel (1988)",
    bonferroni = "Bonferroni",
    fdr = "Benjamini & Hochberg (1995)",
    bh = "Benjamini & Hochberg (1995)",
    by = "Benjamini & Yekutieli (2001)",
    tukey = "Tukey",
    scheffe = "Scheffe",
    sidak = "Sidak",
    `sup-t` = "Simultaneous confidence bands",
    mvt = "Multivariate t",
    method
  )
}


# p-value adjustment -----

.p_adjust_methods <- function() {
  c(stats::p.adjust.methods, "tukey", "scheffe", "sidak", "sup-t", "mvt")
}


# "mvt" is computed by emmeans, so it only works for emmeans objects
.is_mvt_without_emmeans <- function(p_adjust, model) {
  identical(tolower(p_adjust), "mvt") && !inherits(model, c("emmGrid", "emm_list"))
}


# returns `p_adjust` if it is a known method that is available for `model`,
# else `NULL`, so that the footer does not name an unknown method, or "mvt"
# for objects that are not from emmeans
.valid_p_adjust <- function(p_adjust, model = NULL) {
  if (
    !is.character(p_adjust) ||
      length(p_adjust) != 1 ||
      !tolower(p_adjust) %in% tolower(.p_adjust_methods()) ||
      .is_mvt_without_emmeans(p_adjust, model)
  ) {
    return(NULL)
  }
  p_adjust
}


.p_adjust <- function(params, p_adjust, model = NULL, verbose = TRUE) {
  # check if we have any adjustment at all, and a p-column
  if (!is.null(p_adjust) && "p" %in% colnames(params) && tolower(p_adjust) != "none") {
    # prepare arguments
    all_methods <- .p_adjust_methods()

    if (.is_mvt_without_emmeans(p_adjust, model)) {
      if (verbose) {
        insight::format_alert(
          "`p_adjust = \"mvt\"` is only available for objects from package `emmeans`. P-values were not adjusted." # nolint
        )
      }
      return(params)
    }

    # for interaction terms, e.g. for "by" argument in emmeans
    # pairwise comparison, we have to adjust the rank resp. the
    # number of estimates in a comparison family
    rank_adjust <- .p_adjust_rank(model, params, tolower(p_adjust))

    # only proceed if valid argument-value
    if (tolower(p_adjust) %in% tolower(all_methods)) {
      # save old values, to check if p-adjustment worked
      old_p_vals <- params$p
      # find statistic column
      stat_column <- match(c("F", "t", "Statistic"), colnames(params))
      stat_column <- stat_column[!is.na(stat_column)]

      if (tolower(p_adjust) %in% tolower(stats::p.adjust.methods)) {
        # base R adjustments, which need the method name in the spelling of
        # `stats::p.adjust.methods`, e.g. "BH" and not "bh"
        base_methods <- stats::p.adjust.methods
        params$p <- stats::p.adjust(
          params$p,
          method = base_methods[tolower(base_methods) == tolower(p_adjust)]
        )
      } else if (tolower(p_adjust) == "tukey") {
        # tukey adjustment
        result <- .p_adjust_tukey(
          params,
          stat_column,
          rank_adjust,
          verbose,
          model = model
        )
        params <- result$params
        verbose <- result$verbose
      } else if (tolower(p_adjust) == "scheffe" && !is.null(model)) {
        # scheffe adjustment
        params <- .p_adjust_scheffe(model, params, stat_column, rank_adjust)
      } else if (tolower(p_adjust) == "sidak") {
        # sidak adjustment
        params$p <- 1 - (1 - params$p)^(nrow(params) / rank_adjust)
      } else if (tolower(p_adjust) == "sup-t") {
        # sup-t adjustment
        params <- .p_adjust_supt(model, params)
      } else if (tolower(p_adjust) == "mvt") {
        # multivariate t adjustment, computed by emmeans
        params <- .p_adjust_mvt(model, params)
      }

      if (
        isTRUE(all(old_p_vals == params$p)) && !identical(p_adjust, "none") && verbose
      ) {
        insight::format_warning(paste0(
          "Could not apply ",
          p_adjust,
          "-adjustment to p-values. Either something went wrong, or the non-adjusted p-values were already very large."
        )) # nolint
      }
    } else if (verbose) {
      insight::format_alert(paste0("`p_adjust` must be one of ", toString(all_methods)))
    }
  }
  params
}


# calculate rank adjustment -----

.p_adjust_rank <- function(model, params, adjust = "tukey") {
  tryCatch(
    {
      correction <- 1
      if (identical(adjust, "tukey")) {
        # For Tukey, ptukey() expects nmeans (the number of means compared in
        # each family), not the number of "by" strata.
        fam_size <- .safe(model@misc$famSize)
        if (is.numeric(fam_size) && length(fam_size) == 1L && !is.na(fam_size)) {
          correction <- fam_size
        } else {
          n_levels <- .safe(insight::n_unique(unlist(strsplit(
            model@levels$contrast,
            " - ",
            fixed = TRUE
          ))))
          if (is.numeric(n_levels) && length(n_levels) == 1L && !is.na(n_levels)) {
            correction <- n_levels
          }
        }
      } else {
        by_vars <- model@misc$by.vars
        if (
          !is.null(by_vars) && length(by_vars) > 0 && all(by_vars %in% colnames(params))
        ) {
          if (length(by_vars) == 1) {
            correction <- insight::n_unique(params[[by_vars]])
          } else {
            # compute unique combinations of multiple by-variables
            by_data <- params[by_vars]
            by_groups <- interaction(by_data, drop = TRUE)
            correction <- insight::n_unique(by_groups)
          }
        }
      }

      correction
    },
    error = function(e) {
      1
    }
  )
}


# tukey adjustment -----

.p_adjust_tukey <- function(
  params,
  stat_column,
  rank_adjust = 1,
  verbose = TRUE,
  model = NULL
) {
  # For pairwise emmeans objects, delegate to emmeans so each "by" stratum uses
  # its own estimable family size (including varying family sizes with nonEst).
  if (inherits(model, "emmGrid") && identical(.safe(model@misc$estType), "pairs")) {
    p_tukey <- .safe(summary(model, adjust = "tukey", infer = c(FALSE, TRUE))$p.value)
    if (!is.null(p_tukey) && length(p_tukey) == nrow(params)) {
      params$p <- p_tukey
      return(list(params = params, verbose = FALSE))
    }
  }
  df_column <- colnames(params)[stats::na.omit(match(
    c("df", "df_error"),
    colnames(params)
  ))][1]
  if (!is.na(df_column) && length(stat_column)) {
    params$p <- suppressWarnings(stats::ptukey(
      sqrt(2) * abs(params[[stat_column]]),
      nmeans = rank_adjust,
      df = params[[df_column]],
      lower.tail = FALSE
    ))
    # for specific contrasts, ptukey might fail, and the tukey-adjustement
    # could just be simple p-value calculation
    if (all(is.na(params$p))) {
      params$p <- 2 *
        stats::pt(
          abs(params[[stat_column]]),
          df = params[[df_column]],
          lower.tail = FALSE
        )
      verbose <- FALSE
    }
  }
  list(params = params, verbose = verbose)
}


# scheffe adjustment -----

.p_adjust_scheffe <- function(model, params, stat_column, rank_adjust = 1) {
  df_column <- colnames(params)[stats::na.omit(match(
    c("df", "df_error"),
    colnames(params)
  ))][1]
  if (!is.na(df_column) && length(stat_column)) {
    # 1st try
    scheffe_ranks <- try(qr(model@linfct)$rank, silent = TRUE)

    # 2nd try
    if (inherits(scheffe_ranks, "try-error") || is.null(scheffe_ranks)) {
      scheffe_ranks <- try(model$qr$rank, silent = TRUE)
    }

    if (inherits(scheffe_ranks, "try-error") || is.null(scheffe_ranks)) {
      scheffe_ranks <- nrow(params)
    }
    scheffe_ranks <- scheffe_ranks / rank_adjust
    params$p <- stats::pf(
      params[[stat_column]]^2 / scheffe_ranks,
      df1 = scheffe_ranks,
      df2 = params[[df_column]],
      lower.tail = FALSE
    )
  }
  params
}


# mvt adjustment -----

.p_adjust_mvt <- function(model, params) {
  # emmeans adjusts each "by" group as a separate family. With
  # `infer = c(FALSE, TRUE)`, no CIs are computed, so no random numbers are
  # drawn for the CIs before the p-values
  p_mvt <- .safe(summary(model, adjust = "mvt", infer = c(FALSE, TRUE))$p.value)
  if (!is.null(p_mvt) && length(p_mvt) == nrow(params)) {
    params$p <- p_mvt
  }
  params
}


# adjusted CIs for emmeans objects -----

# `emmeans` adjusts CIs with the same method as p-values for "tukey",
# "scheffe", "sidak", "bonferroni", and "mvt". For the other methods of
# `stats::p.adjust()`, it uses a Bonferroni adjustment for CIs. We use the
# CIs of `emmeans`, so that they match `summary(x, infer = TRUE, adjust = )`.
# `.p_adjust()` applies the methods of `stats::p.adjust()` to all rows, while
# `emmeans` adjusts within each `by` group. For these methods, the CIs treat
# all rows as one family (`by = NULL`), so that CIs and p-values agree.
.ci_adjust_emmeans <- function(model, params, p_adjust, ci, verbose = TRUE) {
  all_methods <- c(stats::p.adjust.methods, "tukey", "scheffe", "sidak", "mvt")
  method <- all_methods[match(tolower(p_adjust), tolower(all_methods))]
  if (is.na(method) || method == "none" || !all(c("CI_low", "CI_high") %in% colnames(params))) {
    return(params)
  }
  s <- if (method %in% stats::p.adjust.methods) {
    .safe(summary(model, level = ci, adjust = method, infer = c(TRUE, FALSE), by = NULL))
  } else {
    .safe(summary(model, level = ci, adjust = method, infer = c(TRUE, FALSE)))
  }
  if (!is.null(s)) {
    s <- as.data.frame(s)
  }
  ci_low <- if (is.null(s)) NULL else s[[grep("lower.CL|LCL", colnames(s))[1]]]
  ci_high <- if (is.null(s)) NULL else s[[grep("upper.CL|UCL", colnames(s))[1]]]
  if (is.null(ci_low) || is.null(ci_high) || length(ci_low) != nrow(params)) {
    if (verbose) {
      insight::format_warning(
        paste0("Could not apply ", p_adjust, "-adjustment to confidence intervals.")
      )
    }
    return(params)
  }
  params$CI_low <- ci_low
  params$CI_high <- ci_high
  params
}


# sup-t adjustment -----

.p_adjust_supt <- function(model, params) {
  if ("Component" %in% colnames(params) && insight::n_unique(params$Component) > 1) {
    # if we have multiple components, we adjust each component separately
    for (component in unique(params$Component)) {
      if (!is.na(component)) {
        params[which(params$Component == component), ] <- .supt_adjust(
          params[which(params$Component == component), ],
          model,
          component = component
        )
      }
    }
    params
  } else {
    .supt_adjust(params, model)
  }
}


.supt_adjust <- function(params, model, component = NULL) {
  insight::check_if_installed("mvtnorm")
  # get correlation matrix, based on the covariance matrix
  vc <- .safe(stats::cov2cor(insight::get_varcov(model, component = component)))
  if (is.null(vc)) {
    insight::format_warning(
      "Could not calculate covariance matrix for `sup-t` adjustment."
    )
    return(params)
  }
  # get confidence interval level, or set default
  ci_level <- .safe(params$CI[1])
  if (is.null(ci_level)) {
    ci_level <- 0.95
  }
  # find degrees of freedom column, if available
  df_column <- intersect(c("df", "df_error"), colnames(params))[1]
  if (is.na(df_column)) {
    return(params)
  }
  # calculate updated confidence interval level, based on simultaenous
  # confidence intervals (https://onlinelibrary.wiley.com/doi/10.1002/jae.2656)
  crit <- mvtnorm::qmvt(
    ci_level,
    df = params[[df_column]][1],
    tail = "both.tails",
    corr = vc
  )$quantile
  # update confidence intervals
  params$CI_low <- params$Coefficient - crit * params$SE
  params$CI_high <- params$Coefficient + crit * params$SE
  # udpate p-values
  for (i in seq_len(nrow(params))) {
    params$p[i] <- 1 -
      mvtnorm::pmvt(
        lower = rep(
          -abs(stats::qt(params$p[i] / 2, df = params[[df_column]][i])),
          nrow(vc)
        ),
        upper = rep(
          abs(stats::qt(params$p[i] / 2, df = params[[df_column]][i])),
          nrow(vc)
        ),
        corr = vc,
        df = params[[df_column]][i]
      )
  }
  params
}
