# Moving from broom.mixed to parameters

Most [`tidy()`](https://generics.r-lib.org/reference/tidy.html) calls of
*broom.mixed* for *lme4* and *glmmTMB* models have an equivalent call of
[`model_parameters()`](https://easystats.github.io/parameters/reference/model_parameters.md).
The comparisons use *broom.mixed* 0.2.9.7 and the development version of
*parameters*. Both packages return the same numbers to printing
precision, except where noted.

## Fixed effects

`tidy(effects = "fixed")` corresponds to
`model_parameters(effects = "fixed")`.

\
`m`` ``<-`` `[`lmer`](https://rdrr.io/pkg/lme4/man/lmer.html)`(``Reaction`` ``~`` ``Days`` ``+`` ``(``Days`` ``|`` ``Subject``)``, data ``=`` ``sleepstudy``)`\
\
[`tidy`](https://generics.r-lib.org/reference/tidy.html)`(``m``, effects ``=`` ``"fixed"``, conf.int ``=`` ``TRUE``)`\
`#> ``# A tibble: 2 × 7`\
`#>   effect term        estimate std.error statistic conf.low conf.high`\
`#>   ``<chr>``  ``<chr>``          ``<dbl>``     ``<dbl>``     ``<dbl>``    ``<dbl>``     ``<dbl>`\
`#> ``1`` fixed  (Intercept)    251.       6.82     36.8    238.       265. `\
`#> ``2`` fixed  Days            10.5      1.55      6.77     7.44      13.5`\
[`model_parameters`](https://easystats.github.io/parameters/reference/model_parameters.md)`(``m``, effects ``=`` ``"fixed"``)`\
`#> # Fixed Effects`\
`#> `\
`#> Parameter   | Coefficient |   SE |           95% CI | t(174) |      p`\
`#> ---------------------------------------------------------------------`\
`#> (Intercept) |      251.41 | 6.82 | [237.94, 264.87] |  36.84 | < .001`\
`#> Days        |       10.47 | 1.55 | [  7.42,  13.52] |   6.77 | < .001`

The default confidence intervals of linear mixed models differ.
[`tidy()`](https://generics.r-lib.org/reference/tidy.html) uses Wald
intervals based on the normal distribution.
[`model_parameters()`](https://easystats.github.io/parameters/reference/model_parameters.md)
uses Wald intervals based on the t distribution with residual degrees of
freedom. `ci_method = "normal"` reproduces the intervals of
[`tidy()`](https://generics.r-lib.org/reference/tidy.html).

\
[`model_parameters`](https://easystats.github.io/parameters/reference/model_parameters.md)`(``m``, effects ``=`` ``"fixed"``, ci_method ``=`` ``"normal"``)`\
`#> # Fixed Effects`\
`#> `\
`#> Parameter   | Coefficient |   SE |           95% CI | t(174) |      p`\
`#> ---------------------------------------------------------------------`\
`#> (Intercept) |      251.41 | 6.82 | [238.03, 264.78] |  36.84 | < .001`\
`#> Days        |       10.47 | 1.55 | [  7.44,  13.50] |   6.77 | < .001`

The columns map as follows: `estimate` to `Coefficient`, `std.error` to
`SE`, `statistic` to `t` or `z`, `p.value` to `p`, `conf.low` and
`conf.high` to `CI_low` and `CI_high`.
[`model_parameters()`](https://easystats.github.io/parameters/reference/model_parameters.md)
adds `df_error`.

## Confidence interval methods

| broom.mixed | parameters |
|:---|:---|
| `conf.method = "Wald"` | `ci_method = "normal"` (z) or `"wald"` (t, default) |
| `conf.method = "profile"` | `ci_method = "profile"` |
| `conf.method = "boot"`, `nsim = n` | `ci_method = "boot"`, `iterations = n` |
| `ddf.method = "Satterthwaite"` | `ci_method = "satterthwaite"` |
| `ddf.method = "Kenward-Roger"` | `ci_method = "kenward"` |
| `conf.level = 0.9` | `ci = 0.9` |

Profile intervals are identical in both packages. Bootstrap intervals
are identical when both packages use the same seed. With Satterthwaite
or Kenward-Roger degrees of freedom (models fitted with *lmerTest*),
standard errors, degrees of freedom, intervals and p-values are
identical.

\
[`set.seed`](https://rdrr.io/r/base/Random.html)`(``1``)`\
`m1`` ``<-`` `[`lmer`](https://rdrr.io/pkg/lme4/man/lmer.html)`(``Reaction`` ``~`` ``Days`` ``+`` ``(``1`` ``|`` ``Subject``)``, data ``=`` ``sleepstudy``)`\
[`tidy`](https://generics.r-lib.org/reference/tidy.html)`(``m1``, effects ``=`` ``"fixed"``, conf.int ``=`` ``TRUE``, conf.method ``=`` ``"boot"``, nsim ``=`` ``50``)`\
`#> ``# A tibble: 2 × 7`\
`#>   effect term        estimate std.error statistic conf.low conf.high`\
`#>   ``<chr>``  ``<chr>``          ``<dbl>``     ``<dbl>``     ``<dbl>``    ``<dbl>``     ``<dbl>`\
`#> ``1`` fixed  (Intercept)    251.      9.75       25.8   228.       274. `\
`#> ``2`` fixed  Days            10.5     0.804      13.0     8.76      12.5`\
[`set.seed`](https://rdrr.io/r/base/Random.html)`(``1``)`\
[`model_parameters`](https://easystats.github.io/parameters/reference/model_parameters.md)`(``m1``, effects ``=`` ``"fixed"``, ci_method ``=`` ``"boot"``, iterations ``=`` ``50``)`\
`#> # Fixed Effects`\
`#> `\
`#> Parameter   | Coefficient |   SE |           95% CI | t(176) |      p`\
`#> ---------------------------------------------------------------------`\
`#> (Intercept) |      251.41 | 9.75 | [228.04, 274.15] |  25.79 | < .001`\
`#> Days        |       10.47 | 0.80 | [  8.76,  12.46] |  13.02 | < .001`

`bootstrap = TRUE` in
[`model_parameters()`](https://easystats.github.io/parameters/reference/model_parameters.md)
bootstraps the point estimates as well as the intervals.

## Random effect parameters

`tidy(effects = "ran_pars")` corresponds to
`model_parameters(effects = "random")`.

\
[`tidy`](https://generics.r-lib.org/reference/tidy.html)`(``m``, effects ``=`` ``"ran_pars"``)`\
`#> ``# A tibble: 4 × 4`\
`#>   effect   group    term                  estimate`\
`#>   ``<chr>``    ``<chr>``    ``<chr>``                    ``<dbl>`\
`#> ``1`` ran_pars Subject  sd__(Intercept)        24.7   `\
`#> ``2`` ran_pars Subject  sd__Days                5.92  `\
`#> ``3`` ran_pars Subject  cor__(Intercept).Days   0.065``6`\
`#> ``4`` ran_pars Residual sd__Observation        25.6`\
[`model_parameters`](https://easystats.github.io/parameters/reference/model_parameters.md)`(``m``, effects ``=`` ``"random"``)`\
`#> # Random Effects`\
`#> `\
`#> Parameter                     | Coefficient |   SE |         95% CI`\
`#> -------------------------------------------------------------------`\
`#> SD (Intercept: Subject)       |       24.74 | 5.84 | [15.58, 39.28]`\
`#> SD (Days: Subject)            |        5.92 | 1.25 | [ 3.92,  8.95]`\
`#> Cor (Intercept~Days: Subject) |        0.07 | 0.32 | [-0.51,  0.60]`\
`#> SD (Residual)                 |       25.59 | 1.51 | [22.80, 28.72]`

Standard deviations and correlations are identical.
`tidy(scales = "vcov")` returns variances and covariances.
[`model_parameters()`](https://easystats.github.io/parameters/reference/model_parameters.md)
has no such argument. `as.data.frame(VarCorr(m))` returns the same
variances and covariances.

[`model_parameters()`](https://easystats.github.io/parameters/reference/model_parameters.md)
reports intervals and standard errors for random effect parameters.
[`tidy()`](https://generics.r-lib.org/reference/tidy.html) returns `NA`
for them with Wald intervals. With `conf.method = "profile"`,
[`tidy()`](https://generics.r-lib.org/reference/tidy.html) and
`model_parameters(ci_random = TRUE, ci_method = "profile")` return
identical intervals.

\
[`tidy`](https://generics.r-lib.org/reference/tidy.html)`(``m1``, effects ``=`` ``"ran_pars"``, conf.int ``=`` ``TRUE``, conf.method ``=`` ``"profile"``)`\
`#> ``# A tibble: 2 × 6`\
`#>   effect   group    term            estimate conf.low conf.high`\
`#>   ``<chr>``    ``<chr>``    ``<chr>``              ``<dbl>``    ``<dbl>``     ``<dbl>`\
`#> ``1`` ran_pars Subject  sd__(Intercept)     37.1     26.0      52.9`\
`#> ``2`` ran_pars Residual sd__Observation     31.0     27.8      34.6`\
[`model_parameters`](https://easystats.github.io/parameters/reference/model_parameters.md)`(``m1``, effects ``=`` ``"random"``, ci_random ``=`` ``TRUE``, ci_method ``=`` ``"profile"``)`\
`#> # Random Effects`\
`#> `\
`#> Parameter               | Coefficient |         95% CI`\
`#> ------------------------------------------------------`\
`#> SD (Intercept: Subject) |       37.12 | [26.01, 52.94]`\
`#> SD (Residual)           |       30.99 | [27.81, 34.59]`

## Conditional modes

`tidy(effects = "ran_vals")` corresponds to
`model_parameters(effects = "random", group_level = TRUE)`. Estimates,
standard errors and intervals agree.

\
[`head`](https://rdrr.io/r/utils/head.html)`(`[`tidy`](https://generics.r-lib.org/reference/tidy.html)`(``m``, effects ``=`` ``"ran_vals"``, conf.int ``=`` ``TRUE``)``, ``4``)`\
`#> ``# A tibble: 4 × 8`\
`#>   effect   group   level term        estimate std.error conf.low conf.high`\
`#>   ``<chr>``    ``<chr>``   ``<chr>`` ``<chr>``          ``<dbl>``     ``<dbl>``    ``<dbl>``     ``<dbl>`\
`#> ``1`` ran_vals Subject 308   (Intercept)     2.26      12.1 -``21.4``         25.9`\
`#> ``2`` ran_vals Subject 309   (Intercept)   -``40.4``       12.1 -``64.1``        -``16.7`\
`#> ``3`` ran_vals Subject 310   (Intercept)   -``39.0``       12.1 -``62.6``        -``15.3`\
`#> ``4`` ran_vals Subject 330   (Intercept)    23.7       12.1   0.032``2``      47.3`\
[`head`](https://rdrr.io/r/utils/head.html)`(`[`model_parameters`](https://easystats.github.io/parameters/reference/model_parameters.md)`(``m``, effects ``=`` ``"random"``, group_level ``=`` ``TRUE``)``, ``4``)`\
`#> # Random Effects`\
`#> `\
`#> Parameter         | Coefficient |    SE |           95% CI`\
`#> ----------------------------------------------------------`\
`#> (Intercept) [308] |        2.26 | 12.07 | [-21.40,  25.92]`\
`#> (Intercept) [309] |      -40.40 | 12.07 | [-64.06, -16.74]`\
`#> (Intercept) [310] |      -38.96 | 12.07 | [-62.62, -15.30]`\
`#> (Intercept) [330] |       23.69 | 12.07 | [  0.03,  47.35]`

`tidy(effects = "ran_coefs")` returns the sum of the fixed effects and
the conditional modes of each group.
[`model_parameters()`](https://easystats.github.io/parameters/reference/model_parameters.md)
has no equivalent. `modelbased::estimate_grouplevel(type = "total")`
returns the same estimates.

\
[`head`](https://rdrr.io/r/utils/head.html)`(`[`tidy`](https://generics.r-lib.org/reference/tidy.html)`(``m``, effects ``=`` ``"ran_coefs"``)``, ``4``)`\
`#> ``# A tibble: 4 × 5`\
`#>   effect    group   level term        estimate`\
`#>   ``<chr>``     ``<chr>``   ``<chr>`` ``<chr>``          ``<dbl>`\
`#> ``1`` ran_coefs Subject 308   (Intercept)     254.`\
`#> ``2`` ran_coefs Subject 309   (Intercept)     211.`\
`#> ``3`` ran_coefs Subject 310   (Intercept)     212.`\
`#> ``4`` ran_coefs Subject 330   (Intercept)     275.`\
[`head`](https://rdrr.io/r/utils/head.html)`(``modelbased``::`[`estimate_grouplevel`](https://easystats.github.io/modelbased/reference/estimate_grouplevel.html)`(``m``, type ``=`` ``"total"``)``, ``4``)`\
`#> Group   | Level | Parameter   | Coefficient`\
`#> -------------------------------------------`\
`#> Subject | 308   | (Intercept) |      253.66`\
`#> Subject | 308   | Days        |       19.67`\
`#> Subject | 309   | (Intercept) |      211.01`\
`#> Subject | 309   | Days        |        1.85`

## Exponentiated coefficients

`exponentiate = TRUE` works in both packages. Estimates, standard errors
and intervals agree.

\
`g`` ``<-`` `[`glmer`](https://rdrr.io/pkg/lme4/man/glmer.html)`(`[`cbind`](https://rdrr.io/r/base/cbind.html)`(``incidence``, ``size`` ``-`` ``incidence``)`` ``~`` ``period`` ``+`` ``(``1`` ``|`` ``herd``)``, data ``=`` ``cbpp``, family ``=`` ``binomial``)`\
\
[`tidy`](https://generics.r-lib.org/reference/tidy.html)`(``g``, effects ``=`` ``"fixed"``, conf.int ``=`` ``TRUE``, exponentiate ``=`` ``TRUE``)`\
`#> ``# A tibble: 4 × 8`\
`#>   effect term        estimate std.error statistic     p.value conf.low conf.high`\
`#>   ``<chr>``  ``<chr>``          ``<dbl>``     ``<dbl>``     ``<dbl>``       ``<dbl>``    ``<dbl>``     ``<dbl>`\
`#> ``1`` fixed  (Intercept)    0.247    0.057``4``     -``6.02``     1.79``e``-9``   0.157      0.389`\
`#> ``2`` fixed  period2        0.371    0.114      -``3.24``     1.21``e``-3``   0.203      0.676`\
`#> ``3`` fixed  period3        0.323    0.106      -``3.46``     5.49``e``-4``   0.171      0.614`\
`#> ``4`` fixed  period4        0.206    0.088``0``     -``3.70``     2.18``e``-4``   0.089``1``     0.476`\
[`model_parameters`](https://easystats.github.io/parameters/reference/model_parameters.md)`(``g``, effects ``=`` ``"fixed"``, exponentiate ``=`` ``TRUE``)`\
`#> # Fixed Effects`\
`#> `\
`#> Parameter   | Odds Ratio |   SE |       95% CI |     z |      p`\
`#> ---------------------------------------------------------------`\
`#> (Intercept) |       0.25 | 0.06 | [0.16, 0.39] | -6.02 | < .001`\
`#> period [2]  |       0.37 | 0.11 | [0.20, 0.68] | -3.24 | 0.001 `\
`#> period [3]  |       0.32 | 0.11 | [0.17, 0.61] | -3.46 | < .001`\
`#> period [4]  |       0.21 | 0.09 | [0.09, 0.48] | -3.70 | < .001`

## glmmTMB

`component` in
[`tidy()`](https://generics.r-lib.org/reference/tidy.html) corresponds
to `component` in
[`model_parameters()`](https://easystats.github.io/parameters/reference/model_parameters.md).
The values `"cond"`, `"zi"` and `"disp"` become `"conditional"`,
`"zero_inflated"` and `"dispersion"`.
[`tidy()`](https://generics.r-lib.org/reference/tidy.html) supports
`"cond"` and `"zi"` only.

\
[`data`](https://rdrr.io/r/utils/data.html)`(``"Salamanders"``, package ``=`` ``"glmmTMB"``)`\
`mt`` ``<-`` `[`glmmTMB`](https://rdrr.io/pkg/glmmTMB/man/glmmTMB.html)`(`\
`  ``count`` ``~`` ``mined`` ``+`` ``(``1`` ``|`` ``site``)``,`\
`  zi ``=`` ``~``mined``,`\
`  family ``=`` ``poisson``,`\
`  data ``=`` ``Salamanders`\
`)`\
\
[`tidy`](https://generics.r-lib.org/reference/tidy.html)`(``mt``, effects ``=`` ``"fixed"``, component ``=`` ``"zi"``, conf.int ``=`` ``TRUE``)`\
`#> ``# A tibble: 2 × 9`\
`#>   effect component term        estimate std.error statistic  p.value conf.low`\
`#>   ``<chr>``  ``<chr>``     ``<chr>``          ``<dbl>``     ``<dbl>``     ``<dbl>``    ``<dbl>``    ``<dbl>`\
`#> ``1`` fixed  zi        (Intercept)     1.14     0.235      4.85 1.26``e``- 6``    0.679`\
`#> ``2`` fixed  zi        minedno        -``1.74``     0.262     -``6.63`` 3.44``e``-11``   -``2.25`` `\
`#> ``# ℹ 1 more variable: conf.high <dbl>`\
[`model_parameters`](https://easystats.github.io/parameters/reference/model_parameters.md)`(``mt``, effects ``=`` ``"fixed"``, component ``=`` ``"zero_inflated"``)`\
`#> # Fixed Effects (Zero-Inflation Component)`\
`#> `\
`#> Parameter   | Log-Mean |   SE |         95% CI |     z |      p`\
`#> ---------------------------------------------------------------`\
`#> (Intercept) |     1.14 | 0.24 | [ 0.68,  1.60] |  4.85 | < .001`\
`#> mined [no]  |    -1.74 | 0.26 | [-2.25, -1.22] | -6.63 | < .001`

Wald, profile and `uniroot` intervals of the conditional model agree
between both packages (`ci_method = "wald"`, `"profile"` or
`"uniroot"`). Random effect standard deviations and conditional modes
agree. For this model, `tidy(effects = "ran_pars", conf.int = TRUE)`
returns `NA` as interval limits of the random effect standard deviation.
For a model with a `dispformula`,
[`tidy()`](https://generics.r-lib.org/reference/tidy.html) in
*broom.mixed* 0.2.9.7 reports the interval of the dispersion intercept
as the interval of the random effect standard deviation.
[`model_parameters()`](https://easystats.github.io/parameters/reference/model_parameters.md)
reports the interval of `confint(mt, "theta_")`.

## glance() and augment()

*parameters* has no function for model-level summaries or
observation-level output. Functions of *performance* and *insight*
return the corresponding values.
[`performance::model_performance()`](https://easystats.github.io/performance/reference/model_performance.html)
returns AIC, BIC and the residual standard deviation with the same
values as
[`glance()`](https://generics.r-lib.org/reference/glance.html), and adds
R², ICC and RMSE.

| broom.mixed | Equivalent |
|:---|:---|
| [`glance()`](https://generics.r-lib.org/reference/glance.html) | [`performance::model_performance()`](https://easystats.github.io/performance/reference/model_performance.html), [`insight::n_obs()`](https://easystats.github.io/insight/reference/n_obs.html) |
| [`augment()`](https://generics.r-lib.org/reference/augment.html), `.fitted` (link scale) | `insight::get_predicted(m, predict = "link")` or `predict(m)` |
| Predictions on the response scale | `insight::get_predicted(m)` |
| [`augment()`](https://generics.r-lib.org/reference/augment.html), `.resid` | [`residuals()`](https://rdrr.io/r/stats/residuals.html) |

\
[`glance`](https://generics.r-lib.org/reference/glance.html)`(``m``)`\
`#> ``# A tibble: 1 × 7`\
`#>    nobs sigma logLik   AIC   BIC REMLcrit df.residual`\
`#>   ``<int>`` ``<dbl>``  ``<dbl>`` ``<dbl>`` ``<dbl>``    ``<dbl>``       ``<int>`\
`#> ``1``   180  25.6  -``872.`` ``1``756. ``1``775.    ``1``744.         174`\
`performance``::`[`model_performance`](https://easystats.github.io/performance/reference/model_performance.html)`(``m``)`\
`#> # Indices of model performance`\
`#> `\
`#> AIC    |   AICc |    BIC | R2 (cond.) | R2 (marg.) |   ICC |   RMSE |  Sigma`\
`#> ----------------------------------------------------------------------------`\
`#> 1755.6 | 1756.1 | 1774.8 |      0.799 |      0.279 | 0.722 | 23.438 | 25.592`

## Gaps

The table lists features of *broom.mixed* that *parameters* does not
offer, based on running both packages on the examples above and on one
small model per class.

| Feature or class | Status in parameters |
|:---|:---|
| `effects = "ran_coefs"` | No equivalent. `modelbased::estimate_grouplevel(type = "total")` returns the same estimates for *lme4* models. |
| `scales = "vcov"` | No equivalent. `as.data.frame(lme4::VarCorr(m))` returns the variances and covariances. |
| `exponentiate_ran_coefs`, `ran_prefix` | No equivalent. Column `term` is named `Parameter` and uses labels such as `SD (Intercept)` and `Cor (Intercept~Days)` instead of `sd__(Intercept)`. |
| Column `group` | Named `Group`. Column `effect` is named `Effects`. Column `level` is named `Level` and appears with `group_level = TRUE`. |
| `MixMod` random effects | `SE` and intervals of random effect parameters are `NA`. |
| `lme` with `effects = "ran_vals"` | `model_parameters(group_level = TRUE)` fails with an error for `lme` objects. |
| `lme` with `effects = "ran_pars"` | Intervals and standard errors are `NA` ([`tidy()`](https://generics.r-lib.org/reference/tidy.html) uses [`nlme::intervals()`](https://rdrr.io/pkg/nlme/man/intervals.html)). The correlation is rounded to three digits (-0.609 against -0.60933). |
| `MCMCglmm` variance components | [`model_parameters()`](https://easystats.github.io/parameters/reference/model_parameters.md) returns the fixed effects only. `tidy(effects = "ran_pars")` returns the variances. |
| Objects of class `mcmc` and `mcmc.list` | [`model_parameters()`](https://easystats.github.io/parameters/reference/model_parameters.md) returns `NULL` with a message. `as_draws = TRUE` fails for `mcmc` objects. |
| `lmList4` ([`lme4::lmList()`](https://rdrr.io/pkg/lme4/man/lmList.html)), `allFit`, `mediate.mer` | Not supported by [`model_parameters()`](https://easystats.github.io/parameters/reference/model_parameters.md). |
| `VarCorr.lme`, `varFunc`, `varComb` | Not model objects. Not supported. |
| `TMB` objects (`MakeADFun()`) | No method. |
| `rjags` | No method. Not checked because it requires JAGS. |
| `gamm4` | [`model_parameters()`](https://easystats.github.io/parameters/reference/model_parameters.md) on the returned list reports the `gam` part (smooth terms, F tests). The random effects are reported for `model_parameters(fit$mer)`, where smooth terms appear as fixed effects with names such as `Xs(Days)Fx1`. |
| [`glance()`](https://generics.r-lib.org/reference/glance.html) and [`augment()`](https://generics.r-lib.org/reference/augment.html) | No single function. See the previous section. [`augment()`](https://generics.r-lib.org/reference/augment.html) for `brmsfit`, `clmm`, `gamm4`, `gls` and `glmmTMB` has no direct equivalent. |
| Bayesian models, `std.error` | [`tidy()`](https://generics.r-lib.org/reference/tidy.html) returns the posterior standard deviation. `model_parameters(centrality = "mean", dispersion = TRUE)` returns it as `SD`, also for group level effects. |
| Bayesian models, `ess` | `tidy(ess = TRUE)` returns the basic effective sample size of [`posterior::ess_basic()`](https://mc-stan.org/posterior/reference/ess_basic.html). [`bayestestR::effective_sample()`](https://easystats.github.io/bayestestR/reference/effective_sample.html) returns the bulk and tail effective sample sizes. `rhat` agrees. |
| Bayesian models, centrality | [`tidy()`](https://generics.r-lib.org/reference/tidy.html) returns the posterior mean. [`model_parameters()`](https://easystats.github.io/parameters/reference/model_parameters.md) returns the median. Use `centrality = "mean"`. |

Both packages return the same estimates and standard errors of fixed
effects for models of class `lmerMod`, `glmerMod`, `rlmerMod`, `clmm`,
`glmmTMB`, `lme`, `gls`, `gamlss` and `MixMod`. For `brmsfit` models,
this requires `centrality = "mean"` and `dispersion = TRUE`. For
`gamlss` models, p-values differ, because the t tests use different
degrees of freedom.
