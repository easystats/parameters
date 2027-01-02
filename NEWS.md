# parameters (devel)

* `standardize_parameters()` and `model_parameters(standardize = )` gain the
  method `"exact"` for models of class `lm`, `glm` and `merMod`. It reproduces
  the coefficients of `method = "refit"` without refitting the model, also for
  interactions between continuous predictors and between continuous
  predictors and factors, for which `"smart"` differs from `"refit"`. It
  transforms the coefficients and their covariance matrix with the linear map
  between the original and the standardized model matrix (#708). Models
  without an intercept or with an offset are refitted instead.

* `model_parameters()` no longer errors for *ordinal* `clm` models with
  non-estimable coefficients (#1391).

* `print()`, `format()` and related methods keep the columns named in the
  `"idvars"` attribute of a `parameters_model` data frame when `select` is used,
  in addition to `Parameter`, `Component`, `Effects`, `Response` and `Subgroup`.
  `equivalence_test()` for **modelbased** objects keeps the `"idvars"` attribute
  and the columns it names. Row identification by several columns requires
  insight#1369 (#1023).

* GLM results with profile confidence intervals now use the appropriate t or z
  distribution for p-values (#1384).

* `standardize_info()`, and `standardize_parameters()` with `method = "basic"`,
  `"posthoc"` or `"smart"`, are faster for models with factors that have many
  levels. For a factor with 200 levels, the time decreased from 1.8 to 0.2
  seconds.

# parameters 0.32.0

## Breaking Changes

* The `size_title`, `size_axis_title` and `size_axis_text` arguments of the
  `tinyplot()` method for `parameters_model` objects are now applied on top of
  the plot theme, so they no longer silently stop working when a `theme` is
  given. `size_point` and `size_line` are now strict aliases of `cex` and
  `lwd`: if both are supplied, `cex`/`lwd` win, with a message (#1254).

## Changes

* The `tinyplot()` method for `parameters_model` objects gains a `type`
  argument (`"pointrange"` or `"errorbar"`), a `show_intercept` argument, and
  `xlim`, `ylim`, `xlab` and `ylab` arguments for controlling the axes.

* The `tinyplot()` method for `parameters_model` objects no longer drops random
  effects, nor restricts multi-component models to their conditional component.
  Models with several components, or with both fixed and random effects, are
  now faceted instead, so that variance components are never drawn on the same
  axis as coefficients. The new `component` and `effects` arguments restrict the
  plot to a subset of the parameters.

* New `tinyplot()` method for `parameters_simulate` objects (returned by
  `simulate_parameters()`), which draws the distribution of the simulated draws
  as density, ridgeline, violin, boxplot, jitter or sina plots.

* New `"easystats"` *tinyplot* theme, registered when *parameters* is loaded,
  and used by default by its `tinyplot()` methods (unless the user has set
  their own theme globally via `tinyplot::tinytheme()`). Pass `theme` to use a
  different one.

* These methods require *tinyplot* 0.8.0 or later.

* The printed output of `model_parameters()` for `mediate` objects adds a note
  whenever the proportion mediated or its interval is outside 0% to 100%
  (easystats/bayestestR#690).

* New article "Moving from broom.mixed to parameters" maps common *broom.mixed*
  calls to *parameters* and lists features that *parameters* lacks (#1095).

* The package license changed from GPL-3 to MIT (#368).

* `model_parameters()` for **spaMM** models (`HLfit`) supports `effects = "random"`
  and `effects = "all"`, which report the random effects SDs and correlations.
  The default remains `effects = "fixed"` (#890).

* `select_parameters()` supports `gamsel` and `cv.gamsel` models from the
  **gamsel** package. It returns the selected type of each predictor (excluded,
  linear, nonlinear) at a point of the regularization path (#161).

* `model_parameters()` supports `glmpca` objects from the **glmpca** package
  (GLM-PCA for counts and binary data). The loadings are orthogonalized with a
  singular value decomposition of the latent term on the link scale and are
  returned like the loadings of a PCA (#164).

* `standardize_parameters()` and `model_parameters(standardize = )` support
  post hoc standardization (`"posthoc"`, `"basic"`, `"smart"`, `"pseudo"`) of
  multivariate linear models, such as `lm(cbind(y1, y2) ~ x)`. Each response is
  standardized with its own standard deviation. Multivariate models of other
  classes still give an error (#707).

* The documentation of `principal_components()` and `factor_analysis()` describes
  the `n.rotations` argument of **psych**, which sets the number of random
  starting values for the rotation (#489).

* `principal_components()` stores the data in the `"data"` attribute and the name of
  the data in the new `"data_name"` attribute. Previously, `"data"` held the name.
  The `"dataset"` attribute still holds the data (#350).

* `model_parameters()` reports group medians for Wilcoxon rank-sum tests
  when the two original input vectors are still available by name and
  reproduce the reported `W` statistic (#492).

* `model_parameters()` with `standardize = "posthoc"`, `"basic"`, `"smart"`,
  `"pseudo"` or `"sdy"` is up to 10 times faster for large models, because the
  model is no longer deparsed to look it up.

* New article "Adding Support for a New Model Class" lists the methods a new model
  class needs so that `model_parameters()` works through its default method, and
  the generics for special cases (easystats/easystats#73).

* `model_parameters()` returns a `Response` column for **brms** models with
  `categorical()` or `multinomial()` family, and `print()` groups the table by
  response level. This requires the corresponding change in **insight**
  (#1277).

* `model_parameters()` for *lme4* `glmer()` models with `ci_random = TRUE` now
  reports a message when the family is neither binomial nor Poisson, since
  these families are not supported by *merDeriv* (#890).

* `model_parameters()` for *emmeans* objects now adjusts confidence intervals
  with the same method as the p-values, as `summary(x, infer = TRUE, adjust =
  )` does. This also applies to an adjustment stored in the object, e.g. the
  Tukey adjustment of `pairs()`. Methods for which *emmeans* has no
  CI adjustment, such as `"holm"`, use its Bonferroni CIs. Before, only the
  p-values were adjusted (#854).
  With `by` groups, the CIs use the family of the p-values: all rows for the
  methods of `stats::p.adjust()`, and each `by` group for `"tukey"`,
  `"scheffe"`, `"sidak"` and `"mvt"`.

* ANOVA and hypothesis-test tables identify one-sided effect-size confidence
  intervals using the direction and bounds of the computed intervals (#584).

## Bug fixes

* The reference line drawn by the `tinyplot()` method for `parameters_model`
  objects is now drawn in every facet, rather than only the last panel.

* `standard_error()` and `ci()` for *pgmm* models accept `vcov` and `vcov_args`
  explicitly. `model_parameters()` now uses robust standard errors, confidence
  intervals, and p-values for these models, where it previously ignored `vcov`
  with a warning (#1259).

* `dof_betwithin()` and `ci_method = "betwithin"` now follow the between-within
  rule of SAS `PROC MIXED` (`DDFM=BETWITHIN`) for models with one grouping
  factor. Terms that vary within clusters get `N - clusters - rank` degrees of
  freedom, and all other terms, including the intercept, get `clusters - rank`.
  Previously, only terms with a random slope were treated as within terms, and
  models with a random slope of a factor returned the positions of the
  coefficients (1, 2, 3, ...) instead of degrees of freedom. The results agree
  with SAS for the Potthoff and Roy growth data (#192).

* `model_parameters()`, `ci()`, `standard_error()` and `p_value()` for *lme4*
  linear mixed models showed the hint to set `ci_method = "satterthwaite"`
  even when `ci_method` (or `method`) was set, or when `verbose = FALSE`.
  Internal calls no longer show the hint.

* `model_parameters()` for one-sample `t.test()` and z-tests with `mu != 0`
  reported the CI of the mean next to the `Difference`. The CI is now the CI of
  the difference (the mean minus `mu`).

* `standardize_parameters()` and `standardize_info()` no longer fail with
  "missing value where TRUE/FALSE needed" for models with terms of unknown type,
  e.g., `lm(iris$Sepal.Length ~ iris$Petal.Length)`. Method `"basic"` returns
  the standardized coefficients. Methods `"smart"` and `"posthoc"` cannot assume
  a standard deviation for non-binary terms of unknown type and return `NA` with
  a warning.

* `model_parameters()` labeled coefficients "Risk Ratio" (or "Log-Risk") for
  binomial models with cloglog or cauchit links, and "IRR" (or "Log-Mean") for
  count models with non-log links, such as `poisson("sqrt")`. These models now
  use the generic label "Coefficient".

* `model_parameters()` for `mira` objects no longer fails with "formal argument
  matched by multiple actual arguments" when `bootstrap`, `iterations`,
  `merge_by`, or `standardize` is passed. This fixes `sjPlot::tab_model()` for
  `mira` objects (strengejacke/sjPlot#811). `bootstrap = TRUE` gives a message,
  because bootstrapping is not available for pooled models.

* `format_parameters()` and `model_parameters()` cleaned only the first
  `as.factor()`, `factor()` or similar term in a parameter name. Interactions
  of two such terms showed the second one as, e.g., `as cyl6` or `factor(cyl)6`
  instead of `cyl [6]` (easystats/report#166).

* `model_parameters()` for *rstanarm* mixed models (e.g. `stan_lmer()`) showed
  variances and covariances labeled `Sigma (Intercept)`, not SDs. It now shows
  SDs and correlations labeled as for *lme4*, e.g. `SD (Intercept: Subject)`.
  `effects = "random"` returns only these rows and no longer fails to print;
  `group_level = TRUE` gives the group-level estimates (#1271).

* `model_parameters()` for `prop.test()` with two groups returned the absolute
  difference of the proportions, while the confidence interval is that of the
  first minus the second proportion. For `prop.test(c(15, 25), c(50, 50))`,
  it printed a difference of 20.00% with the CI [-0.41, 0.01]. The difference
  now has the sign of its CI and is printed in the same units (-0.20).

# parameters 0.31.0

## Breaking Changes

* `compare_parameters()`'s `ci_method` now defaults to `NULL`, so the value is
  potentially set by the models' unique methods.

* `model_parameters()`, `ci()`, `standard_error()`, and `p_value()` now default
  to the Satterthwaite approximation for `lmerModLmerTest` models and suggest
  doing so for `lmerMod` models (#989).

## Changes

* `model_parameters()` supports Rayleigh, Kuiper, Watson, and Rao spacing
  tests from *circular* (#932).

* `model_parameters()` for models from *blavaan* with `standardize` no longer
  returns rows for parameters with fixed or constant standardized draws, such
  as the standardized variances of exogenous latent variables. `print()` now
  says that the parameters are standardized and names the type. The output now
  also drops `p_significance`, because its result depends on the scale of the
  parameters. Version 0.30.0 already dropped the ROPE tests and Bayes factors.
  Test names now match as in *bayestestR*. If you give these tests in other
  spellings, for example `test = "ROPE"`, the output also drops them. If
  `verbose = TRUE`, an explicit `diagnostic` other than `NULL`, `FALSE` or
  `"none"` now gives a warning, because the standardized draws have no chain
  information. `ci_method = "si"` now gives an error.

* For mixed models without their own bootstrap method, `bootstrap_model()` now
  resamples whole clusters instead of single rows, with `type = "ordinary"`
  (the default) or `type = "balanced"`. Examples are models from
  *ordinal*, *cplm* or *nlme*. This also changes `bootstrap_parameters()` and
  `model_parameters()` with `bootstrap = TRUE`. Grouping factors that are not
  nested in one factor give an error.

* `model_parameters()` for objects from *emmeans* supports `p_adjust = "mvt"`,
  which adjusts p-values based on the multivariate t distribution (#854).

* `model_parameters()` uses variable labels for coefficients in *multcomp*
  hypothesis labels (#1139).

## Bug fixes

* `model_parameters()` for `emmGrid` objects now correctly uses the family size
  instead of the stratum count when applying Tukey *p*-value adjustments
  (`p_adjust = "tukey"`), ensuring consistency with `emmeans`.

* The footer of printed `model_parameters()` output with `include_info = TRUE`
  now labels the R2 values of *brms* and *rstanarm* models, as "Conditional
  R2" and "Marginal R2" for mixed models and as "R2" otherwise. Before, the
  values had no labels, for example `: 0.842; : 0.656`. The values were
  correct (#1271).

* `model_parameters()` with `standardize` (other than `"refit"`) returned wrong
  standardized coefficients when only some parameters were kept, for example
  with `keep`, `parameters` or `component`. The kept rows were scaled with the
  standard deviations of other parameters. For models with one set of
  parameters per response level, such as `nnet::multinom()`, all levels after
  the first were not standardized. For *glmmTMB* models with zero-inflation,
  `component = "zi"` gave an error.

* `model_parameters()` for *BayesFactor* objects with more than one model, for
  example from `regressionBF()` or `anovaBF()`, now shows the Bayes factor of
  the first model in every row. The parameters also come from that model. Before
  this fix, the rows showed the Bayes factors of all models (#1084).

* `bootstrap_model()` with `type = "parametric"` no longer fails for models
  without their own bootstrap method, such as `lm` or `glm`. It now draws new
  responses with `simulate()` and refits the model to them. Two kinds of model
  give an error that suggests `type = "ordinary"`. In the first kind,
  `simulate()` has no method, fails, or does not return one numeric response
  per row. In the second kind, the response in the formula is not one column
  of the data, for example `log(y)` or `cbind()`.

* Fixed issue where `bootstrap_parameters()` and `model_parameters()` with
  `bootstrap = TRUE` mislabeled the zero-inflation parameters of *glmmTMB*
  models. `bootstrap_model()` now adds the suffix `_zi` to these parameters,
  and bootstrapped output no longer includes dispersion parameters (#1284).

* The `p_adjust` argument in `model_parameters()` now accepts the methods from
  `stats::p.adjust.methods` in any letter case, for example `"bh"`. Before,
  this failed with an error. An invalid value for `p_adjust` no longer shows the
  method in the footer of the printed output (#854).

* Fixed issue where `standard_error()` returned `NULL` for objects from
  `datawizard::skewness()` and `datawizard::kurtosis()`.

* Fixed issue where `standardize_info()`, `standardize_parameters()` and
  `standardize_posteriors()` returned wrong values for `brmsfit` models. With
  `method = "posthoc"` or `"smart"`, untransformed continuous predictors were
  not multiplied by their SD. With `method = "smart"`, factor, character and
  logical predictors of linear models used the SD of the whole response, unlike
  the same model from `lm()`. With a transformed term, such as `log(x)`,
  `method = "posthoc"` and `"smart"` now revert to `"basic"` with a message, as
  for `lm()`. The values for interaction terms and for terms that are converted
  in the formula, such as `log(x)` or `factor(x)`, can still be wrong. The same
  is true for predictors that follow such a term (#1243).

* `model_parameters()` for multivariate models, for example
  `lm(cbind(y1, y2) ~ x)`, now gives an error with a post-hoc `standardize`
  method such as `"posthoc"`, `"basic"` or `"smart"`, as `standardize_parameters()`
  already did. Before this fix, the results were wrong and no warning was shown.
  The rows of the first response used the standard deviation of all responses
  pooled. The rows of the other responses were not standardized.
  `standardize = "refit"` still works for these models (#707).

* `ci()` with `method = "boot"` and `model_parameters()` with `ci_method = "boot"`
  for *glmmTMB* models now give a message that this method only works for `merMod`
  models. Before this fix, they returned Wald intervals with no message. The
  footer of the printed output said that the intervals were from a parametric
  bootstrap. The values do not change. To bootstrap these models, use
  `bootstrap_parameters()` or `bootstrap = TRUE`.

* Fixed issue where `standardize_parameters()` and `standardize_info()` with
  `method = "smart"` returned wrong values for factor, character and logical
  predictors. If the first row of the data was at another level, the effects
  were scaled by the response SD at that level. They are now scaled by the
  response SD at the reference level. For example, `lm(mpg ~ factor(cyl), mtcars)`
  gave -4.76 for `factor(cyl)6`, and now gives -1.53. Sum and Helmert contrasts
  have no reference level and do not change.

* Fixed issue where `model_parameters()` with `ci_method = "boot"` for *lme4*
  models ignored `iterations`. The bootstrapped confidence intervals of the
  fixed effects and the random effect variances always used 500 replicates.
  They now use `iterations`, so calls that do not set it use the documented
  default of 1000 replicates. `ci()` still defaults to 500.

# parameters 0.30.0

## Changes

* `model_parameters()` now supports objects from `TukeyHSD()` (#738).

* `model_parameters()` now saves information about the type of HC-vcov
  calculation as attribute.

* `model_parameters()` now raises a warning instead of a message when the
  `vcocv` is supplied to calculate sandwich standard errors, but not supported
  by the model class.

## Bug fixes

* `model_parameters()` for objects from *marginaleffects* no longer drops or
  renames columns of focal terms or `by` variables whose names equal column
  names that the output uses, such as `type` or `t`.

* `model_parameters()` for objects from *marginaleffects*: a `by` variable
  with the name of an output column, such as `p` or `SE`, is now returned as
  `p.1` or `SE.1`. The output column keeps its name. This does not apply to
  Bayesian models. It also does not apply to the `predictions()` columns
  `Predicted`, `SE`, `CI_low` and `CI_high`, which *marginaleffects* itself
  overwrites.

* `equivalence_test()` for *lavaan* models no longer fails with an error about
  `range` when the model was fitted inside a function. Functions that look up
  the original model by its name now also find it in the calling functions.

* `bootstrap_model()` and `bootstrap_parameters()` with
  `type = "semiparametric"` no longer fail for models from *lme4*. For models
  from *glmmTMB*, this type now gives an informative error, because
  `lme4::bootMer()` does not support it for these models (#1242).

* `model_parameters()` and `ci()` no longer fail for `merModList` models from
  *merTools* with the error "formal argument "component" matched by multiple
  actual arguments" (#1199).

* If the `htest` object of a Spearman or Kendall correlation test carries a
  confidence interval, `model_parameters()` now returns it. Before, only
  Pearson correlations showed a confidence interval (#1003).

* `model_parameters()` for models from *blavaan* now works with
  `standardize = TRUE`, `"all"` or `"std.all"` and summarizes the standardized
  posterior draws. This requires *insight* 1.6.0 or later. As for *lavaan*
  models, `standardize = "latent"` or `"std.lv"` and `"no_exogenous"` or
  `"std.nox"` summarize the draws of the matching `type` of
  `blavaan::standardizedPosterior()`. These values require *insight* 1.6.0
  or later. If the `"std.nox"` values equal the `"std.all"` values, you get
  one warning instead of one from *lavaan* for each draw. Older versions of
  *insight* give an error that asks you to update. Other values
  of `standardize` (except `FALSE` or `NULL`) return unstandardized parameters.
  With `verbose = TRUE`, they also give a warning.

* `model_parameters(..., bootstrap = TRUE)` no longer fails for `clmm` models
  from *ordinal*. Like other mixed models, it now returns only the fixed
  effects and says so in a message (#1056).

* `model_parameters()` no longer fails for models fitted with `stats::arima()`.

* `print()` and `print_md()` now show a user-supplied `caption` for models
  that have no default caption, such as models fitted with `lm()` (#749).

* With *insight* 1.6.0 or later, `caption = ""` in `print()` and
  `print_md()` now removes the "Fixed Effects" and "Random Effects" captions
  of mixed models (easystats/insight#930).

* `model_parameters(..., effects = "grouplevel")` now formats categorical
  random-slope labels consistently across all grouping levels.

* `standard_error()` and hence `model_parameters()` returned wrong (recycled)
  standard errors for models of class `glmmTMB` fitted with the new `ordinal()`
  family, because the thresholds are not part of the summary coefficient table.
  Standard errors are now taken from `insight::get_varcov()`, which returns
  them on the threshold scale via the delta method (requires *insight* > 1.5.4
  and *glmmTMB* >= 1.1.15).

* `format_parameters()` and `model_parameters()` now keep the names of terms
  with a colon inside a function call, such as `lag(log(emp), 1:2)` in *plm*
  models. Before, the colon split these terms like interactions. A term like
  `lag(log(x))` is also no longer formatted as a log-transformed term (#502).

# parameters 0.29.3

## Changes

* New `tinyplot()` method for `parameters_model` objects, which draws
  a forest plot of the coefficients using the `tinyplot` package (#1110).

* Logical variables are now properly formatted when pretty value labels are
  printed.

## Bug fixes

* The `effects` argument is now saved as an attribute of the returned
  parameters table, and printing uses it to recognize group-level estimates
  as random effects. Previously, when `effects = "grouplevel"` produced a
  single-valued `Effects` column that was removed before formatting, the
  estimates were printed under fixed-effects headers (#1098).

# parameters 0.29.2

## Changes

* `simulate_model()`, `simulate_parameters()` and `equivalence_test()` now work
  for `lavaan` objects.

* Added `format()` method for objects returned by `factor_analysis()` and
  `principal_components()`.

## Bug fixes

* Fixed issues with extracting wrong standard errors for model with frailty
  terms in `survival::coxph()`.

* Fixed issue where including a character variable in a model caused all other
  variable labels to be silently dropped from `model_parameters()` output
  (#1142).

* Fixed issue where on-the-fly factor conversions in the model formula (e.g.,
  `factor(cyl)`) produced `NA` in interaction labels when variable labels were
  set (#1135).

* Fixed issue where `include_reference = TRUE` had no effect for
  `pscl::zeroinfl()` and `pscl::hurdle()` models (#1130).

* Fixed issue with calculation of standard errors in `model_parameters()` when
  `vcov` was a function that errored when unsupported arguments were passed.

* Fixed issue in `print_html()` for `model_parameters()` with *lavaan* objects.

# parameters 0.29.1

## Changes

* `bootstrap_model()` for non-mixed models also gains a `cluster` argument for use
  if `parallel = "snow"`.

## Bug fixes

* The `vcov` argument in `model_parameters()` was ignored when `vcov` was of
  class `"dpoMatrix"` and did not return `TRUE` to `is.matrix()`.

* Fixed issue with `vcov` argument in `model_parameters()` for models of class
  `glmmTMB`.

* Fixed issue with printing study names in brms-meta-analysis models.

* Fixed failing example in CRAN checks.

# parameters 0.29.0

## Changes

* `standardize_parameters()` (and by extension `model_parameters()`) with any of
  the _post-hoc_ standardization methods no longer standardizes the
  `"(Intercept)"` parameter - instead setting it to `NA`.

* `standardize_parameters()` with any of the _post-hoc_ standardization methods
  sets all inferential statistics (z, p, etc...) for the `"(Intercept)"` and any
  other `NA` parameters to `NA`.

* `model_parameters()` now supports objects from the *lavaan.mi* package.

* Improved performance of `model_parameters()` for large `mgcv::gam()` models
  that include random effects when using the new `re_test` argument (e.g.,
  setting `re_test = FALSE` to skip expensive random-effect tests). Default
  behavior (with `re_test = TRUE`) is unchanged.

* `model_parameters()` for proportions-htests objects no longer hard-codes the
  estimate for the proportion in the underlying data frame. This is now done
  in the `format()` method.

* `model_parameters()` now supports htests objects from package *BSDA*.

* Output for other random effects covariance structures than "unstructured" for
  models from package *glmmTMB* has been revised, to provide a more useful output,
  which is also in line with the relevant information returned by `VarCorr()`.

## Bug fixes

* Fixed issue where wrong (non-robust) standard errors were calculated for
  `coxph` and `svycoxph` objects.

* Fixed issues with Tukey-p-value adjustment for *emmeans* objects.

* Fixed unintended removal of columns in `model_parameters()` for objects from
  package *marginaleffects*. This happened, when a variable in a model was named
  `Type`.

* Fixed issue in `model_parameters()` for `fisher.test()` with tables larger
  than 2x2.

# parameters 0.28.3

* fixed bug in `standardize_info(<fixest>)` that was preventing
  `standardise_parameters()` from working for `fixest` models.

* `equivalence_test()` gets methods for objects from the *modelbased* package.

* Improved support for objects from package *survey*.

* Added support for package *lcmm*.

* Added `ci_method` options `"kenward-roger"` and `"satterthwaite"` for models
  from package *glmmTMB*. Consequently, `se_kenward()`, `se_satterthwaite()`,
  `ci_kenward()`, `ci_satterthwaite()`, `p_value_kenward()` and
  `p_value_satterthwaite()` can now be used with `glmmTMB` models.

# parameters 0.28.2

## Bug fixes

* Updates tests to resolve issues with the latest version of the *fixest* package.

# parameters 0.28.1

## Changes

* Methods for *glmmTMB* objects (`ci()`, `model_parameters()`, `standard_error()`)
  now support the `vcov` argument to compute robust standard errors.

* `model_parameters()` for *marginaleffects* objects is now more robust in
  detecting Bayesian models.

* Modified code base to address changes in the *marginaleffects* package from
  version 0.29.0 onwards.

## Bug fixes

* Fixed issue with `equivalence_test()` for models of class `glmmTMB` with
  `beta_family()`.

* `exponentiate = TRUE` in `model_parameters()` did not exponentiate location
  and scale parameters for models from package *ordinal*.

# parameters 0.28.0

## Breaking Changes

* The experimental `print_table()` function was removed. The aim of this function
  was to test the implementation of the `tinytable` backend for printing. Now,
  `tinytable` is fully supported by `insight::export_table()` and thereby also
  by the various `print()` resp. `display()` methods for model parameters.

## Changes

* All `print_html()` methods get an `engine` argument, to either use the `gt`
  package or the `tinytable` package for printing HTML tables. Since `tinytable`
  not only produces HTML tables, but rather different formats depending on the
  environment, `print_html()` may also generate a markdown table. Thus, the
  generic `display()` method can be used, too, which has a `format` argument that
  also supports `"tt"` for `tinytable`.

* Improved support for *coxme* models in `model_parameters()`. Random effects
  and group level estimates are now returned as well.

## Bug fixes

* Fixed issue with models of class `selection` with multiple outcomes.

# parameters 0.27.0

## Breaking Changes

* The `standardize` argument in `factor_analysis()` now defaults to `FALSE`.

* The `rotation` argument in `factor_analysis()` now defaults to `"oblimin"`,
  because the former default of `"none"` rarely makes sense in the context of
  factor analysis. If you want to use no rotation, please set `rotation =
  "none"`.

* The `cor` argument in `n_factors()` was renamed into `correlation_matrix`. In
  `factor_analysis()`, the `cor` argument was completely removed to avoid naming
  collision with the `cor` argument of `psych::fa()`, which now users can pass
  the `cor` argument to `psych::fa()` when using `factor_analysis()`.

## Changes

* `factor_analysis()` gets a `.matrix` method, including a new argument `n_obs`
  (which can be a single value or a matrix of pairwise counts), to compute
  factor analysis for a correlation matrix or covariance matrix.

* New function `factor_scores()` to extract factor scores from EFA (`psych::fa()`
  or `factor_analysis()`).

* Added and/or improved print-methods for all functions around PCA, FA and Omega.

* Improved efficiency in `model_parameters()` for models from packages *brms*
  and *rstanarm*.

* `p_adjust` for `model_parameters()` gets a new options, `"sup-t"`, to calculate
  simultaneous confidence intervals.

## Bug fixes

* `bootstrap_model()` did not work for intercept-only models. This has been fixed.

* Fixed issue with printing labels as pretty names for models from package
  *pscl*, i.e. `print(model_parameters(model), pretty_names = "labels")` now
  works as expected.

# parameters 0.26.0

## Changes

* The `effects` argument in `model_parameters()` for classes `merMod`, `glmmTMB`,
  `brmsfit` and `stanreg` gets an additional `"grouplevel"` option, to return
  the group-level estimates for random effects.

* `model_parameters()` for Anova-objects gains a `p_adjust` argument, to apply
  p-adjustment where possible. Furthermore, for models from package *afex*, where
  p-adjustment was applied during model-fitting, the correct p-values are now
  returned (before, unadjusted p-values were returned in some cases).

* Revised code-base to address changes in latest *insight* update. Dealing with
  larger models (many parameters, many posterior samples) from packages *brms*
  and *rstanarm* is more efficient now. Furthermore, the options for the
  `effects` argument have a new behaviour. `"all"` only returns fixed effects
  and random effects variance components, but no longer the group level
  estimates. Use `effects = "full"` to return all parameters. This change is
  mainly to be more flexible and gain more efficiency for models with many
  parameters and / or many posterior draws.

* `model_parameters()` for Anova objects gains an `include_intercept` argument,
  to include intercepts in the Anova table, where possible.

# parameters 0.25.0

## Changes

* `model_parameters()` for objects from the *marginaleffects* packages now calls
  `bayestestR::describe_posterior()` to process Bayesian models. This offers
  more flexibility in summarizing the posterior draws from *marginaleffects*.

* `model_parameters()` now shows a more informative coefficient name for binomial
  models with probit-link.

* Argument `wb_component` now defaults to `FALSE`.

* Improved support and printing for tests from package *WRS2*.

## Bug fixes

* Fixed printing issue with `model_parameters()` for `htest` objects when
  printing into markdown or HTML format.

* Fixed printing issue with `model_parameters()` for mixed models when
  `include_reference = TRUE`.

# parameters 0.24.2

## Changes

* The `effects` argument in `model_parameters()` for classes `merMod`, `glmmTMB`,
  `brmsfit` and `stanreg` gets an additional `"random_total"` option, to return
  the overall coefficient for random effects (sum of fixed and random effects).

## Bug fixes

* Fixed issue in `model_parameters()` for objects from package *marginaleffects*
  where columns were renamed when their names equaled to certain reserved words.

# parameters 0.24.1

## Changes

* `model_parameters()` now supports objects of class `survfit`.

* `model_parameters()` now gives informative error messages for more model
  classes than before when the function fails to extract model parameters.

* Improved information for credible intervals and sampling method from output
  of `model_parameters()` for Bayesian models.

## Bug fixes

* Fixed issue with `model_parameters(<aovlist>, table_wide = TRUE)` with complex error structures ( #556 )

* Fixed issue when printing `model_parameters()` with models from `mgcv::gam()`.

* Fixed issues due to breaking changes in the latest release of the *datawizard*
  package.

* Fixed issue with wrong column-header in printed output of `model_parameters()`
  for `MASS::polr()` models with probit-link.

# parameters 0.24.0

## Breaking Changes

* The `robust` argument, which was deprecated for a long time, is now no longer
  supported. Please use `vcov` and `vcov_args` instead.

## Changes

* Added support for `coxph.panel` models.

* Added support for `anova()` from models of the *survey* package.

* Documentation was re-organized and clarified, and the index reduced by removing
  redundant class-documentation.

## Bug fixes

* Fixed bug in `p_value()` for objects of class `averaging`.

* Fixed bug when extracting 'pretty labels' for model parameters, which could
  fail when predictors were character vectors.

* Fixed bug with inaccurate standard errors for models from package *fixest*
  that used the `sunab()` function in the formula.

# parameters 0.23.0

## Breaking Changes

* Argument `summary` in `model_parameters()` is now deprecated. Please use
  `include_info` instead.

* Changed output style for the included additional information on model formula,
  sigma and R2 when printing model parameters. This information now also includes
  the RMSE.

## Changes

* Used more accurate analytic approach to calculate normal distributions for
  the SGPV in `equivalence_test()` and used in `p_significance()`.

* Added `p_direction()` methods for frequentist models. This is a convenient
  way to test the direction of the effect, which formerly was already (and still
  is) possible with `pd = TRUE` in `model_parameters()`.

* `p_function()`, `p_significance()` and `equivalence_test()` get a `vcov` and
  `vcov_args` argument, so that results can be based on robust standard errors
  and confidence intervals.

* `equivalence_test()` and `p_significance()` work with objects returned by
  `model_parameters()`.

* `pool_parameters()` now better deals with models with multiple components
  (e.g. zero-inflation or dispersion).

* Revision / enhancement of some documentation.

* Updated *glmmTMB* methods to work with the latest version of the package.

* Improved printing for `simulate_parameters()` for models from packages *mclogit*.

* `print()` for `compare_parameters()` now also puts factor levels into square
  brackets, like the `print()` method for `model_parameters()`.

* `include_reference` now only adds the reference category of factors to the
  parameters table when those factors have appropriate contrasts (treatment or
  SAS contrasts).

## Bug fixes

* Arguments like `digits` etc. were ignored in `model_parameters() for objects
  from the *marginaleffects* package.

# parameters 0.22.2

## New supported models

* Support for models `glm_weightit`, `multinom_weightit` and `ordinal_weightit`
  from package *WeightIt*.

## Changes

* Added `p_significance()` methods for frequentist models.

* Methods for `degrees_of_freedom()` have been removed. `degrees_of_freedom()`
  now calls `insight::get_df()`.

* `model_parameters()` for data frames and `draws` objects from package
  *posterior* also gets an `exponentiate` argument.

## Bug fixes

* Fixed issue with warning for spuriously high coefficients for Stan-models
  (non-Gaussian).

# parameters 0.22.1

## Breaking changes

* Revised calculation of the second generation p-value (SGPV) in `equivalence_test()`,
  which should now be more accurate related to the proportion of the interval
  that falls inside the ROPE. Formerly, the confidence interval was simply treated
  as uniformly distributed when calculating the SGPV, now the interval is assumed
  to be normally distributed.

## New supported models

* Support for `svy2lme` models from package *svylme*.

## Changes

* `standardize_parameters()` now also prettifies labels of factors.

## Bug fixes

* Fixed issue with `equivalence_test()` when ROPE range was not symmetrically
  centered around zero (e.g., `range = c(-99, 0.1)`).

* `model_parameters()` for `anova()` from mixed models now also includes the
  denominator degrees of freedom in the output (`df_error`).

* `print(..., pretty_names = "labels")` for tobit-models from package *AER* now
  include value labels, if available.

* Patch release, to ensure that performance runs with older version of datawizard
  on Mac OS X with R (old-release).

# parameters 0.22.0

## Breaking changes

* Deprecated arguments in `model_parameters()` for `htest`, `aov` and
  `BFBayesFactor` objects were removed.

* Argument `effectsize_type` is deprecated. Please use `es_type` now. This change
  was necessary to avoid conflicts with partial matching of argument names (here:
  `effects`).

## New supported models

* Support for objects from `stats::Box.test()`.

* Support for `glmgee` models from package *glmtoolbox*.

## Bug fix

* Fixed edge case in `predict()` for `factor_analysis()`.

* Fixed wrong ORCID in `DESCRIPTION`.

# parameters 0.21.7

## Changes

* Fixed issues related to latest release from _marginaleffects_.

## Bug fixes

* Fixes issue in `compare_parameters()` for models from package *blme*.

* Fixed conflict in `model_parameters()` when both `include_reference = TRUE` and
  `pretty_names = "labels"` were used. Now, pretty labels are correctly updated
  and preserved.

# parameters 0.21.6

## New supported models

* Support for models of class `serp` (*serp*).

## Changes

* `include_reference` can now directly be set to `TRUE` in `model_parameters()`
  and doesn't require a call to `print()` anymore.

* `compare_parameters()` gains a `include_reference` argument, to add the
  reference category of categorical predictors to the parameters table.

* `print_md()` for `compare_parameters()` now by default uses the *tinytable*
  package to create markdown tables. This allows better control for column
  heading spanning over multiple columns.

## Bug fixes

* Fixed issue with parameter names for `model_parameters()` and objects from
  package *epiR*.

* Fixed issue with `exponentiate = TRUE` for `model_parameters()` with models
  of class `clmm` (package *ordinal*), when model had no `component` column
  (e.g., no scale or location parameters were returned).

* `include_reference` now also works when factor were created "on-the-fly" inside
  the model formula (i.e. `y ~ as.factor(x)`).

# parameters 0.21.5

## Bug fixes

* Fixes CRAN check errors related to the changes in the latest update of
  *marginaleffects*.

# parameters 0.21.4

## Breaking changes

* The `exponentiate` argument of `model_parameters()` for
  `marginaleffects::predictions()` now defaults to `FALSE`, in line with all
  the other `model_parameters()` methods.

## Changes

* `model_parameters()` for models of package *survey* now gives informative
  messages when `bootstrap = TRUE` (which is currently not supported).

* `n_factors()` now also returns the explained variance for the number of
  factors as attributes.

* `model_parameters()` for objects of package *metafor* now warns when unsupported
  arguments (like `vcov`) are used.

* Improved documentation for `pool_parameters()`.

## Bug fixes

* `print(include_reference = TRUE)` for `model_parameters()` did not work when
  run inside a pipe-chain.

* Fixed issues with `format()` for objects returned by `compare_parameters()`
  that included mixed models.

# parameters 0.21.3

## Changes

* `principal_components()` and `factor_analysis()` now also work when argument
  `n = 1`.

* `print_md()` for `compare_parameters()` now gains more arguments, similar to
  the `print()` method.

* `bootstrap_parameters()` and `model_parameters()` now accept bootstrapped
  samples returned by `bootstrap_model()`.

* The `print()` method for `model_parameters()` now also yields a warning for
  models with logit-links when possible issues with (quasi) complete separation
  occur.

## Bug fixes

* Fixed issue in `print_html()` for objects from package _ggeffects_.

* Fixed issues for `nnet::multinom()` with wide-format response variables (using
  `cbind()`).

* Minor fixes for `print_html()` method for `model_parameters()`.

* Robust standard errors (argument `vcov`) now works for `plm` models.

# parameters 0.21.2

## Changes

* Minor improvements to factor analysis functions.

* The `ci_digits` argument of the `print()` method for `model_parameters()` now
  defaults to the same value of `digits`.

* `model_parameters()` for objects from package *marginaleffects*  now also
  accepts the `exponentiate` argument.

* The `print()`, `print_html()`, `print_md()` and `format()` methods for
  `model_parameters()` get an `include_reference` argument, to add the reference
  category of categorical predictors to the parameters table.

## Bug fixes

* Fixed issue with wrong calculation of test-statistic and p-values in
  `model_parameters()` for `fixest` models.

* Fixed issue with wrong column header for `glm` models with
  `family = binomial("identiy")`.

* Minor fixes for `dominance_analysis()`.

# parameters 0.21.1

## General

* Added support for models of class `nestedLogit` (*nestedLogit*).

## Changes to functions

* `model_parameters()` now also prints correct "pretty names" when predictors
  where converted to ordered factors inside formulas, e.g. `y ~ as.ordered(x)`.

* `model_parameters()` now prints a message when the `vcov` argument is provided
  and `ci_method` is explicitly set to `"profile"`. Else, when `vcov` is not
  `NULL` and `ci_method` is `NULL`, it defaults to `"wald"`, to return confidence
  intervals based on robust standard errors.

# parameters 0.21.0

## Breaking Changes

* It is no longer possible to calculate Satterthwaite-approximated degrees of
  freedom for mixed models from package *nlme*. This was based on the
  *lavaSearch2* package, which no longer seems to support models of class `lme`.

## Changes to functions

* Improved support for objects of class `mipo` for models with ordinal or
  categorical outcome.

# parameters 0.20.3

## General

* Added support for models of class `hglm` (*hglm*), `mblogit` (*mclogit*),
  `fixest_multi` (*fixest*), and `phylolm` / `phyloglm` (*phylolm*).

* `as.data.frame` methods for extracting posterior draws via `bootstrap_model()`
  have been retired. Instead, directly using `bootstrap_model()` is recommended.

## Changes to functions

* `equivalence_test()` gets a method for `ggeffects` objects from package
  *ggeffects*.

* `equivalence_test()` now prints the `SGPV` column instead of `% in ROPE`.
  This is because the former `% in ROPE` actually was equivalent to the second
  generation p-value (SGPV) and refers to the proportion of the _range_ of the
  confidence interval that is covered by the ROPE. However, `% in ROPE` did
  not refer to the probability mass of the underlying distribution of a confidence
  interval that was covered by the ROPE, hence the old column name was a bit
  misleading.

* Fixed issue in `model_parameters.ggeffects()` to address forthcoming changes
  in the _ggeffects_ package.

## Bug fixes

* When an invalid or not supported value for the `p_adjust` argument in
  `model_parameters()` is provided, the valid options were not shown in correct
  capital letters, where appropriate.

* Fixed bug in `cluster_analysis()` for `include_factors = TRUE`.

* Fixed warning in `model_parameters()` and `ci()` for models from package
  *glmmTMB* when `ci_method` was either `"profile"` or `"uniroot"`.

# parameters 0.20.2

## General

* Reduce unnecessary warnings.

* The deprecated argument `df_method` in `model_parameters()`was removed.

* Output from `model_parameters()` for objects returned by `manova()` and
  `car::Manova()` is now more consistent.

## Bug fix

* Fixed issues in tests for `mmrm` models.

* Fixed issue in `bootstrap_model()` for models of class `glmmTMB` with
  dispersion parameters.

* Fixed failing examples.

# parameters 0.20.1

## General

* Added support for models of class `flic` and `flac` (*logistf*), `mmrm` (*mmrm*).

## Changes

* `model_parameters()` now includes a `Group` column for `stanreg` or `brmsfit`
  models with random effects.

* The `print()` method for `model_parameters()` now uses the same pattern to
  print random effect variances for Bayesian models as for frequentist models.

## Bug fix

* Fixed issue with the `print()` method for `compare_parameters()`, which
  duplicated random effects parameters rows in some edge cases.

* Fixed issue with the `print()` method for `compare_parameters()`, which
  didn't work properly when `ci=NULL`.

# parameters 0.20.0

## Breaking

* The deprecated argument `df_method` in `model_parameters()` is now defunct
  and throws an error when used.

* The deprecated functions `ci_robust()`, `p_robust()` and `standard_error_robust`
  have been removed. These were superseded by the `vcov` argument in `ci()`,
  `p_value()`, and `standard_error()`, respectively.

* The `style` argument in `compare_parameters()` was renamed into `select`.

## New functions

* `p_function()`, to print and plot p-values and compatibility (confidence)
  intervals for statistical models, at different levels. This allows to see
  which estimates are most compatible with the model at various compatibility
  levels.

* `p_calibrate()`, to compute calibrated p-values.

## Changes

* `model_parameters()` and `compare_parameters()` now use the unicode character
  for the multiplication-sign as interaction mark (i.e. `\u00d7`). Use
  `options(parameters_interaction = <value>)` or the argument `interaction_mark`
  to use a different character as interaction mark.

* The `select` argument in `compare_parameters()`, which is used to control the
  table column elements, now supports an experimental glue-like syntax.
  See this vignette _Printing Model Parameters_. Furthermore, the `select`
  argument can also be used in the `print()` method for `model_parameters()`.

* `print_html()` gets a `font_size` and `line_padding` argument to tweak the
  appearance of HTML tables. Furthermore, arguments `select` and `column_labels`
  are new, to customize the column layout of tables. See examples in `?display`.

* Consolidation of vignettes on standardization of model parameters.

* Minor speed improvements.

## Bug fix

* `model_parameters().BFBayesFactor` no longer drops the `BF` column if the
  Bayes factor is `NA`.

* The `print()` and `display()` methods for `model_parameters()` from Bayesian
  models now pass the `...` to `insight::format_table()`, allowing extra
  arguments to be recognized.

* Fixed footer message regarding the approximation method for CU and p-values
  for mixed models.

* Fixed issues in the `print()` method for `compare_parameters()` with mixed
  models, when some models contained within-between components (see
  `wb_component`) and others did not.

# parameters 0.19.0

## Breaking

* Arguments that calculate effectsize in `model_parameters()` for `htest`,
  Anova objects and objects of class `BFBayesFactor` were revised. Instead of
  single arguments for the different effectsizes, there is now one argument,
  `effectsize_type`. The reason behind this change is that meanwhile many
  new type of effectsizes have been added to the _effectsize_ package, and
  the generic argument allows to make use of those effect sizes.

* The attribute name in PCA / EFA has been changed from `data_set` to `dataset`.

* The minimum needed R version has been bumped to `3.6`.

* Removed deprecated argument `parameters` from `model_parameters()`.

* `standard_error_robust()`, `ci_robust()` and `p_value_robust()` are now
  deprecated and superseded by the `vcov` and `vcov_args` arguments in the
  related methods `standard_error()`, `ci()` and `p_value()`, respectively.

* Following functions were moved from package *parameters* to *performance*:
  `check_sphericity_bartlett()`, `check_kmo()`, `check_factorstructure()` and
  `check_clusterstructure()`.

## Changes to functions

* Added `sparse` option to `principal_components()` for sparse PCA.

* The `pretty_names` argument from the `print()` method can now also be
  `"labels"`, which will then use variable and value labels (if data is
  labelled) as pretty names. If no labels were found, default pretty names
  are used.

* `bootstrap_model()` for models of class `glmmTMB` and `merMod` gains a
  `cluster` argument to specify optional clusters when the `parallel`
  option is set to `"snow"`.

* P-value adjustment (argument `p_adjust` in `model_parameters()`) is now
  performed after potential parameters were removed (using `keep` or `drop`),
  so adjusted p-values is only applied to the parameters of interest.

* Robust standard errors are now supported for `fixest` models with the `vcov`
  argument.

* `print()` for `model_parameters()` gains a `footer` argument, which can be
  used to suppress the footer in the output. Further more, if `footer = ""`
  or `footer = FALSE` in `print_md()`, no footer is printed.

* `simulate_model()` and `simulate_parameters()` now pass `...` to
  `insight::get_varcov()`, to allow simulated draws to be based on
  heteroscedasticity consistent variance covariance matrices.

* The `print()` method for `compare_parameters()` was improved for models with
  multiple components (e.g., mixed models with fixed and random effects, or
  models with count- and zero-inflation parts). For these models,
  `compare_parameters(effects = "all", component = "all")` prints more nicely.

## Bug fixes

* Fix erroneous warning for *p*-value adjustments when the differences between
  original and adjusted *p*-values were very small.

# parameters 0.18.2

## New functions

* New function `dominance_analysis()`, to compute dominance analysis
  statistics and designations.

## Changes to functions

* Argument `ci_random` in `model_parameters()` defaults to `NULL`. It uses a
  heuristic to determine if random effects confidence intervals are likely to
  take a long time to compute, and automatically includes or excludes those
  confidence intervals. Set `ci_random` to `TRUE` or `FALSE` to explicitly
  calculate or omit confidence intervals for random effects.

## Bug fixes

* Fix issues in `pool_parameters()` for certain models with special components
  (like `MASS::polr()`), that failed when argument `component` was set to
  `"conditional"` (the default).

* Fix issues in `model_parameters()` for multiple imputation models from
  package *Hmisc*.

# parameters 0.18.1

## General

* It is now possible to hide messages about CI method below tables by specifying
  `options("parameters_cimethod" = FALSE)` (#722). By default, these messages
  are displayed.

* `model_parameters()` now supports objects from package _marginaleffects_ and
  objects returned by `car::linearHypothesis()`.

* Added `predict()` method to `cluster_meta` objects.

* Reorganization of docs for `model_parameters()`.

## Changes to functions

* `model_parameters()` now also includes standard errors and confidence
  intervals for slope-slope-correlations of random effects variances.

* `model_parameters()` for mixed models gains a `ci_random` argument, to toggle
  whether confidence intervals for random effects parameters should also be
  computed. Set to `FALSE` if calculation of confidence intervals for random
  effects parameters takes too long.

* `ci()` for *glmmTMB* models with `method = "profile"` is now more robust.

## Bug fixes

* Fixed issue with *glmmTMB* models when calculating confidence
  intervals for random effects failed due to singular fits.

* `display()` now correctly includes custom text and additional information
  in the footer (#722).

* Fixed issue with argument `column_names` in `compare_parameters()` when
  strings contained characters that needed to be escaped for regular expressions.

* Fixed issues with unknown arguments in `model_parameters()` for *lavaan* models
  when `standardize = TRUE`.

# parameters 0.18.0

## Breaking Changes

* `model_parameters()` now no longer treats data frame inputs as posterior samples.
  Rather, for data frames, now `NULL` is returned. If you want to treat a data
  frame as posterior samples, set the new argument `as_draws = TRUE`.

## New functions

* `sort_parameters()` to sort model parameters by coefficient values.

* `standardize_parameters()`, `standardize_info()` and `standardise_posteriors()`
  to standardize model parameters.

## Changes to functions

### `model_parameters()`

* `model_parameters()` for mixed models from package *lme4* now also reports
  confidence intervals for random effect variances by default. Formerly, CIs
  were only included when `ci_method` was `"profile"` or `"boot"`. The
  *merDeriv* package is required for this feature.

* `model_parameters()` for `htest` objects now also supports models from
  `var.test()`.

* Improved support for `anova.rms` models in `model_parameters()`.

* `model_parameters()` now supports `draws` objects from package *posterior*
  and `deltaMethods` objects from package *car*.

* `model_parameters()` now checks arguments and informs the user if specific
  given arguments are not supported for that model class (e.g., `"vcov"` is
  currently not supported for models of class *glmmTMB*).

## Bug fixes

* The `vcov` argument, used for computing robust standard errors, did not
  calculate the correct p-values and confidence intervals for models of class
  `lme`.

* `pool_parameters()` did not save all relevant model information as attributes.

* `model_parameters()` for models from package *glmmTMB* did not work when
  `exponentiate = TRUE` and model contained a dispersion parameter that was
  different than sigma. Furthermore, exponentiating falsely exponentiated the
  dispersion parameter.

# parameters 0.17.0

## General

* Added options to set defaults for different arguments. Currently supported:
  - `options("parameters_summary" = TRUE/FALSE)`, which sets the default value
    for the `summary` argument in `model_parameters()` for non-mixed models.
  - `options("parameters_mixed_summary" = TRUE/FALSE)`, which sets the default
    value for the `summary` argument in `model_parameters()` for mixed models.

* Minor improvements for `print()` methods.

* Robust uncertainty estimates:
  - The `vcov_estimation`, `vcov_type`, and `robust` arguments are deprecated in
    these functions: `model_parameters()`, `parameters()`, `standard_error()`,
    `p_value()`, and `ci()`. They are replaced by the `vcov` and `vcov_args`
    arguments.
  - The `standard_error_robust()` and `p_value_robust()` functions are superseded
    by the `vcov` and `vcov_args` arguments of the `standard_error()` and
    `p_value()` functions.
  - Vignette: https://easystats.github.io/parameters/articles/model_parameters_robust.html

## Bug fixes

* Fixed minor issues and edge cases in `n_clusters()` and related cluster
  functions.

* Fixed issue in `p_value()` that returned wrong p-values for `fixest::feols()`.

# parameters 0.16.0

## General

* Improved speed performance for `model_parameters()`, in particular for glm's
  and mixed models where random effect variances were calculated.

* Added more options for printing `model_parameters()`. See also revised vignette:
  https://easystats.github.io/parameters/articles/model_parameters_print.html

## Changes to functions

### `model_parameters()`

* `model_parameters()` for mixed models gains an `include_sigma` argument. If
  `TRUE`, adds the residual variance, computed from the random effects variances,
  as an attribute to the returned data frame. Including sigma was the default
  behaviour, but now defaults to `FALSE` and is only included when
  `include_sigma = TRUE`, because the calculation was very time consuming.

* `model_parameters()` for `merMod` models now also computes CIs for the random
  SD parameters when `ci_method="boot"` (previously, this was only possible when
  `ci_method` was `"profile"`).

* `model_parameters()` for `glmmTMB` models now computes CIs for the random SD
  parameters. Note that these are based on a Wald-z-distribution.

* Similar to `model_parameters.htest()`, the `model_parameters.BFBayesFactor()`
  method gains `cohens_d` and `cramers_v` arguments to control if you need to
  add frequentist effect size estimates to the returned summary data frame.
  Previously, this was done by default.

* Column name for coefficients from *emmeans* objects are now more specific.

* `model_prameters()` for `MixMod` objects (package *GLMMadaptive*) gains a
  `robust` argument, to compute robust standard errors.

## Bug fixes

* Fixed bug with `ci()` for class `merMod` when `method="boot"`.

* Fixed issue with correct association of components for ordinal models of
  classes `clm` and `clm2`.

* Fixed issues in `random_parameters()` and  `model_parameters()` for mixed
  models without random intercept.

* Confidence intervals for random parameters in `model_parameters()` failed for
  (some?) `glmer` models.

* Fix issue with default `ci_type` in `compare_parameters()` for Bayesian models.

# parameters 0.15.0

## Breaking changes

* Following functions were moved to the new *datawizard* package and are now
  re-exported from *parameters* package:

  - `center()`

  - `convert_data_to_numeric()`

  - `data_partition()`

  - `demean()` (and its aliases `degroup()` and `detrend()`)

  - `kurtosis()`

  - `rescale_weights()`

  - `skewness()`

  - `smoothness()`

Note that these functions will be removed in the next release of *parameters*
package and they are currently being re-exported only as a convenience for the
package developers. This release should provide them with time to make the
necessary changes before this breaking change is implemented.

* Following functions were moved to the *performance* package:

  - `check_heterogeneity()`

  - `check_multimodal()`

## General

* The handling to approximate the degrees of freedom in `model_parameters()`,
  `ci()` and `p_value()` was revised and should now be more consistent. Some
  bugs related to the previous computation of confidence intervals and p-values
  have been fixed. Now it is possible to change the method to approximate
  degrees of freedom for CIs and p-values using the `ci_method`, resp. `method`
  argument. This change has been documented in detail in `?model_parameters`,
  and online here:
  https://easystats.github.io/parameters/reference/model_parameters.html

* Minor changes to `print()` for *glmmTMB* with dispersion parameter.

* Added vignette on printing options for model parameters.

## Changes to functions

### `model_parameters()`

* The `df_method` argument in `model_parameters()` is deprecated. Please use
  `ci_method` now.

* `model_parameters()` with `standardize = "refit"` now returns random effects
  from the standardized model.

* `model_parameters()` and `ci()` for `lmerMod` models gain a `"residuals"`
  option for the `ci_method` (resp. `method`) argument, to explicitly calculate
  confidence intervals based on the residual degrees of freedom, when present.

* `model_parameters()` supports following new objects: `trimcibt`, `wmcpAKP`,
  `dep.effect` (in *WRS2* package), `systemfit`

* `model_parameters()` gains a new argument `table_wide` for ANOVA tables. This
  can be helpful for users who may wish to report ANOVA table in wide format
  (i.e., with numerator and denominator degrees of freedom on the same row).

* `model_parameters()` gains two new arguments, `keep` and `drop`. `keep` is the
  new names for the former `parameters` argument and can be used to filter
  parameters. While `keep` selects those parameters whose names match the
  regular expression pattern defined in `keep`, `drop` is the counterpart and
  excludes matching parameter names.

* When `model_parameters()` is called with `verbose = TRUE`, and `ci_method` is
  not the default value, the printed output includes a message indicating which
  approximation-method for degrees of freedom was used.

* `model_parameters()` for mixed models with `ci_method = "profile` computes
  (profiled) confidence intervals for both fixed and random effects. Thus,
  `ci_method = "profile` allows to add confidence intervals to the random effect
  variances.

* `model_parameters()` should longer fail for supported model classes when
  robust standard errors are not available.

### Other functions

* `n_factors()` the methods based on fit indices have been fixed and can be
  included separately (`package = "fit"`). Also added a `n_max` argument to crop
  the output.

* `compare_parameters()` now also accepts a list of model objects.

* `describe_distribution()` gets `verbose` argument to toggle warnings and
  messages.

* `format_parameters()` removes dots and underscores from parameter names, to
  make these more "human readable".

* The experimental calculation of p-values in `equivalence_test()` was replaced
  by a proper calculation p-values. The argument `p_value` was removed and
  p-values are now always included.

* Minor improvements to `print()`, `print_html()` and `print_md()`.

## Bug fixes

* The random effects returned by `model_parameters()` mistakenly displayed the
  residuals standard deviation as square-root of the residual SD.

* Fixed issue with `model_parameters()` for *brmsfit* objects that model
  standard errors (i.e. for meta-analysis).

* Fixed issue in `model_parameters` for `lmerMod` models that, by default,
  returned residual degrees of freedom in the statistic column, but confidence
  intervals were based on `Inf` degrees of freedom instead.

* Fixed issue in `ci_satterthwaite()`, which used `Inf` degrees of freedom
  instead of the Satterthwaite approximation.

* Fixed issue in `model_parameters.mlm()` when model contained interaction
  terms.

* Fixed issue in `model_parameters.rma()` when model contained interaction
  terms.

* Fixed sign error for `model_parameters.htest()` for objects created with
  `t.test.formula()` (issue #552)

* Fixed issue when computing random effect variances in `model_parameters()` for
  mixed models with categorical random slopes.

# parameters 0.14.0

## Breaking changes

* `check_sphericity()` has been renamed into `check_sphericity_bartlett()`.

* Removed deprecated arguments.

* `model_parameters()` for bootstrapped samples used in *emmeans* now treats the
  bootstrap samples as samples from posterior distributions (Bayesian models).

## New supported model classes

* `SemiParBIV` (*GJRM*), `selection` (*sampleSelection*), `htest` from the
  *survey* package, `pgmm` (*plm*).

## General

* Performance improvements for models from package *survey*.

## New functions

* Added a `summary()` method for `model_parameters()`, which is a convenient
  shortcut for `print(..., select = "minimal")`.

## Changes to functions

### `model_parameters()`

* `model_parameters()` gains a `parameters` argument, which takes a regular
  expression as string, to select specific parameters from the returned data
  frame.

* `print()` for `model_parameters()` and `compare_parameters()` gains a `groups`
  argument, to group parameters in the output. Furthermore, `groups` can be used
  directly as argument in `model_parameters()` and `compare_parameters()` and
  will be passed to the `print()` method.

* `model_parameters()` for ANOVAs now saves the type as attribute and prints
  this information as footer in the output as well.

* `model_parameters()` for *htest*-objects now saves the alternative hypothesis
  as attribute and prints this information as footer in the output as well.

* `model_parameters()` passes arguments `type`, `parallel` and `n_cpus` down to
  `bootstrap_model()` when `bootstrap = TRUE`.

### other

* `bootstrap_models()` for *merMod* and *glmmTMB* objects gains further
  arguments to set the type of bootstrapping and to allow parallel computing.

* `bootstrap_parameters()` gains the `ci_method` type `"bci"`, to compute
  bias-corrected and accelerated bootstrapped intervals.

* `ci()` for `svyglm` gains a `method` argument.

## Bug fixes

* Fixed issue in `model_parameters()` for *emmGrid* objects with Bayesian
  models.

* Arguments `digits`, `ci_digits` and `p_digits` were ignored for `print()` and
  only worked when used in the call to `model_parameters()` directly.

# parameters 0.13.0

## General

* Revised and improved the `print()` method for `model_parameters()`.

## New supported model classes

* `blrm` (*rmsb*), `AKP`, `med1way`, `robtab` (*WRS2*), `epi.2by2` (*epiR*),
  `mjoint` (*joineRML*), `mhurdle` (*mhurdle*), `sarlm` (*spatialreg*),
  `model_fit` (*tidymodels*), `BGGM` (*BGGM*), `mvord` (*mvord*)

## Changes to functions

### `model_parameters()`

* `model_parameters()` for `blavaan` models is now fully treated as Bayesian
  model and thus relies on the functions from *bayestestR* (i.e. ROPE, Rhat or
  ESS are reported) .

* The `effects`-argument from `model_parameters()` for mixed models was revised
  and now shows the random effects variances by default (same functionality as
  `random_parameters()`, but mimicking the behaviour from
  `broom.mixed::tidy()`). When the `group_level` argument is set to `TRUE`, the
  conditional modes (BLUPs) of the random effects are shown.

* `model_parameters()` for mixed models now returns an `Effects` column even
  when there is just one type of "effects", to mimic the behaviour from
  `broom.mixed::tidy()`. In conjunction with `standardize_names()` users can get
  the same column names as in `tidy()` for `model_parameters()` objects.

* `model_parameters()` for t-tests now uses the group values as column names.

* `print()` for `model_parameters()` gains a `zap_small` argument, to avoid
  scientific notation for very small numbers. Instead, `zap_small` forces to
  round to the specified number of digits.

* To be internally consistent, the degrees of freedom column for `lqm(m)` and
  `cgam(m)` objects (with *t*-statistic) is called `df_error`.

* `model_parameters()` gains a `summary` argument to add summary information
  about the model to printed outputs.

* Minor improvements for models from *quantreg*.

* `model_parameters` supports rank-biserial, rank epsilon-squared, and Kendall's
  *W* as effect size measures for `wilcox.test()`, `kruskal.test`, and
  `friedman.test`, respectively.

### Other functions

* `describe_distribution()` gets a `quartiles` argument to include 25th and 75th
  quartiles of a variable.

## Bug fixes

* Fixed issue with non-initialized argument `style` in `display()` for
  `compare_parameters()`.

* Make `print()` for `compare_parameters()` work with objects that have "simple"
  column names for confidence intervals with missing CI-level (i.e. when column
  is named `"CI"` instead of, say, `"95% CI"`).

* Fixed issue with `p_adjust` in `model_parameters()`, which did not work for
  adjustment-methods `"BY"` and `"BH"`.

* Fixed issue with `show_sigma` in `print()` for `model_parameters()`.

* Fixed issue in `model_parameters()` with incorrect order of degrees of
  freedom.

# parameters 0.12.0

## General

* Roll-back R dependency to R >= 3.4.

* Bootstrapped estimates (from `bootstrap_model()` or `bootstrap_parameters()`)
  can be passed to `emmeans` to obtain bootstrapped estimates, contrasts, simple
  slopes (etc) and their CIs.

  * These can then be passed to `model_parameters()` and related functions to
    obtain standard errors, p-values, etc.

## Breaking changes

* `model_parameters()` now always returns the confidence level for as additional
  `CI` column.

* The `rule` argument in `equivalenct_test()` defaults to `"classic"`.

## New supported model classes

* `crr` (*cmprsk*), `leveneTest()` (*car*), `varest` (*vars*), `ergm` (*ergm*),
  `btergm` (*btergm*), `Rchoice` (*Rchoice*), `garch` (*tseries*)

## New functions

* `compare_parameters()` (and its alias `compare_models()`) to show / print
  parameters of multiple models in one table.

## Changes to functions

* Estimation of bootstrapped *p*-values has been re-written to be more
  accurate.

* `model_parameters()` for mixed models gains an `effects`-argument, to return
  fixed, random or both fixed and random effects parameters.

* Revised printing for `model_parameters()` for *metafor* models.

* `model_parameters()` for *metafor* models now recognized confidence levels
  specified in the function call (via argument `level`).

* Improved support for effect sizes in `model_parameters()` from *anova*
  objects.

## Bug fixes

* Fixed edge case when formatting parameters from polynomial terms with many
  degrees.

* Fixed issue with random sampling and dropped factor levels in
  `bootstrap_model()`.
