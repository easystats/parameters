# Model Parameters for Multiply Imputed Repeated Analyses

## Model Parameters from `mira` objects

[`model_parameters()`](https://easystats.github.io/parameters/reference/model_parameters.md)
can be used in combination with the *mice* package to deal with missing
data, in particular to summaries regression models used with multiple
imputed datasets. It computes pooled summaries of multiple imputed
repeated regression analyses, i.e. of objects of class `mira`. Thus,
[`model_parameters()`](https://easystats.github.io/parameters/reference/model_parameters.md)
for `mira`-objects is comparable to the
[`pool()`](https://amices.org/mice/reference/pool.html)-function from
*mice*, but only focuses on the final summary of parameters and does not
include the diagnostic statistic per estimate.

\
[`library`](https://rdrr.io/r/base/library.html)`(`[`mice`](https://github.com/amices/mice)`)`\
[`library`](https://rdrr.io/r/base/library.html)`(`[`parameters`](https://easystats.github.io/parameters/)`)`\
\
[`data`](https://rdrr.io/r/utils/data.html)`(``"nhanes2"``)`\
`imp`` ``<-`` `[`mice`](https://amices.org/mice/reference/mice.html)`(``nhanes2``, printFlag ``=`` ``FALSE``)`\
`fit`` ``<-`` `[`with`](https://rdrr.io/r/base/with.html)`(``data ``=`` ``imp``, exp ``=`` `[`lm`](https://rdrr.io/r/stats/lm.html)`(``bmi`` ``~`` ``age`` ``+`` ``hyp`` ``+`` ``chl``)``)`\
\
[`model_parameters`](https://easystats.github.io/parameters/reference/model_parameters.md)`(``fit``)`

    #> # Fixed Effects
    #> 
    #> Parameter   | Coefficient |   SE |          95% CI | Statistic |    df |      p
    #> -------------------------------------------------------------------------------
    #> (Intercept) |       18.69 | 3.57 | [ 11.00, 26.39] |      5.24 | 13.23 | < .001
    #> age40-59    |       -4.92 | 2.22 | [-10.46,  0.62] |     -2.21 |  5.59 | 0.072 
    #> age60-99    |       -6.97 | 2.17 | [-11.80, -2.13] |     -3.20 | 10.17 | 0.009 
    #> hypyes      |        2.01 | 1.91 | [ -2.15,  6.17] |      1.05 | 12.28 | 0.313 
    #> chl         |        0.05 | 0.02 | [  0.01,  0.10] |      2.80 | 14.04 | 0.014

Not all packages work with `with.mids()` from package *mice*. Thus, for
some modeling packages, it’s not possible to perform multiply imputed
repeated analyses, i.e. you cannot work with imputed data for such
models. We give an example for the *GLMMadaptive* package here.

First, we generate a dataset with missing values. We take the data
`cbpp` from *lme4* and randomly assign some missing values into one of
the predictors. Then we impute the data, using
[`mice()`](https://amices.org/mice/reference/mice.html) from package
*mice*.

\
[`library`](https://rdrr.io/r/base/library.html)`(`[`lme4`](https://github.com/lme4/lme4/)`)`\
[`library`](https://rdrr.io/r/base/library.html)`(`[`GLMMadaptive`](https://github.com/drizopoulos/GLMMadaptive)`)`\
\
[`data`](https://rdrr.io/r/utils/data.html)`(``cbpp``)`\
`cbpp``$``period``[`[`sample`](https://rdrr.io/r/base/sample.html)`(`[`seq_len`](https://rdrr.io/r/base/seq.html)`(`[`nrow`](https://rdrr.io/r/base/nrow.html)`(``cbpp``)``)``, size ``=`` ``10``)``]`` ``<-`` ``NA`\
\
`imputed_data`` ``<-`` `[`mice`](https://amices.org/mice/reference/mice.html)`(``cbpp``, printFlag ``=`` ``FALSE``)`

Using `with` to compute multiple regression analyses for each imputed
dataset fails.

\
`fit`` ``<-`` `[`with`](https://rdrr.io/r/base/with.html)`(``data ``=`` ``imputed_data``, expr ``=`` ``GLMMadaptive``::`[`mixed_model`](https://rdrr.io/pkg/GLMMadaptive/man/mixed_model.html)`(`\
`  `[`cbind`](https://amices.org/mice/reference/cbind.html)`(``incidence``, ``size`` ``-`` ``incidence``)`` ``~`` ``period``,`\
`  random ``=`` ``~`` ``1`` ``|`` ``herd``,`\
`  family ``=`` ``binomial`\
`)``)`\
`# > Error in as.data.frame(data) :`\
`# >   argument "data" is missing, with no default`

However, we can use a workaround by using
[`pool_parameters()`](https://easystats.github.io/parameters/reference/pool_parameters.md),
which works on a list of model objects. So whenever a model-object is
not yet supported by
[`mice::with()`](https://amices.org/mice/reference/with.mids.html), you
can instead fit multiple models to the imputed datasets and pool all
parameters with
[`pool_parameters()`](https://easystats.github.io/parameters/reference/pool_parameters.md):

The steps would be:

1.  Calculate the regression models for each imputed dataset manually
    (either by using
    [`complete()`](https://tidyr.tidyverse.org/reference/complete.html)
    from package *mice* to get the imputed datasets, or by accessing the
    datasets directly from the `mids` object)

2.  Save all model objects in a list.

3.  Pass the list to
    [`pool_parameters()`](https://easystats.github.io/parameters/reference/pool_parameters.md).

\
`models`` ``<-`` `[`lapply`](https://rdrr.io/r/base/lapply.html)`(``1``:``imputed_data``$``m``, ``function``(``i``)`` ``{`\
`  `[`mixed_model`](https://rdrr.io/pkg/GLMMadaptive/man/mixed_model.html)`(`\
`    `[`cbind`](https://amices.org/mice/reference/cbind.html)`(``incidence``, ``size`` ``-`` ``incidence``)`` ``~`` ``period``,`\
`    random ``=`` ``~`` ``1`` ``|`` ``herd``,`\
`    data ``=`` `[`complete`](https://tidyr.tidyverse.org/reference/complete.html)`(``imputed_data``, action ``=`` ``i``)``,`\
`    family ``=`` ``binomial`\
`  ``)`\
`}``)`\
[`pool_parameters`](https://easystats.github.io/parameters/reference/pool_parameters.md)`(``models``)`

    #> # Fixed Effects
    #> 
    #> Parameter   | Log-Odds |   SE |         95% CI | Statistic |      p
    #> -------------------------------------------------------------------
    #> (Intercept) |    -1.39 | 0.25 | [-1.88, -0.91] |     -5.64 | < .001
    #> period [2]  |    -0.89 | 0.31 | [-1.50, -0.27] |     -2.84 | 0.005 
    #> period [3]  |    -1.05 | 0.34 | [-1.72, -0.38] |     -3.08 | 0.002 
    #> period [4]  |    -1.46 | 0.59 | [-2.61, -0.30] |     -2.47 | 0.013

For comparison and to show that the results from `mice:pool()` and
[`pool_parameters()`](https://easystats.github.io/parameters/reference/pool_parameters.md)
are identical, we take an example that also works with the *mice*
package:

\
[`library`](https://rdrr.io/r/base/library.html)`(`[`mice`](https://github.com/amices/mice)`)`\
[`library`](https://rdrr.io/r/base/library.html)`(`[`parameters`](https://easystats.github.io/parameters/)`)`\
\
[`data`](https://rdrr.io/r/utils/data.html)`(``"nhanes2"``)`\
`imp`` ``<-`` `[`mice`](https://amices.org/mice/reference/mice.html)`(``nhanes2``, printFlag ``=`` ``FALSE``)`\
\
`# approach when model is supported by "mice"`\
`fit`` ``<-`` `[`with`](https://rdrr.io/r/base/with.html)`(``data ``=`` ``imp``, exp ``=`` `[`lm`](https://rdrr.io/r/stats/lm.html)`(``bmi`` ``~`` ``age`` ``+`` ``hyp`` ``+`` ``chl``)``)`\
[`summary`](https://rdrr.io/r/base/summary.html)`(`[`pool`](https://amices.org/mice/reference/pool.html)`(``fit``)``)`

    #>          term estimate std.error statistic   df p.value
    #> 1 (Intercept)   18.938      3.76      5.04 14.7 0.00016
    #> 2    age40-59   -5.475      2.94     -1.86  3.8 0.13945
    #> 3    age60-99   -7.089      2.37     -2.99  9.5 0.01437
    #> 4      hypyes    1.766      2.09      0.84  9.2 0.41952
    #> 5         chl    0.054      0.02      2.76 16.3 0.01378

\
`# approach when model is *not* supported by "mice"`\
`models`` ``<-`` `[`lapply`](https://rdrr.io/r/base/lapply.html)`(``1``:``5``, ``function``(``i``)`` ``{`\
`  `[`lm`](https://rdrr.io/r/stats/lm.html)`(``bmi`` ``~`` ``age`` ``+`` ``hyp`` ``+`` ``chl``, data ``=`` `[`complete`](https://tidyr.tidyverse.org/reference/complete.html)`(``imp``, action ``=`` ``i``)``)`\
`}``)`\
[`pool_parameters`](https://easystats.github.io/parameters/reference/pool_parameters.md)`(``models``)`

    #> # Fixed Effects
    #> 
    #> Parameter   | Coefficient |   SE |          95% CI | Statistic |    df |      p
    #> -------------------------------------------------------------------------------
    #> (Intercept) |       18.94 | 3.76 | [ 10.91, 26.97] |      5.04 | 14.68 | < .001
    #> age [40-59] |       -5.47 | 2.94 | [-13.79,  2.85] |     -1.86 |  3.81 | 0.139 
    #> age [60-99] |       -7.09 | 2.37 | [-12.41, -1.77] |     -2.99 |  9.46 | 0.014 
    #> hyp [yes]   |        1.77 | 2.09 | [ -2.95,  6.48] |      0.84 |  9.22 | 0.420 
    #> chl         |        0.05 | 0.02 | [  0.01,  0.10] |      2.76 | 16.35 | 0.014

## Model Parameters from `mipo` objects

It is also possible to compute summaries of pooled objects of class
`mipo`.

\
[`data`](https://rdrr.io/r/utils/data.html)`(``"nhanes2"``)`\
`imp`` ``<-`` `[`mice`](https://amices.org/mice/reference/mice.html)`(``nhanes2``, printFlag ``=`` ``FALSE``)`\
`fit`` ``<-`` `[`with`](https://rdrr.io/r/base/with.html)`(``data ``=`` ``imp``, exp ``=`` `[`lm`](https://rdrr.io/r/stats/lm.html)`(``bmi`` ``~`` ``age`` ``+`` ``hyp`` ``+`` ``chl``)``)`\
`pooled`` ``<-`` `[`pool`](https://amices.org/mice/reference/pool.html)`(``fit``)`\
\
[`model_parameters`](https://easystats.github.io/parameters/reference/model_parameters.md)`(``pooled``)`

    #> # Fixed Effects
    #> 
    #> Parameter   | Coefficient |   SE |          95% CI |     t |   df |     p
    #> -------------------------------------------------------------------------
    #> (Intercept) |       17.73 | 4.35 | [  7.91, 27.54] |  4.07 | 9.19 | 0.003
    #> age [40-59] |       -4.16 | 2.41 | [ -9.79,  1.46] | -1.73 | 7.53 | 0.125
    #> age [60-99] |       -6.04 | 2.94 | [-13.35,  1.27] | -2.05 | 5.63 | 0.089
    #> hyp [yes]   |        0.98 | 2.88 | [ -6.51,  8.47] |  0.34 | 4.79 | 0.748
    #> chl         |        0.06 | 0.03 | [ -0.00,  0.12] |  2.22 | 6.69 | 0.064
