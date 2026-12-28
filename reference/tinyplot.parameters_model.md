# Forest plot of model parameters using `tinyplot`

Draws a forest plot (coefficients as points, confidence intervals as
ranges) from a `parameters_model` object, using the lightweight
base-graphics package `tinyplot` instead of `ggplot2` (via the `see`
package). The method is registered for
[`tinyplot::tinyplot()`](https://grantmcdermott.com/tinyplot/man/tinyplot.html)
and its shorthand alias
[`tinyplot::plt()`](https://grantmcdermott.com/tinyplot/man/tinyplot.html).

## Usage

``` r
# S3 method for class 'parameters_model'
tinyplot(
  x,
  type = "pointrange",
  flip = TRUE,
  zero = TRUE,
  sort = FALSE,
  show_intercept = FALSE,
  component = NULL,
  effects = NULL,
  xlim = NULL,
  ylim = NULL,
  xlab = NULL,
  ylab = NULL,
  size_title = NULL,
  size_axis_title = NULL,
  size_axis_text = NULL,
  size_point = NULL,
  size_line = NULL,
  theme = NULL,
  ...
)
```

## Arguments

- x:

  An object returned by
  [`model_parameters()`](https://easystats.github.io/parameters/reference/model_parameters.md).

- type:

  String denoting the plot type. Only `"pointrange"` (default) or
  `"errorbar"` are supported.

- flip:

  Logical, if `TRUE` (default), coefficients are plotted horizontally,
  with parameter names on the vertical axis.

- zero:

  Logical, if `TRUE` (default), a dotted reference line is drawn at zero
  (resp. at one for exponentiated coefficients), and the estimate axis
  is extended to include that value.

- sort:

  Logical, if `TRUE`, coefficients are sorted by size, largest on top.
  If `FALSE` (default), parameters appear in model order.

- show_intercept:

  Should the intercept be shown? (default: `FALSE`)

- component, effects:

  Character strings restricting the plot to a subset of the parameters:
  `component` names a model component, e.g. `"conditional"` or
  `"zero_inflated"`, and `effects` is either `"fixed"` or `"random"` for
  a mixed model. Both default to `NULL`, which keeps everything and
  instead facets over whichever of the two varies. (Tip: coerce your
  `parameters_model` object to a
  [`data.frame`](https://rdrr.io/r/base/data.frame.html) to view the
  available subsets.) See Examples.

- xlim, ylim:

  the axes limits of the plot. Defaults to the range of input
  coefficients, inclusive of zero (if set above). Recall that the axes
  will appear swapped by default, unless the user overrides with
  `flip = FALSE` above.

- xlab, ylab:

  the title labels for axes. Set to `NA` to remove. Again, recall that
  the axes will appear flipped by default (above).

- size_title, size_axis_title, size_axis_text:

  Text size multipliers for the plot title, axis titles and axis (tick)
  labels, respectively. These are passed on as the `cex.main`, `cex.lab`
  and `cex.axis` parameters of the plot `theme` (see below), so they
  apply on top of whichever theme is in use.

- size_point, size_line:

  Aliases for the `cex` (point size) and `lwd` (line width) arguments of
  [`tinyplot::tinyplot()`](https://grantmcdermott.com/tinyplot/man/tinyplot.html),
  kept for consistency with the *see* plotting methods. If both an alias
  and its `tinyplot` equivalent are supplied, the latter takes
  precedence (with a message).

- theme:

  A
  [`tinyplot::tinytheme()`](https://grantmcdermott.com/tinyplot/man/tinytheme.html)
  name or list. Defaults to the `"easystats"` theme, unless a global
  theme has already been set via
  [`tinytheme()`](https://grantmcdermott.com/tinyplot/man/tinytheme.html),
  in which case that one is respected. Use `theme = "default"` to opt
  out of any theming. See Details.

- ...:

  Other arguments passed to
  [`tinyplot::tinyplot()`](https://grantmcdermott.com/tinyplot/man/tinyplot.html)
  such as `palette`, `main`, etc. Note that the `data`, `ymin`, `ymax`
  and `facet` arguments are reserved by this method and will be ignored
  (with a message) if supplied.

## Value

The input `x`, invisibly. The function is called for its side effect of
drawing a plot.

## Details

Coefficients are drawn as a point with a range, so rows that have no
confidence interval bounds cannot be drawn and are silently dropped by
`tinyplot`. Note that it is the interval that matters here, not the
standard error: a row with a missing `SE` but a valid interval is still
plotted. In practice this affects the variance components of mixed
models, which *lme4* and *nlme* report without an interval. Packages
that do supply one, such as *glmmTMB*, keep those rows.

Models with several components, or with both fixed and random effects,
are faceted, so that a variance component is never drawn on the same
axis as a coefficient. When both vary the facets are laid out as a grid,
with the effects down the side and the components across the top;
otherwise they are stacked in a single column. Each panel is scaled
independently and only lists its own parameters, and the strip labels
use the same wording as the equivalent *see* plot. Use `component` and
`effects` to restrict the plot to a single panel's worth of parameters
instead.

## Theme

Loading *parameters* registers a dedicated `"easystats"`
[`tinyplot::tinytheme()`](https://grantmcdermott.com/tinyplot/man/tinytheme.html),
which mimics
[`see::theme_modern()`](https://easystats.github.io/see/reference/theme_modern.html)
(L-shaped axes with small tick marks, bold facet titles, and the *see*
colour palette). It is used by default by the
[`tinyplot()`](https://grantmcdermott.com/tinyplot/man/tinyplot.html)
methods of this package. It can also be set globally for all plots, i.e.
`tinytheme("easystats")`, or tweaked further, e.g.
`tinytheme("easystats", cex.axis = 1.2)`.

This method requires *tinyplot* version 0.8.0 or later.

## See also

The `plot` method for `parameters_model` objects, provided by the *see*
package, for `ggplot2` based plots.

## Examples

``` r
# \donttest{
library(tinyplot)
data(mtcars)

mod_lm <- lm(mpg ~ wt + drat + factor(am) + factor(vs), data = mtcars)
res_lm <- model_parameters(mod_lm)
plt(res_lm)

plt(res_lm, sort = TRUE)

plt(res_lm, flip = FALSE)


# you can also pass other tinyplot args; e.g. a dictionary for renaming
# label names via x/yaxl, a main title, etc.
dict <- c(
  wt = "Weight", drat = "Rear axle ratio",
  `am [1]` = "Automatic", `vs [1]` = "V-shaped"
)
plt(
  res_lm,
  xaxl = dict,
  xlab = NA,
  main = "Effect on fuel efficiency (Miles per Gallon)",
  sub = "Brought to you by parameters and tinyplot"
)


# exponentiated coefficients place the reference line at 1
mod_logit <- glm(am ~ disp + hp, data = mtcars, family = "binomial")
res_logit <- model_parameters(mod_logit, exponentiate = TRUE)
plt(res_logit)


# example of a model with multiple components
if (require(MASS)) {
  data("housing", package = "MASS")
  mod_polr <- polr(Sat ~ Infl + Type + Cont, weights = Freq, data = housing)
  res_polr <- model_parameters(mod_polr)
  plt(res_polr)
  plt(res_polr, component = "beta")
}
#> 
#> Re-fitting to get Hessian



# the "easystats" theme is used by default; pass any other theme instead, or
# set one globally via tinytheme()
plt(res_lm, theme = "float")

plt(res_lm, theme = "web")


# text and point sizes can be adjusted on top of any theme
plt(res_lm, size_axis_text = 1.2, size_point = 1.5, theme = "clean2")

# }
```
