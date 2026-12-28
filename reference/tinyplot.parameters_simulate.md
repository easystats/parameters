# Plot simulated model parameters using `tinyplot`

Plots the distribution of simulated draws from model coefficients, as
returned by
[`simulate_parameters()`](https://easystats.github.io/parameters/reference/simulate_parameters.md),
using the lightweight base-graphics package `tinyplot` instead of
`ggplot2`. The method is registered for
[`tinyplot::tinyplot()`](https://grantmcdermott.com/tinyplot/man/tinyplot.html)
and its shorthand alias
[`tinyplot::plt()`](https://grantmcdermott.com/tinyplot/man/tinyplot.html).

## Usage

``` r
# S3 method for class 'parameters_simulate'
tinyplot(
  x,
  type = "density",
  data = NULL,
  zero = FALSE,
  show_intercept = FALSE,
  component = NULL,
  xlim = NULL,
  ylim = NULL,
  xlab = NULL,
  ylab = NULL,
  theme = NULL,
  ...
)
```

## Arguments

- x:

  An object returned by
  [`simulate_parameters()`](https://easystats.github.io/parameters/reference/simulate_parameters.md).

- type:

  The plot type. One of either:

  - a character string, in which case, must be one of

    - `"density"` (default) draws the distribution of each parameter in
      its own facet.

    - `"ridge"` draws a ridgeline plot where each parameter distribution
      is displayed vertically along a shared x-axis density (also known
      as a joy plot).

    - `"violin"`, `"boxplot"`, `"jitter"`, `"sina"`, variations that all
      draw the parameter distributions along the y-axis, against the
      categorical parameter names on the x-axis. (`"sina"` is a jitter
      plot whose spread follows the density of the draws.)

  - the *functional* equivalents of the above plot types, e.g.
    [`tinyplot::type_density()`](https://grantmcdermott.com/tinyplot/man/type_density.html),
    [`tinyplot::type_ridge()`](https://grantmcdermott.com/tinyplot/man/type_ridge.html),
    etc. These forms are useful for (safely) passing type-specific
    customizations, e.g. `type = type_ridge(scale = 1)`, although they
    should also propagate if passed through `...`. See Examples.

- data:

  The model that was used to create `x`. Usually not needed: the model
  is retrieved automatically from the environment in which
  [`simulate_parameters()`](https://easystats.github.io/parameters/reference/simulate_parameters.md)
  was called. Provide it explicitly if that fails, e.g. when `x` was
  saved and reloaded in a new session.

- zero:

  Logical, if `TRUE`, a dotted reference line is drawn at zero and the
  estimate axis is extended to include that value. Default is `FALSE.`

- show_intercept:

  Should the intercept be shown? (default: `FALSE`)

- component:

  Character indicating which component of the model should be plotted.
  If `NULL` (default), all components are shown; their parameters stay
  distinguishable via a suffix on the parameter name (e.g. `"_zi"`).

- xlim, ylim:

  the axes limits of the plot. The estimate axis defaults to the range
  of the simulated draws, inclusive of zero (if `zero = TRUE`). Note
  that the estimate is the x-axis for the `"density"` and `"ridge"`
  types, but the y-axis for the `"violin"`, `"boxplot"`, `"jitter"` and
  `"sina"` types.

- xlab, ylab:

  the title labels for axes. Set to `NA` to remove. The axis holding the
  estimate is labelled by the coefficient type (e.g. `"Odds Ratio"`)
  unless overridden here.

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
  [`tinyplot::tinyplot()`](https://grantmcdermott.com/tinyplot/man/tinyplot.html),
  e.g. `palette` or `main`. User-supplied `facet.args` are merged with
  the defaults set by this method. Note that the `data`, `ymin`, `ymax`
  and `facet` arguments are reserved by this method and will be ignored
  (with a message) if supplied.

## Value

The input `x`, invisibly. The function is called for its side effect of
drawing a plot.

## Details

Since
[`simulate_parameters()`](https://easystats.github.io/parameters/reference/simulate_parameters.md)
only returns summary statistics (the centrality measure and its
confidence interval), and not the underlying draws, this method re-runs
[`simulate_model()`](https://easystats.github.io/parameters/reference/simulate_model.md)
on the original model to recover them. The original model is looked up
from the `object_name` attribute of `x`; pass it via `data` if it cannot
be found.

This method requires *tinyplot* version 0.8.0 or later. See
[`tinyplot.parameters_model()`](https://easystats.github.io/parameters/reference/tinyplot.parameters_model.md)
for the default `"easystats"` theme.

## See also

The `plot` method for `parameters_simulate` objects, provided by the
*see* package, for `ggplot2` based plots.

## Examples

``` r
# \donttest{
library(tinyplot)
data(mtcars)

mod_lm <- lm(mpg ~ wt + drat + factor(am) + factor(vs), data = mtcars)
sim_lm <- simulate_parameters(mod_lm)
plt(sim_lm)

plt(sim_lm, zero = TRUE)


# pass other types for alternative views, e.g. "ridge" for ridgelines.
# (note: recommended to combine with the dedicated "ridge(2)" theme)
plt(sim_lm, type = "ridge", theme = "ridge2")

# customize further, e.g. normalize densities to 1 and use a gradient fill
plt(
  sim_lm,
  type = type_ridge(scale = 1, joint.max = "by", gradient = TRUE),
  theme = "ridge2"
)


# violin and sina plots are other alternatives
plt(sim_lm, type = "violin")

plt(sim_lm, type = "sina", alpha = 0.3)


# fancy version, making use of additional tinyplot features via arg passing
plt(
  sim_lm,
  type = "violin",
  flip = TRUE,
  xaxl = c(
    "wt" = "Weight\n('000 lbs)",
    "drat" = "Rear axle\nratio",
    "factor(am)1" = "Automatic\ntransmission",
    "factor(vs)1" = "V-shaped\nengined"
  ),
  xlab = NA, ylab = NA,
  main = "Simulated parameter draws",
  sub = "Effect on fuel efficiency (Miles per Gallon)",
  cap = "Brought to you by parameters and tinyplot",
  theme = "socviz"
)
plt_add(type = 'jitter', cex = 0.5, alpha = 0.1)

# }
```
