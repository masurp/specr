# Standardize the estimates of a specification curve

Converts the estimates of all specifications into a comparable effect
size, so that curves across variables with different scales (e.g.,
dependent variables measured on a 5-point and on a 100-point scale) can
be interpreted. The result can be used like the original one, i.e. it
can be passed to
[summary()](https://masurp.github.io/specr/reference/summary.specr.object.md),
[plot()](https://masurp.github.io/specr/reference/plot.specr.object.md),
[`explore_curve()`](https://masurp.github.io/specr/reference/explore_curve.md),
or
[`report_curve()`](https://masurp.github.io/specr/reference/report_curve.md).

## Usage

``` r
standardize_curve(x, data = NULL, method = c("beta", "d", "r"))
```

## Arguments

- x:

  A `specr.object`, resulting from running
  [`specr()`](https://masurp.github.io/specr/reference/specr.md) (or the
  tibble that
  [`specr()`](https://masurp.github.io/specr/reference/specr.md) returns
  when it is given a tibble of specifications).

- data:

  The data set that was used to fit the specifications, or the
  `specr.setup` object created by
  [`setup()`](https://masurp.github.io/specr/reference/setup.md) (whose
  data set is then used). Not needed for `method = "r"`.

- method:

  The effect size: `"beta"` (standardized regression coefficient, the
  default), `"d"` (standardized mean difference, for independent
  variables with two values), or `"r"` (partial correlation). See
  details.

## Value

The same type of object as `x`, with standardized values in the columns
`estimate`, `std.error`, `conf.low`, and `conf.high`. The original
values are kept in `estimate_raw`, `std.error_raw`, `conf.low_raw`, and
`conf.high_raw`. The column `effect_size` contains the `method`.

## Details

**Effect sizes**

All quantities are computed separately for each specification, based on
the observations used in it (i.e., its subset, without rows with missing
values):

- `"beta"`:

  The estimate multiplied by SD(x) / SD(y): the expected difference in
  y, in standard deviations, per standard deviation of x.

- `"d"`:

  The estimate multiplied by the difference between the two values of x,
  divided by the pooled standard deviation of y within the two groups.
  Without control variables, this is Cohen's d. With control variables,
  it is the adjusted mean difference, divided by the same (unadjusted)
  standard deviation.

- `"r"`:

  The partial correlation between x and y given all other predictors,
  computed from the test statistic as t / sqrt(t^2 + df). The (residual)
  degrees of freedom are taken from the results (column `df` or
  `fit_df.residual`). It is exact for `lm`. For other models, it is an
  approximation that should be interpreted with care, particularly for
  multilevel models, whose residual degrees of freedom may ignore the
  clustering.

**Confidence intervals**

The limits of the confidence intervals and the standard errors are
converted in the same way as the estimates. Intervals exclude zero if
and only if those of the original estimates do, and p-values remain the
same. The uncertainty in the standard deviations used for standardizing
is ignored, as is common for standardized coefficients, so that
intervals around large effects are slightly too narrow.

**Requirements**

`"beta"` and `"d"` require models that are linear in the dependent
variable and numeric variables. For all models other than `lm`, this is
checked by refitting each specification once with rescaled variables;
the function stops if the estimate does not change as expected (e.g.,
for logistic regressions). If another estimate than that of `x` was
extracted (see `term` in
[`setup()`](https://masurp.github.io/specr/reference/setup.md)), only
`"r"` is available. Estimates that were transformed (e.g.,
exponentiated) cannot be standardized.

[`infer_curve()`](https://masurp.github.io/specr/reference/infer_curve.md)
requires the original, unstandardized results.

## See also

[`specr()`](https://masurp.github.io/specr/reference/specr.md),
[`report_curve()`](https://masurp.github.io/specr/reference/report_curve.md),
[`vignette("standardization")`](https://masurp.github.io/specr/articles/standardization.md)

## Examples

``` r
# y1 is measured on a different scale than y2
d <- example_data
d$y1 <- d$y1 * 100

specs <- setup(data = d,
   y = c("y1", "y2"),
   x = c("x1", "x2"),
   model = "lm",
   controls = c("c1", "c2"))
results <- specr(specs)

# Standardized regression coefficients
results_std <- standardize_curve(results, specs)
summary(results_std, type = "curve", group = "y")
#> # A tibble: 2 × 8
#>   y     median    mad    min    max    q25     q75   obs
#>   <chr>  <dbl>  <dbl>  <dbl>  <dbl>  <dbl>   <dbl> <dbl>
#> 1 y1     0.364 0.133   0.249 0.461   0.272  0.450   1000
#> 2 y2    -0.128 0.0990 -0.244 0.0541 -0.175 -0.0666  1000
plot(results_std)


# Partial correlations
standardize_curve(results, method = "r")
#> Models fitted based on 16 specifications
#> Number of cores used: 1 
#> 
#> Descriptive summary of the specification curve:
#> 
#>  median mad   min  max   q25  q75
#>    0.14 0.4 -0.24 0.46 -0.12 0.32
```
