# Standardizing estimates across specifications

A specification curve ranks estimates from the lowest to the highest.
This only makes sense if the estimates are comparable. If one dependent
variable is measured on a scale from 1 to 5 and another one from 0 to
100, unstandardized coefficients differ simply because of the scales,
and the curve mostly shows which variable was used. The function
[`standardize_curve()`](https://masurp.github.io/specr/reference/standardize_curve.md)
converts the estimates of all specifications into a common effect size.
This vignette explains when this is useful, which effect sizes are
available, and what to keep in mind when interpreting them.

\
[`library`](https://rdrr.io/r/base/library.html)`(`[`specr`](https://masurp.github.io/specr/)`)`\
[`library`](https://rdrr.io/r/base/library.html)`(`[`ggplot2`](https://ggplot2.tidyverse.org)`)`

## The problem: estimates on different scales

We use the example data, but multiply `y1` by 10, as if it had been
measured on a wider scale than `y2`.

\
`d`` ``<-`` ``example_data`\
`d``$``y1`` ``<-`` ``d``$``y1`` ``*`` ``10`\
\
`specs`` ``<-`` `[`setup`](https://masurp.github.io/specr/reference/setup.md)`(``data ``=`` ``d``,`\
`               x ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``"x1"``, ``"x2"``)``,`\
`               y ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``"y1"``, ``"y2"``)``,`\
`               model ``=`` ``"lm"``,`\
`               controls ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``"c1"``, ``"c2"``)``)`\
\
`results`` ``<-`` `[`specr`](https://masurp.github.io/specr/reference/specr.md)`(``specs``)`

\
[`plot`](https://rdrr.io/r/graphics/plot.default.html)`(``results``)`

![](standardization_files/figure-html/unnamed-chunk-3-1.png)

All specifications with `y1` seem to have huge effects, whereas those
with `y2` are hardly distinguishable from zero. Summaries across all
specifications, such as the median, mix both scales and have no
meaningful interpretation.

\
[`summary`](https://rdrr.io/r/base/summary.html)`(``results``, type ``=`` ``"curve"``, group ``=`` ``"y"``)`\
`#> ``# A tibble: 2 × 8`\
`#>   y     median   mad    min    max    q25     q75   obs`\
`#>   ``<chr>``  ``<dbl>`` ``<dbl>``  ``<dbl>``  ``<dbl>``  ``<dbl>``   ``<dbl>`` ``<dbl>`\
`#> ``1`` y1     4.32  2.60   2.35  6.20    2.57   6.05    ``1``000`\
`#> ``2`` y2    -``0.156`` 0.171 -``0.339`` 0.052``9`` -``0.243`` -``0.065``0``  ``1``000`

## Standardizing the curve

[`standardize_curve()`](https://masurp.github.io/specr/reference/standardize_curve.md)
takes the results and the setup (or the data set) and returns the same
type of object. It can thus be summarized and plotted as usual.

\
`results_std`` ``<-`` `[`standardize_curve`](https://masurp.github.io/specr/reference/standardize_curve.md)`(``results``, ``specs``)`\
[`summary`](https://rdrr.io/r/base/summary.html)`(``results_std``, type ``=`` ``"curve"``, group ``=`` ``"y"``)`\
`#> ``# A tibble: 2 × 8`\
`#>   y     median    mad    min    max    q25     q75   obs`\
`#>   ``<chr>``  ``<dbl>``  ``<dbl>``  ``<dbl>``  ``<dbl>``  ``<dbl>``   ``<dbl>`` ``<dbl>`\
`#> ``1`` y1     0.364 0.133   0.249 0.461   0.272  0.450   ``1``000`\
`#> ``2`` y2    -``0.128`` 0.099``0`` -``0.244`` 0.054``1`` -``0.175`` -``0.066``6``  ``1``000`\
[`plot`](https://rdrr.io/r/graphics/plot.default.html)`(``results_std``)`

![](standardization_files/figure-html/unnamed-chunk-5-1.png)

Now, both dependent variables can be compared: an estimate of 0.40 means
that a difference of one standard deviation in the independent variable
is associated with a difference of 0.40 standard deviations in the
dependent variable.

The original values are kept in additional columns that end with `_raw`:

\
[`head`](https://rdrr.io/r/utils/head.html)`(`[`as_tibble`](https://tibble.tidyverse.org/reference/as_tibble.html)`(``results_std``)``[`[`c`](https://rdrr.io/r/base/c.html)`(``"x"``, ``"y"``, ``"controls"``, ``"estimate"``, ``"conf.low"``, ``"conf.high"``, ``"estimate_raw"``)``]``)`\
`#> ``# A tibble: 6 × 7`\
`#>   x     y     controls      estimate conf.low conf.high estimate_raw`\
`#>   ``<chr>`` ``<chr>`` ``<chr>``            ``<dbl>``    ``<dbl>``     ``<dbl>``        ``<dbl>`\
`#> ``1`` x1    y1    no covariates    0.461    0.406     0.516        6.20 `\
`#> ``2`` x1    y1    c1               0.448    0.392     0.505        6.03 `\
`#> ``3`` x1    y1    c2               0.454    0.398     0.510        6.11 `\
`#> ``4`` x1    y1    c1 + c2          0.441    0.383     0.498        5.93 `\
`#> ``5`` x1    y2    no covariates   -``0.236``   -``0.297``    -``0.176``       -``0.328`\
`#> ``6`` x1    y2    c1              -``0.244``   -``0.306``    -``0.182``       -``0.339`

The standard errors and confidence intervals are converted in the same
way as the estimates. P-values do not change, and an estimate that was
significant before is still significant afterwards.

## Which effect size?

Three effect sizes are available with the argument `method`:

| Method | Effect size | Suited for |
|:---|:---|:---|
| `"beta"` (default) | Standardized regression coefficient: the estimate multiplied by SD(x) / SD(y) | Continuous independent and dependent variables |
| `"d"` | Standardized mean difference: the difference between two groups divided by the pooled standard deviation within the groups | Independent variables with two values, e.g., experimental conditions |
| `"r"` | Partial correlation between x and y given all other predictors | Comparisons across models with different predictors, and other terms than `x` |

### Standardized mean differences

Standardized regression coefficients are hard to interpret if the
independent variable only has two values, because “one standard
deviation” of a group variable has no useful meaning. For such
variables, `method = "d"` provides the difference between both groups in
standard deviations of the dependent variable. Without control
variables, this is Cohen’s *d*. With control variables, it is the
adjusted difference, divided by the same standard deviation.

\
`# Numeric variable with two values`\
`d``$``female`` ``<-`` `[`as.numeric`](https://rdrr.io/r/base/numeric.html)`(``d``$``group2`` ``==`` ``"female"``)`\
\
`specs_d`` ``<-`` `[`setup`](https://masurp.github.io/specr/reference/setup.md)`(``data ``=`` ``d``,`\
`                 x ``=`` ``"female"``,`\
`                 y ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``"y1"``, ``"y2"``)``,`\
`                 model ``=`` ``"lm"``,`\
`                 controls ``=`` ``"c1"``)`\
\
`results_d`` ``<-`` `[`standardize_curve`](https://masurp.github.io/specr/reference/standardize_curve.md)`(`[`specr`](https://masurp.github.io/specr/reference/specr.md)`(``specs_d``)``, ``specs_d``, method ``=`` ``"d"``)`\
[`as_tibble`](https://tibble.tidyverse.org/reference/as_tibble.html)`(``results_d``)``[`[`c`](https://rdrr.io/r/base/c.html)`(``"x"``, ``"y"``, ``"controls"``, ``"estimate"``, ``"conf.low"``, ``"conf.high"``)``]`\
`#> ``# A tibble: 4 × 6`\
`#>   x      y     controls      estimate conf.low conf.high`\
`#>   ``<chr>``  ``<chr>`` ``<chr>``            ``<dbl>``    ``<dbl>``     ``<dbl>`\
`#> ``1`` female y1    no covariates   0.067``8``  -``0.056``3``    0.192 `\
`#> ``2`` female y1    c1              0.051``0``  -``0.071``8``    0.174 `\
`#> ``3`` female y2    no covariates  -``0.041``6``  -``0.166``     0.082``5`\
`#> ``4`` female y2    c1             -``0.039``5``  -``0.164``     0.084``9`

### Partial correlations

Partial correlations are computed from the test statistics and do not
require the data. They are also available if another estimate than that
of `x` was extracted, e.g. an interaction (see the argument `term` in
[`setup()`](https://masurp.github.io/specr/reference/setup.md)).

\
`results_r`` ``<-`` `[`standardize_curve`](https://masurp.github.io/specr/reference/standardize_curve.md)`(``results``, method ``=`` ``"r"``)`\
[`summary`](https://rdrr.io/r/base/summary.html)`(``results_r``, type ``=`` ``"curve"``, group ``=`` ``"y"``)`\
`#> ``# A tibble: 2 × 8`\
`#>   y     median   mad    min    max    q25     q75   obs`\
`#>   ``<chr>``  ``<dbl>`` ``<dbl>``  ``<dbl>``  ``<dbl>``  ``<dbl>``   ``<dbl>`` ``<dbl>`\
`#> ``1`` y1     0.359 0.137  0.229 0.461   0.262  0.444   ``1``000`\
`#> ``2`` y2    -``0.136`` 0.100 -``0.238`` 0.056``8`` -``0.188`` -``0.064``5``  ``1``000`

They are exact for models fitted with `lm`. For other models, they are
approximations. Particularly for multilevel models, the degrees of
freedom on which they are based may ignore the clustering of the data,
so that they should be interpreted with care.

## Things to keep in mind

**Standardizing is not always an improvement.** If all specifications
use the same, meaningful scale (e.g., minutes per day), unstandardized
estimates are easier to interpret.

**Standard deviations differ between specifications.** They are computed
for the observations used in each specification. If specifications are
based on different subsets (or lose different observations due to
missing values), standardized estimates can differ even though the
unstandardized estimates are the same, simply because a variable varies
less in one of the groups. Comparisons of standardized estimates across
subsets should thus be checked against the unstandardized ones:

\
`specs_sub`` ``<-`` `[`setup`](https://masurp.github.io/specr/reference/setup.md)`(``data ``=`` ``d``,`\
`                   x ``=`` ``"x1"``,`\
`                   y ``=`` ``"y1"``,`\
`                   model ``=`` ``"lm"``,`\
`                   subsets ``=`` `[`list`](https://rdrr.io/r/base/list.html)`(``group1 ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``"young"``, ``"middle"``, ``"old"``)``)``)`\
\
`results_sub`` ``<-`` `[`standardize_curve`](https://masurp.github.io/specr/reference/standardize_curve.md)`(`[`specr`](https://masurp.github.io/specr/reference/specr.md)`(``specs_sub``)``, ``specs_sub``)`\
[`as_tibble`](https://tibble.tidyverse.org/reference/as_tibble.html)`(``results_sub``)``[`[`c`](https://rdrr.io/r/base/c.html)`(``"subsets"``, ``"estimate"``, ``"estimate_raw"``)``]`\
`#> ``# A tibble: 4 × 3`\
`#>   subsets estimate estimate_raw`\
`#>   ``<chr>``      ``<dbl>``        ``<dbl>`\
`#> ``1`` young      0.481         5.67`\
`#> ``2`` middle     0.455         6.13`\
`#> ``3`` old        0.501         6.62`\
`#> ``4`` all        0.461         6.20`

**Not all models can be standardized afterwards.** `"beta"` and `"d"`
require models that are linear in the dependent variable, such as `lm`,
`lmer`, or `glm` with a gaussian family.
[`standardize_curve()`](https://masurp.github.io/specr/reference/standardize_curve.md)
checks this and stops otherwise, e.g. for logistic regressions. For
structural equation models, the standardized solution can be extracted
directly when the models are fitted (with a custom function `fun1` that
returns the column `std.all` of
[`broom::tidy()`](https://generics.r-lib.org/reference/tidy.html) as
`estimate`; see
[`vignette("measurement-models")`](https://masurp.github.io/specr/articles/measurement-models.md)
for how to fit such models).

**The uncertainty in the standard deviations is ignored**, as is common
for standardized coefficients. Confidence intervals around large effects
are therefore slightly too narrow.

## Inference on curves with different scales

The joint tests of
[`infer_curve()`](https://masurp.github.io/specr/reference/infer_curve.md)
(see
[`vignette("inferences")`](https://masurp.github.io/specr/articles/inferences.md))
are based on the unstandardized results. If the variables are measured
on different scales, the number of significant specifications and the
aggregated z-value can still be used, because they do not depend on the
scale. The median does, however. There are two solutions. First, the
tests can be computed separately for each dependent variable:

\
[`set.seed`](https://rdrr.io/r/base/Random.html)`(``42``)`\
`inference`` ``<-`` `[`infer_curve`](https://masurp.github.io/specr/reference/infer_curve.md)`(``results``, ``specs``, n_samples ``=`` ``500``)`\
[`summary`](https://rdrr.io/r/base/summary.html)`(``inference``, group ``=`` ``"y"``)`\
`#> ``# A tibble: 6 × 7`\
`#>   y     statistic                 estimate null_lower null_upper p.value n_specs`\
`#>   ``<chr>`` ``<chr>``                        ``<dbl>``      ``<dbl>``      ``<dbl>``   ``<dbl>``   ``<int>`\
`#> ``1`` y1    median                       4.32     -``0.643``      0.580  0.002``00``       8`\
`#> ``2`` y1    share significant (posit…    8         0          4.52   0.014``0``        8`\
`#> ``3`` y1    aggregated z                32.8      -``5.31``       4.84   0.002``00``       8`\
`#> ``4`` y2    median                      -``0.156``    -``0.066``2``     0.053``2`` 0.002``00``       8`\
`#> ``5`` y2    share significant (negat…    6         0          4      0.009``98``       8`\
`#> ``6`` y2    aggregated z               -``10.3``      -``5.25``       4.55   0.002``00``       8`

Second, the variables can be standardized *before* the analysis. All
specifications, including subsets, then use the standard deviations of
the full data set:

\
`vars`` ``<-`` `[`c`](https://rdrr.io/r/base/c.html)`(``"x1"``, ``"x2"``, ``"y1"``, ``"y2"``)`\
`d_z`` ``<-`` ``d`\
`d_z``[``vars``]`` ``<-`` `[`lapply`](https://rdrr.io/r/base/lapply.html)`(``d_z``[``vars``]``, ``function``(``v``)`` ``(``v`` ``-`` `[`mean`](https://rdrr.io/r/base/mean.html)`(``v``)``)`` ``/`` `[`sd`](https://rdrr.io/r/stats/sd.html)`(``v``)``)`\
\
`specs_z`` ``<-`` `[`setup`](https://masurp.github.io/specr/reference/setup.md)`(``data ``=`` ``d_z``,`\
`                 x ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``"x1"``, ``"x2"``)``,`\
`                 y ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``"y1"``, ``"y2"``)``,`\
`                 model ``=`` ``"lm"``,`\
`                 controls ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``"c1"``, ``"c2"``)``)`\
`results_z`` ``<-`` `[`specr`](https://masurp.github.io/specr/reference/specr.md)`(``specs_z``)`\
\
[`set.seed`](https://rdrr.io/r/base/Random.html)`(``42``)`\
[`summary`](https://rdrr.io/r/base/summary.html)`(`[`infer_curve`](https://masurp.github.io/specr/reference/infer_curve.md)`(``results_z``, ``specs_z``, n_samples ``=`` ``500``)``)`\
`#> ``# A tibble: 3 × 6`\
`#>   statistic                    estimate null_lower null_upper p.value n_specs`\
`#>   ``<chr>``                           ``<dbl>``      ``<dbl>``      ``<dbl>``   ``<dbl>``   ``<int>`\
`#> ``1`` median                          0.152    -``0.036``6``     0.035``8`` 0.002``00``      16`\
`#> ``2`` share significant (positive)    8         0          6      0.014``0``       16`\
`#> ``3`` aggregated z                   15.9      -``4.57``       4.57   0.002``00``      16`

For how to report standardized curves, see
[`vignette("reporting")`](https://masurp.github.io/specr/articles/reporting.md).
