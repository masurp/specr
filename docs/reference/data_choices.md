# Ready-made choices for processing the data

These functions create common options for the argument `data_choices` of
[`setup()`](https://masurp.github.io/specr/reference/setup.md), so that
they do not have to be written by hand: different rules for outliers
(`outlier_choices()`), simple ways of imputing missing values
(`impute_choices()`), and transformations of variables
(`transform_choices()`). Each of them returns a named list of functions,
i.e., one step of processing the data with several options.

## Usage

``` r
outlier_choices(
  sd = NULL,
  mad = NULL,
  iqr = NULL,
  vars = c("{x}", "{y}"),
  action = c("exclude", "winsorize"),
  none = TRUE
)

impute_choices(vars, methods, predictors = "{x}")

transform_choices(vars, methods)
```

## Arguments

- sd, mad, iqr:

  Numeric vectors with the thresholds that define an outlier (each
  threshold becomes one option). A value is an outlier if it is more
  than `sd` standard deviations away from the mean, more than `mad`
  median absolute deviations (scaled to the standard deviation of a
  normal distribution, see
  [`stats::mad()`](https://rdrr.io/r/stats/mad.html)) away from the
  median, or more than `iqr` interquartile ranges below the first or
  above the third quartile (with `iqr = 1.5`, the rule used in
  boxplots). There are no defaults: at least one threshold has to be
  given.

- vars:

  A character vector with the names of the variables that the rule is
  applied to. The placeholders `"{x}"` and `"{y}"` stand for the
  independent and dependent variable of each specification, so that, by
  default, outliers are only determined in the two variables a model is
  about. For `impute_choices()` and `transform_choices()`, the variables
  always have to be named.

- action:

  What should happen with outliers? With `"exclude"` (default), all rows
  with an outlier in one of the variables are removed. With
  `"winsorize"`, outliers are set to the threshold they exceed, and all
  rows are kept.

- none:

  Logical value indicating whether the option to keep all values as they
  are (`"none"`) should be included. Defaults to TRUE.

- methods:

  A character vector with the options to include. For
  `impute_choices()`: `"none"` (missing values are left as they are, so
  that models drop these rows), `"mean"`, `"median"`, or `"regression"`
  (see details). For `transform_choices()`: `"none"`, `"log"`, `"log1p"`
  (i.e., log(1 + x), for variables that include zero), `"sqrt"`, or
  `"rank"`.

- predictors:

  For `methods = "regression"`: a character vector with the names of the
  variables that are used to predict the missing values, in addition to
  the other variables in `vars`. Defaults to `"{x}"`, the independent
  variable of each specification.

## Value

A named list of functions that can be passed to (or used as one element
of) the argument `data_choices` of
[`setup()`](https://masurp.github.io/specr/reference/setup.md). The
names are the labels of the options, e.g. `"none"`, `"2.5 SD"`, and
`"3 MAD"`.

## Details

**Outliers.** The thresholds are computed from all rows of the data
(i.e., before the data are subsetted) and separately for each variable.
Missing values are not outliers. Variables with only two distinct values
(e.g., dummy variables) are left as they are, because outliers are not
defined for them. If the median absolute deviation or the interquartile
range of a variable is zero, the rule cannot be applied and results in
an error.

**Missing values.** All three methods fill in a single value and treat
it as if it was observed. Standard errors are therefore too small, and
with `"mean"` and `"median"`, relationships with the imputed variable
are underestimated. They are implemented because they are frequently
used, not because they are recommended. With `"regression"`, each
variable is predicted from the `predictors` and the other variables in
`vars` (linear regression based on the rows in which all of them are
observed). Values remain missing in rows in which one of these variables
is missing, too. The dependent variable should not be among the
predictors, as this inflates the estimates. For multiple imputation, the
models need to be pooled within a custom model function instead.

**Transformations.** The variables keep their names, so the formulas
stay the same. Note, however, that a transformation of the independent
or dependent variable changes the meaning (and scale) of the estimate,
so that estimates are no longer directly comparable across these options
(see
[`standardize_curve()`](https://masurp.github.io/specr/reference/standardize_curve.md)
for comparable effect sizes). `"log"` requires values above zero,
`"log1p"` values above -1 and `"sqrt"` values of at least zero; missing
values remain missing.

The steps of several of these functions can be combined, and custom
functions can be added to their results with
[`c()`](https://rdrr.io/r/base/c.html), see the examples and
[`vignette("data-choices")`](https://masurp.github.io/specr/articles/data-choices.md).

## See also

[`setup()`](https://masurp.github.io/specr/reference/setup.md), in
particular its argument `data_choices`.

## Examples

``` r
# Three ways of dealing with outliers in x and y
outliers <- outlier_choices(sd = c(2.5, 3))
names(outliers)
#> [1] "none"   "2.5 SD" "3 SD"  

specs <- setup(data = example_data,
   x = "x1",
   y = c("y1", "y2"),
   model = "lm",
   controls = "c1",
   data_choices = outliers)

results <- specr(specs)
summary(results, type = "curve", group = "data_choices")
#> # A tibble: 3 x 8
#>   data_choices median   mad    min   max    q25   q75   obs
#>   <chr>         <dbl> <dbl>  <dbl> <dbl>  <dbl> <dbl> <dbl>
#> 1 2.5 SD       0.0976 0.630 -0.329 0.529 -0.326 0.522  974.
#> 2 3 SD         0.119  0.650 -0.324 0.560 -0.318 0.555  992.
#> 3 none         0.137  0.698 -0.339 0.620 -0.331 0.607 1000 

# Several steps, which are combined with each other, and a custom function
specs <- setup(data = example_data,
   x = "x1",
   y = "y1",
   model = "lm",
   controls = "c1",
   data_choices = list(
     outliers = c(outlier_choices(mad = 3, action = "winsorize"),
                  list("below 5" = function(data) data[abs(data$x1) < 5, ])),
     transform = transform_choices("c1", c("none", "rank"))))
#> Warning: Some data choices result in identical data (e.g., 'none & none' and 'below 5 & none'), so that their specifications are duplicates and count more than once.

summary(specs)
#> Setup for the Specification Curve Analysis
#> -------------------------------------------
#> Class:                      specr.setup -- version: 1.1.0.9000 
#> Number of specifications:   12 
#> 
#> Specifications:
#> 
#>   Independent variable:     x1 
#>   Dependent variable:       y1 
#>   Models:                   lm 
#>   Covariates:               no covariates, c1 
#>   Subsets analyses:         all 
#>   Data choices:             outliers: none, 3 MAD (winsorized), below 5 
#>   Data choices:             transform: none, rank 
#> 
#> Function used to extract parameters:
#> 
#>   function (x) 
#> broom::tidy(x, conf.int = TRUE)
#> <environment: namespace:specr>
#> 
#> 
#> Head of specifications table (first 6 rows):
#> 
#> # A tibble: 6 x 8
#>   x     y     model controls      subsets outliers           transform formula  
#>   <chr> <chr> <chr> <chr>         <chr>   <chr>              <chr>     <glue>   
#> 1 x1    y1    lm    no covariates all     none               none      y1 ~ x1 ~
#> 2 x1    y1    lm    no covariates all     none               rank      y1 ~ x1 ~
#> 3 x1    y1    lm    no covariates all     3 MAD (winsorized) none      y1 ~ x1 ~
#> 4 x1    y1    lm    no covariates all     3 MAD (winsorized) rank      y1 ~ x1 ~
#> 5 x1    y1    lm    no covariates all     below 5            none      y1 ~ x1 ~
#> 6 x1    y1    lm    no covariates all     below 5            rank      y1 ~ x1 ~
```
