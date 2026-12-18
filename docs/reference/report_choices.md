# Table of all analytical choices

Lists every option of every analytical choice, with the number of
specifications that include it. Based on the result of
[`specr()`](https://masurp.github.io/specr/reference/specr.md), the
table also summarizes the estimates of these specifications. Suited as a
table in papers and preregistrations (e.g., by passing it to
[`knitr::kable()`](https://rdrr.io/pkg/knitr/man/kable.html)).

## Usage

``` r
report_choices(x, labels = NULL, alpha = 0.05, null = 0)
```

## Arguments

- x:

  A `specr.setup` object (created by
  [`setup()`](https://masurp.github.io/specr/reference/setup.md)) or a
  `specr.object` (the result of
  [`specr()`](https://masurp.github.io/specr/reference/specr.md)).

- labels:

  An optional named character vector with labels for the options and
  choices, e.g.
  `c(x1 = "Media use", y1 = "Well-being", subsets = "Age group")`.

- alpha:

  Significance level. Defaults to .05.

- null:

  Indicates what value represents the null hypothesis (defaults to
  zero). Use `null = 1` for odds or hazard ratios.

## Value

A tibble with one row per option and the columns `choice`, `option`, and
`n_specs` (number of specifications). For a `specr.object`, it
additionally includes the `median`, `min`, and `max` of the estimates,
and the number of specifications with significant estimates above and
below `null` (`n_positive` and `n_negative`; `NA` if there are neither
p-values nor confidence intervals).

## See also

[`report_curve()`](https://masurp.github.io/specr/reference/report_curve.md)

## Examples

``` r
specs <- setup(data = example_data,
   y = c("y1", "y2"),
   x = c("x1", "x2"),
   model = "lm",
   controls = c("c1", "c2"))

# Before running the analysis
report_choices(specs)
#> # A tibble: 10 x 3
#>    choice               option        n_specs
#>    <chr>                <chr>           <int>
#>  1 Independent variable x1                  8
#>  2 Independent variable x2                  8
#>  3 Dependent variable   y1                  8
#>  4 Dependent variable   y2                  8
#>  5 Model                lm                 16
#>  6 Controls             no covariates       4
#>  7 Controls             c1                  4
#>  8 Controls             c2                  4
#>  9 Controls             c1 + c2             4
#> 10 Subsets              all                16

# With a summary of the estimates
report_choices(specr(specs), labels = c(x1 = "Media use", y1 = "Well-being"))
#> # A tibble: 10 x 8
#>    choice             option n_specs  median    min    max n_positive n_negative
#>    <chr>              <chr>    <int>   <dbl>  <dbl>  <dbl>      <int>      <int>
#>  1 Independent varia~ Media~       8  0.195  -0.339 0.620           4          4
#>  2 Independent varia~ x2           8  0.144  -0.107 0.272           4          2
#>  3 Dependent variable Well-~       8  0.432   0.235 0.620           8          0
#>  4 Dependent variable y2           8 -0.156  -0.339 0.0529          0          6
#>  5 Model              lm          16  0.144  -0.339 0.620           8          6
#>  6 Controls           no co~       4  0.0846 -0.328 0.620           2          2
#>  7 Controls           c1           4  0.0709 -0.339 0.603           2          2
#>  8 Controls           c2           4  0.153  -0.204 0.611           2          1
#>  9 Controls           c1 + ~       4  0.144  -0.214 0.593           2          1
#> 10 Subsets            all         16  0.144  -0.339 0.620           8          6
```
