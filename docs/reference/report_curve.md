# Report a specification curve analysis

Writes a methods and a results paragraph that can be used as a starting
point for a paper. If only the setup is provided, it writes a methods
paragraph in future tense for a preregistration. For a table of all
analytical choices, see
[`report_choices()`](https://masurp.github.io/specr/reference/report_choices.md).

## Usage

``` r
report_curve(
  x,
  inference = NULL,
  labels = NULL,
  direction = c("two.sided", "greater", "less"),
  alpha = 0.05,
  null = 0,
  digits = 2
)
```

## Arguments

- x:

  A `specr.object` (the result of
  [`specr()`](https://masurp.github.io/specr/reference/specr.md)), or a
  `specr.setup` object (created by
  [`setup()`](https://masurp.github.io/specr/reference/setup.md)) for a
  preregistration.

- inference:

  An optional `specr.infer` object (the result of
  [`infer_curve()`](https://masurp.github.io/specr/reference/infer_curve.md)
  for the same specifications) to report the joint tests.

- labels:

  An optional named character vector with labels for the variables and
  other options, e.g. `c(x1 = "media use", y1 = "well-being")`.

- direction:

  Direction of the alternative hypothesis in the joint tests (see
  [`summary.specr.infer()`](https://masurp.github.io/specr/reference/summary.specr.infer.md)).

- alpha:

  Significance level. Defaults to .05.

- null:

  Indicates what value represents the null hypothesis (defaults to
  zero). Use `null = 1` for odds or hazard ratios.

- digits:

  Number of decimals for the estimates.

## Value

An object of class `specr.report`: a named character vector with the
elements `methods` and (for a `specr.object`) `results`, which is
printed as formatted text.

## Details

Please check and adapt the text. It describes which specifications were
included, but not why: the justification of each analytical choice has
to be added.

A specification counts as significant if its p-value is below `alpha`.
If the results contain no p-values, specifications count as significant
if their confidence interval does not include `null`.

## References

- Simonsohn, U., Simmons, J.P. & Nelson, L.D. (2020). Specification
  curve analysis. *Nature Human Behaviour, 4*, 1208-1214.
  https://doi.org/10.1038/s41562-020-0912-z

## See also

[`report_choices()`](https://masurp.github.io/specr/reference/report_choices.md),
[`vignette("reporting")`](https://masurp.github.io/specr/articles/reporting.md)

## Examples

``` r
specs <- setup(data = example_data,
   y = c("y1", "y2"),
   x = c("x1", "x2"),
   model = "lm",
   controls = c("c1", "c2"),
   subsets = list(group2 = c("female", "male")))

# For a preregistration
report_curve(specs)
#> Methods
#> 
#> We will conduct a specification curve analysis (Simonsohn et al., 2020) with
#> the R package specr (version 1.1.0.9000; Masur & Scharkow). The analysis will
#> include 48 specifications, resulting from the combination of 2 independent
#> variables (x1 and x2), 2 dependent variables (y1 and y2), one type of model
#> (lm), 4 different sets of control variables (based on c1 and c2, including a
#> set without any control variables), and 3 subsets of the data (all, female, and
#> male).
#> 

# For a paper
results <- specr(specs)
report_curve(results, labels = c(x1 = "media use", y1 = "well-being"))
#> Methods
#> 
#> We conducted a specification curve analysis (Simonsohn et al., 2020) with the R
#> package specr (version 1.1.0.9000; Masur & Scharkow). The analysis included 48
#> specifications, resulting from the combination of 2 independent variables
#> (media use and x2), 2 dependent variables (well-being and y2), one type of
#> model (lm), 4 different sets of control variables (based on c1 and c2,
#> including a set without any control variables), and 3 subsets of the data (all,
#> female, and male). Sample sizes ranged from 500 to 1,000 observations.
#> 
#> Results
#> 
#> The median estimate across 48 specifications was 0.14 (interquartile range:
#> -0.17 to 0.36; range: -0.37 to 0.63). At an alpha level of .05, 24 (50.0%) of
#> the estimates were significantly positive, 16 (33.3%) significantly negative,
#> and 8 (16.7%) not significant.
#> 

# Including the joint tests
set.seed(42)
inference <- infer_curve(results, specs, n_samples = 100) # better 1,000 or more
report_curve(results, inference)
#> Methods
#> 
#> We conducted a specification curve analysis (Simonsohn et al., 2020) with the R
#> package specr (version 1.1.0.9000; Masur & Scharkow). The analysis included 48
#> specifications, resulting from the combination of 2 independent variables (x1
#> and x2), 2 dependent variables (y1 and y2), one type of model (lm), 4 different
#> sets of control variables (based on c1 and c2, including a set without any
#> control variables), and 3 subsets of the data (all, female, and male). Sample
#> sizes ranged from 500 to 1,000 observations. To test whether the curve as a
#> whole was inconsistent with the null hypothesis of no effect in any
#> specification, we compared it with curves from 100 bootstrap samples in which
#> the null hypothesis was true by construction (two-sided tests).
#> 
#> Results
#> 
#> The median estimate across 48 specifications was 0.14 (interquartile range:
#> -0.17 to 0.36; range: -0.37 to 0.63). At an alpha level of .05, 24 (50.0%) of
#> the estimates were significantly positive, 16 (33.3%) significantly negative,
#> and 8 (16.7%) not significant. The joint tests across all specifications
#> yielded p = .010 for the median estimate, p = .010 for the number of
#> significant specifications in the dominant direction, and p = .010 for the
#> aggregated z-value (Stouffer's Z = 22.17).
#> 
```
