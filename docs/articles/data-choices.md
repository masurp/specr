# Processing the data as an analytical choice

Many analytical decisions are made before a model is fitted: which
observations count as outliers, how missing values are treated, whether
a skewed variable is transformed. Steegen et al. (2016) showed that such
decisions about processing the data can change results as much as the
choice of variables or models, and called the set of all reasonable
versions of the data the “data multiverse”.

In `specr`, these decisions are specified with the argument
`data_choices` of
[`setup()`](https://masurp.github.io/specr/reference/setup.md). Each way
of processing the data becomes an option of an analytical choice, just
like the independent variables or the sets of control variables. This
vignette shows how to write your own data choices, how to use the
ready-made choices for outliers, missing values and transformations, and
what to keep in mind when interpreting the results.

\
[`library`](https://rdrr.io/r/base/library.html)`(`[`specr`](https://masurp.github.io/specr/)`)`\
[`library`](https://rdrr.io/r/base/library.html)`(`[`dplyr`](https://dplyr.tidyverse.org)`)`\
[`library`](https://rdrr.io/r/base/library.html)`(`[`ggplot2`](https://ggplot2.tidyverse.org)`)`

## The principle: functions that return the processed data

A data choice is a function that takes the data set and returns the
processed data set. Several of them are passed as a named list, and the
names are used as labels.

Suppose we are unsure whether very young participants should be part of
the analysis, and whether extreme values in `x1` are valid. We can then
write down each defensible version of the data as a function:

\
`specs`` ``<-`` `[`setup`](https://masurp.github.io/specr/reference/setup.md)`(``data ``=`` ``example_data``,`\
`               x ``=`` ``"x1"``,`\
`               y ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``"y1"``, ``"y2"``)``,`\
`               model ``=`` ``"lm"``,`\
`               controls ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``"c1"``, ``"c2"``)``,`\
`               data_choices ``=`` `[`list`](https://rdrr.io/r/base/list.html)`(`\
`                 all       ``=`` ``function``(``data``)`` ``data``,`\
`                 no_young  ``=`` ``function``(``data``)`` `[`filter`](https://dplyr.tidyverse.org/reference/filter.html)`(``data``, ``group1`` ``!=`` ``"young"``)``,`\
`                 trimmed   ``=`` ``function``(``data``)`` `[`filter`](https://dplyr.tidyverse.org/reference/filter.html)`(``data``, `[`abs`](https://rdrr.io/r/base/MathFun.html)`(``x1``)`` ``<`` ``2``)``)``)`\
\
[`summary`](https://rdrr.io/r/base/summary.html)`(``specs``, rows ``=`` ``6``)`\
`#> Setup for the Specification Curve Analysis`\
`#> -------------------------------------------`\
`#> Class:                      specr.setup -- version: 1.1.0.9000 `\
`#> Number of specifications:   24 `\
`#> `\
`#> Specifications:`\
`#> `\
`#>   Independent variable:     x1 `\
`#>   Dependent variable:       y1, y2 `\
`#>   Models:                   lm `\
`#>   Covariates:               no covariates, c1, c2, c1 + c2 `\
`#>   Subsets analyses:         all `\
`#>   Data choices:             all, no_young, trimmed `\
`#> `\
`#> Function used to extract parameters:`\
`#> `\
`#>   function (x) `\
`#> broom::tidy(x, conf.int = TRUE)`\
`#> <environment: namespace:specr>`\
`#> `\
`#> `\
`#> Head of specifications table (first 6 rows):`\
`#> `\
`#> ``# A tibble: 6 x 7`\
`#>   x     y     model controls      subsets data_choices formula     `\
`#>   ``<chr>`` ``<chr>`` ``<chr>`` ``<chr>``         ``<chr>``   ``<chr>``        ``<glue>``      `\
`#> ``1`` x1    y1    lm    no covariates all     all          y1 ~ x1 + 1 `\
`#> ``2`` x1    y1    lm    no covariates all     no_young     y1 ~ x1 + 1 `\
`#> ``3`` x1    y1    lm    no covariates all     trimmed      y1 ~ x1 + 1 `\
`#> ``4`` x1    y1    lm    c1            all     all          y1 ~ x1 + c1`\
`#> ``5`` x1    y1    lm    c1            all     no_young     y1 ~ x1 + c1`\
`#> ``6`` x1    y1    lm    c1            all     trimmed      y1 ~ x1 + c1`

Each of the eight original specifications (2 dependent variables × 4
sets of control variables) now exists three times, once for each version
of the data. The specifications have an additional column `data_choices`
that says which version a specification is based on.

Two things are worth noting:

- **Every option has to be listed**, including the unprocessed data
  (`all` above).
  [`setup()`](https://masurp.github.io/specr/reference/setup.md) does
  not add it automatically, because the untouched data are not always a
  defensible option.
- The functions are applied to the complete data set, **before it is
  subsetted** (see the argument `subsets`). A rule such as “more than 3
  standard deviations from the mean” is thus based on the mean and
  standard deviation of all participants.

The rest of the analysis works as usual.
[`specr()`](https://masurp.github.io/specr/reference/specr.md) fits each
specification to its version of the data:

\
`results`` ``<-`` `[`specr`](https://masurp.github.io/specr/reference/specr.md)`(``specs``)`\
[`plot`](https://rdrr.io/r/graphics/plot.default.html)`(``results``)`

![](data-choices_files/figure-html/unnamed-chunk-3-1.png)

The data choices are shown in the lower panel like all other choices,
and they can be used to group summaries:

\
[`summary`](https://rdrr.io/r/base/summary.html)`(``results``, type ``=`` ``"curve"``, group ``=`` ``"data_choices"``)`\
`#> ``# A tibble: 3 x 8`\
`#>   data_choices median   mad    min   max    q25   q75   obs`\
`#>   ``<chr>``         ``<dbl>`` ``<dbl>``  ``<dbl>`` ``<dbl>``  ``<dbl>`` ``<dbl>`` ``<dbl>`\
`#> ``1`` all           0.195 0.611 -``0.339`` 0.620 -``0.243`` 0.605  ``1``000`\
`#> ``2`` no_young      0.201 0.636 -``0.352`` 0.643 -``0.253`` 0.627   654`\
`#> ``3`` trimmed       0.174 0.602 -``0.370`` 0.590 -``0.264`` 0.579   965`

The column `obs` shows the (median) number of observations, which
confirms that the versions differ in size.

## How data choices differ from subsets

[`setup()`](https://masurp.github.io/specr/reference/setup.md) already
has an argument that changes which rows a model is based on: `subsets`.
The two overlap, because selecting the rows of a group is one way of
processing the data. A subset is, in this sense, a special case of a
data choice:

\
`# The same rows, selected in two ways`\
`specs_subset`` ``<-`` `[`setup`](https://masurp.github.io/specr/reference/setup.md)`(``data ``=`` ``example_data``, x ``=`` ``"x1"``, y ``=`` ``"y1"``, model ``=`` ``"lm"``,`\
`                      subsets ``=`` `[`list`](https://rdrr.io/r/base/list.html)`(``group2 ``=`` ``"female"``)``)`\
\
`specs_choice`` ``<-`` `[`setup`](https://masurp.github.io/specr/reference/setup.md)`(``data ``=`` ``example_data``, x ``=`` ``"x1"``, y ``=`` ``"y1"``, model ``=`` ``"lm"``,`\
`                      data_choices ``=`` `[`list`](https://rdrr.io/r/base/list.html)`(``all    ``=`` ``function``(``data``)`` ``data``,`\
`                                          female ``=`` ``function``(``data``)`` `[`filter`](https://dplyr.tidyverse.org/reference/filter.html)`(``data``, ``group2`` ``==`` ``"female"``)``)``)`\
\
[`specr`](https://masurp.github.io/specr/reference/specr.md)`(``specs_subset``)`` `[`%>%`](https://magrittr.tidyverse.org/reference/pipe.html)` `[`as_tibble`](https://tibble.tidyverse.org/reference/as_tibble.html)`(``)`` `[`%>%`](https://magrittr.tidyverse.org/reference/pipe.html)` `[`select`](https://dplyr.tidyverse.org/reference/select.html)`(``subsets``, ``estimate``, ``fit_nobs``)`\
`#> ``# A tibble: 2 x 3`\
`#>   subsets estimate fit_nobs`\
`#>   ``<chr>``      ``<dbl>``    ``<int>`\
`#> ``1`` female     0.606      500`\
`#> ``2`` all        0.620     ``1``000`\
[`specr`](https://masurp.github.io/specr/reference/specr.md)`(``specs_choice``)`` `[`%>%`](https://magrittr.tidyverse.org/reference/pipe.html)` `[`as_tibble`](https://tibble.tidyverse.org/reference/as_tibble.html)`(``)`` `[`%>%`](https://magrittr.tidyverse.org/reference/pipe.html)` `[`select`](https://dplyr.tidyverse.org/reference/select.html)`(``data_choices``, ``estimate``, ``fit_nobs``)`\
`#> ``# A tibble: 2 x 3`\
`#>   data_choices estimate fit_nobs`\
`#>   ``<chr>``           ``<dbl>``    ``<int>`\
`#> ``1`` all             0.620     ``1``000`\
`#> ``2`` female          0.606      500`

Beyond this simple case, they differ in what they can do and in how they
work:

|  | `subsets` | `data_choices` |
|----|----|----|
| Input | a grouping variable and its values, e.g. `list(group2 = c("female", "male"))` | functions that return the processed data |
| What it can do | keep the rows of one group | anything: remove rows by a rule, change values, impute, transform |
| Options | created automatically: each value, plus “all” | only those you list (the unprocessed data are not added automatically) |
| Several of them | the variables are combined, including combinations such as “female & old” | the steps are combined and applied in the order given |
| Variables of the model | cannot be taken into account | functions can use the `x` and `y` of each specification |
| Order | applied second, to the processed data | applied first, to the complete data |

More important than these technical differences is that they answer
**different questions**:

- With `subsets`, you ask whether a relationship holds *in different
  groups*. The population changes from one option to the next, and
  differences between the groups can be of substantive interest (e.g.,
  an effect that only exists among young people).
- With `data_choices`, you ask whether a relationship depends on *how
  the data were prepared*. The population stays the same, and the
  options are meant to be equally defensible ways of getting to the same
  answer.

As a rule of thumb, use `subsets` for groups you would interpret
(gender, age groups, countries) and `data_choices` for decisions about
the quality and form of the data (outliers, missing values,
transformations, exclusion criteria such as failed attention checks).
This also keeps the results readable: the plots and the variance
decomposition then show separately how much the estimates vary between
groups and how much they vary because of data processing.

Both can be used together. The data are then processed first and
subsetted afterwards, so an outlier rule is based on the whole sample
even in the models that are fitted to a subgroup.

## Ready-made choices

Writing functions requires some thought, which is a good thing: every
option should be one that you would have been willing to report as your
main analysis. For the most common decisions, however, `specr` provides
three functions that create the options for you. Each of them returns a
named list of functions, i.e., exactly what `data_choices` expects.

### Outliers

[`outlier_choices()`](https://masurp.github.io/specr/reference/data_choices.md)
creates one option per threshold. Three rules are available:

| Argument | A value is an outlier if it is… | Note |
|----|----|----|
| `sd = 3` | more than 3 standard deviations from the mean | common, but outliers inflate the standard deviation and can thereby hide themselves |
| `mad = 3` | more than 3 median absolute deviations from the median | robust against the outliers themselves |
| `iqr = 1.5` | more than 1.5 interquartile ranges below the first or above the third quartile | the rule used in boxplots |

\
`outliers`` ``<-`` `[`outlier_choices`](https://masurp.github.io/specr/reference/data_choices.md)`(``sd ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``2.5``, ``3``)``, mad ``=`` ``3``)`\
[`names`](https://rdrr.io/r/base/names.html)`(``outliers``)`\
`#> [1] "none"   "2.5 SD" "3 SD"   "3 MAD"`

There are no default thresholds: you have to say which rules you
consider defensible. By default, the option `"none"` (all values are
kept) is included (`none = FALSE` leaves it out), rows with outliers are
removed (`action = "winsorize"` sets the outliers to the threshold
instead and keeps the rows), and outliers are determined **in the
independent and the dependent variable of each specification**. A model
of `y2` therefore does not lose participants because of an extreme value
in `y1`. Other variables can be named with `vars`,
e.g. `vars = c("{x}", "{y}", "c1")`, where `{x}` and `{y}` stand for the
variables of each specification.

\
`specs`` ``<-`` `[`setup`](https://masurp.github.io/specr/reference/setup.md)`(``data ``=`` ``example_data``,`\
`               x ``=`` ``"x1"``,`\
`               y ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``"y1"``, ``"y2"``)``,`\
`               model ``=`` ``"lm"``,`\
`               controls ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``"c1"``, ``"c2"``)``,`\
`               data_choices ``=`` ``outliers``)`\
\
`results`` ``<-`` `[`specr`](https://masurp.github.io/specr/reference/specr.md)`(``specs``)`\
[`summary`](https://rdrr.io/r/base/summary.html)`(``results``, type ``=`` ``"curve"``, group ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``"y"``, ``"data_choices"``)``)`\
`#> ``# A tibble: 8 x 9`\
`#>   y     data_choices median     mad    min    max    q25    q75   obs`\
`#>   ``<chr>`` ``<chr>``         ``<dbl>``   ``<dbl>``  ``<dbl>``  ``<dbl>``  ``<dbl>``  ``<dbl>`` ``<dbl>`\
`#> ``1`` y1    2.5 SD        0.518 0.009``93``  0.507  0.529  0.513  0.522   974`\
`#> ``2`` y1    3 MAD         0.550 0.008``45``  0.541  0.560  0.547  0.554   989`\
`#> ``3`` y1    3 SD          0.551 0.008``61``  0.542  0.560  0.547  0.555   990`\
`#> ``4`` y1    none          0.607 0.013``1``   0.593  0.620  0.600  0.613  ``1``000`\
`#> ``5`` y2    2.5 SD       -``0.271`` 0.083``1``  -``0.329`` -``0.212`` -``0.326`` -``0.216``   975`\
`#> ``6`` y2    3 MAD        -``0.261`` 0.087``8``  -``0.324`` -``0.197`` -``0.318`` -``0.203``   993`\
`#> ``7`` y2    3 SD         -``0.261`` 0.087``8``  -``0.324`` -``0.197`` -``0.318`` -``0.203``   993`\
`#> ``8`` y2    none         -``0.271`` 0.092``3``  -``0.339`` -``0.204`` -``0.331`` -``0.212``  ``1``000`

Missing values are not treated as outliers, and variables with only two
values (e.g., dummy variables) are left as they are.

### Missing values

[`impute_choices()`](https://masurp.github.io/specr/reference/data_choices.md)
creates options for the treatment of missing values in the variables you
name. The example data have no missing values, so we remove some values
of the control variable `c1` first:

\
`d`` ``<-`` ``example_data`\
[`set.seed`](https://rdrr.io/r/base/Random.html)`(``42``)`\
`d``$``c1``[`[`sample`](https://rdrr.io/r/base/sample.html)`(`[`nrow`](https://rdrr.io/r/base/nrow.html)`(``d``)``, ``100``)``]`` ``<-`` ``NA`\
\
`specs`` ``<-`` `[`setup`](https://masurp.github.io/specr/reference/setup.md)`(``data ``=`` ``d``,`\
`               x ``=`` ``"x1"``,`\
`               y ``=`` ``"y1"``,`\
`               model ``=`` ``"lm"``,`\
`               controls ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``"c1"``, ``"c2"``)``,`\
`               complete_cases ``=`` ``FALSE``,`\
`               data_choices ``=`` `[`impute_choices`](https://masurp.github.io/specr/reference/data_choices.md)`(``"c1"``, `[`c`](https://rdrr.io/r/base/c.html)`(``"none"``, ``"median"``, ``"regression"``)``)``)`\
\
`results`` ``<-`` `[`specr`](https://masurp.github.io/specr/reference/specr.md)`(``specs``)`\
[`summary`](https://rdrr.io/r/base/summary.html)`(``results``, type ``=`` ``"curve"``, group ``=`` ``"data_choices"``)`\
`#> ``# A tibble: 3 x 8`\
`#>   data_choices median     mad   min   max   q25   q75   obs`\
`#>   ``<chr>``         ``<dbl>``   ``<dbl>`` ``<dbl>`` ``<dbl>`` ``<dbl>`` ``<dbl>`` ``<dbl>`\
`#> ``1`` median        0.608 0.010``9``  0.596 0.620 0.603 0.613  ``1``000`\
`#> ``2`` none          0.613 0.005``76`` 0.608 0.620 0.610 0.617   950`\
`#> ``3`` regression    0.608 0.011``7``  0.595 0.620 0.602 0.613  ``1``000`

With `"none"`, the missing values are left as they are, so that models
with `c1` drop these rows (this is why we set `complete_cases = FALSE`,
see below). With `"mean"` or `"median"`, every missing value of a
variable is replaced by the same value. With `"regression"`, it is
predicted from the other variables named in `vars` and from the
`predictors`, by default the independent variable of the specification.

**A word of caution.** All of these methods fill in a single value and
treat it as if it had been observed. Standard errors are therefore too
small, and mean or median imputation additionally weakens the
relationships of the imputed variable with all other variables. The
methods are included because they are widely used, and a specification
curve can show whether results depend on them. They are not recommended
as the only way of dealing with missing data. For multiple imputation,
the models of all imputed data sets have to be pooled within a custom
model function.

### Transformations

[`transform_choices()`](https://masurp.github.io/specr/reference/data_choices.md)
transforms the variables you name: `"log"`, `"log1p"` (the logarithm of
1 + the value, for variables that include zero), `"sqrt"`, or `"rank"`.
The variables keep their names, so that the formulas stay the same.

\
`d`` ``<-`` ``example_data`\
`d``$``income`` ``<-`` `[`exp`](https://rdrr.io/r/base/Log.html)`(``d``$``c3``)``    ``# a skewed control variable`\
\
`specs`` ``<-`` `[`setup`](https://masurp.github.io/specr/reference/setup.md)`(``data ``=`` ``d``,`\
`               x ``=`` ``"x1"``,`\
`               y ``=`` ``"y1"``,`\
`               model ``=`` ``"lm"``,`\
`               controls ``=`` ``"income"``,`\
`               data_choices ``=`` `[`transform_choices`](https://masurp.github.io/specr/reference/data_choices.md)`(``"income"``, `[`c`](https://rdrr.io/r/base/c.html)`(``"none"``, ``"log"``)``)``)`

Transforming a control variable changes what is controlled for, but not
what the estimate of interest means. This is different for the
independent or the dependent variable: after
`transform_choices("{x}", c("none", "log"))`, half of the estimates
would describe the change in `y` per unit of `x`, and the other half the
change per log unit. Such estimates cannot be ranked in one curve in a
meaningful way. If you want to include such choices, convert the
estimates into comparable effect sizes with
[`standardize_curve()`](https://masurp.github.io/specr/reference/standardize_curve.md)
(see
[`vignette("standardization")`](https://masurp.github.io/specr/articles/standardization.md)),
or inspect the results separately for each option.

## Combining several steps

Processing data usually involves several decisions. They can be passed
as a named list of steps, each with its own options. All options of all
steps are combined with each other, and the steps are applied in the
order in which they are listed.

\
`d`` ``<-`` ``example_data`\
[`set.seed`](https://rdrr.io/r/base/Random.html)`(``42``)`\
`d``$``c1``[`[`sample`](https://rdrr.io/r/base/sample.html)`(`[`nrow`](https://rdrr.io/r/base/nrow.html)`(``d``)``, ``100``)``]`` ``<-`` ``NA`\
\
`specs`` ``<-`` `[`setup`](https://masurp.github.io/specr/reference/setup.md)`(``data ``=`` ``d``,`\
`               x ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``"x1"``, ``"x2"``)``,`\
`               y ``=`` ``"y1"``,`\
`               model ``=`` ``"lm"``,`\
`               controls ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``"c1"``, ``"c2"``)``,`\
`               complete_cases ``=`` ``FALSE``,`\
`               data_choices ``=`` `[`list`](https://rdrr.io/r/base/list.html)`(`\
`                 missing  ``=`` `[`impute_choices`](https://masurp.github.io/specr/reference/data_choices.md)`(``"c1"``, `[`c`](https://rdrr.io/r/base/c.html)`(``"none"``, ``"regression"``)``)``,`\
`                 outliers ``=`` `[`outlier_choices`](https://masurp.github.io/specr/reference/data_choices.md)`(``sd ``=`` ``2.5``, mad ``=`` ``3``)``,`\
`                 sample   ``=`` `[`list`](https://rdrr.io/r/base/list.html)`(``all      ``=`` ``function``(``data``)`` ``data``,`\
`                                 no_young ``=`` ``function``(``data``)`` `[`filter`](https://dplyr.tidyverse.org/reference/filter.html)`(``data``, ``group1`` ``!=`` ``"young"``)``)``)``)`\
\
[`summary`](https://rdrr.io/r/base/summary.html)`(``specs``, rows ``=`` ``6``)`\
`#> Setup for the Specification Curve Analysis`\
`#> -------------------------------------------`\
`#> Class:                      specr.setup -- version: 1.1.0.9000 `\
`#> Number of specifications:   96 `\
`#> `\
`#> Specifications:`\
`#> `\
`#>   Independent variable:     x1, x2 `\
`#>   Dependent variable:       y1 `\
`#>   Models:                   lm `\
`#>   Covariates:               no covariates, c1, c2, c1 + c2 `\
`#>   Subsets analyses:         all `\
`#>   Data choices:             missing: none, regression `\
`#>   Data choices:             outliers: none, 2.5 SD, 3 MAD `\
`#>   Data choices:             sample: all, no_young `\
`#> `\
`#> Function used to extract parameters:`\
`#> `\
`#>   function (x) `\
`#> broom::tidy(x, conf.int = TRUE)`\
`#> <environment: namespace:specr>`\
`#> `\
`#> `\
`#> Head of specifications table (first 6 rows):`\
`#> `\
`#> ``# A tibble: 6 x 9`\
`#>   x     y     model controls      subsets missing outliers sample   formula    `\
`#>   ``<chr>`` ``<chr>`` ``<chr>`` ``<chr>``         ``<chr>``   ``<chr>``   ``<chr>``    ``<chr>``    ``<glue>``     `\
`#> ``1`` x1    y1    lm    no covariates all     none    none     all      y1 ~ x1 + 1`\
`#> ``2`` x1    y1    lm    no covariates all     none    none     no_young y1 ~ x1 + 1`\
`#> ``3`` x1    y1    lm    no covariates all     none    2.5 SD   all      y1 ~ x1 + 1`\
`#> ``4`` x1    y1    lm    no covariates all     none    2.5 SD   no_young y1 ~ x1 + 1`\
`#> ``5`` x1    y1    lm    no covariates all     none    3 MAD    all      y1 ~ x1 + 1`\
`#> ``6`` x1    y1    lm    no covariates all     none    3 MAD    no_young y1 ~ x1 + 1`

Here, missing values are imputed first, then outliers are removed, and
finally the sample is restricted. Each step has its own column in the
specifications. The order can matter: an outlier rule that is applied
after a log transformation removes different observations than the same
rule before it.

As the last step shows, ready-made and custom choices can be mixed
freely. A custom function can also be added to a ready-made step with
[`c()`](https://rdrr.io/r/base/c.html),
e.g. `c(outlier_choices(sd = 3), list(below_5 = function(data) filter(data, x1 < 5)))`.

\
`results`` ``<-`` `[`specr`](https://masurp.github.io/specr/reference/specr.md)`(``specs``)`\
[`plot`](https://rdrr.io/r/graphics/plot.default.html)`(``results``, choices ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``"x"``, ``"controls"``, ``"missing"``, ``"outliers"``, ``"sample"``)``)`

![](data-choices_files/figure-html/unnamed-chunk-11-1.png)

Because each step is a choice of its own, the variance decomposition
shows how much each of them matters compared to the other analytical
choices:

\
[`plot`](https://rdrr.io/r/graphics/plot.default.html)`(``results``, type ``=`` ``"variance"``)`\
`#>        grp vcov  icc percent`\
`#> 1 controls 0.00 0.00    0.20`\
`#> 2 outliers 0.00 0.01    1.45`\
`#> 3   sample 0.00 0.01    0.54`\
`#> 4  missing 0.00 0.00    0.00`\
`#> 5        x 0.05 0.97   97.30`\
`#> 6 Residual 0.00 0.01    0.51`

![](data-choices_files/figure-html/unnamed-chunk-12-1.png)

The garden of forking paths, too, now starts with the decisions about
the data:

\
[`plot`](https://rdrr.io/r/graphics/plot.default.html)`(``specs``)`

![](data-choices_files/figure-html/unnamed-chunk-13-1.png)

## Rules that depend on the specification

Sometimes a rule should refer to the variables of the model at hand.
Functions that have the arguments `x` and/or `y` (after the data)
receive the names of the independent and dependent variable of each
specification:

\
`# Remove the 1% highest values of the dependent variable of each model`\
`drop_top`` ``<-`` ``function``(``data``, ``y``)`` ``{`\
`  ``data``[``data``[[``y``]``]`` ``<`` `[`quantile`](https://rdrr.io/r/stats/quantile.html)`(``data``[[``y``]``]``, ``.99``)``, ``]`\
`}`\
\
`specs`` ``<-`` `[`setup`](https://masurp.github.io/specr/reference/setup.md)`(``data ``=`` ``example_data``,`\
`               x ``=`` ``"x1"``,`\
`               y ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``"y1"``, ``"y2"``)``,`\
`               model ``=`` ``"lm"``,`\
`               data_choices ``=`` `[`list`](https://rdrr.io/r/base/list.html)`(``all ``=`` ``function``(``data``)`` ``data``, drop_top ``=`` ``drop_top``)``)`\
\
[`specr`](https://masurp.github.io/specr/reference/specr.md)`(``specs``)`` `[`%>%`](https://magrittr.tidyverse.org/reference/pipe.html)\
`  `[`as_tibble`](https://tibble.tidyverse.org/reference/as_tibble.html)`(``)`` `[`%>%`](https://magrittr.tidyverse.org/reference/pipe.html)\
`  `[`select`](https://dplyr.tidyverse.org/reference/select.html)`(``y``, ``data_choices``, ``estimate``, ``fit_nobs``)`\
`#> ``# A tibble: 4 x 4`\
`#>   y     data_choices estimate fit_nobs`\
`#>   ``<chr>`` ``<chr>``           ``<dbl>``    ``<int>`\
`#> ``1`` y1    all             0.620     ``1``000`\
`#> ``2`` y1    drop_top        0.593      990`\
`#> ``3`` y2    all            -``0.328``     ``1``000`\
`#> ``4`` y2    drop_top       -``0.300``      990`

The ready-made choices use the same mechanism through the placeholders
`"{x}"` and `"{y}"`.

## Inference and effect sizes

Both
[`infer_curve()`](https://masurp.github.io/specr/reference/infer_curve.md)
and
[`standardize_curve()`](https://masurp.github.io/specr/reference/standardize_curve.md)
take the data choices into account. As usual, they need the
`specr.setup` object (or the original data) as second argument:

\
`specs`` ``<-`` `[`setup`](https://masurp.github.io/specr/reference/setup.md)`(``data ``=`` ``example_data``,`\
`               x ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``"x1"``, ``"x2"``)``,`\
`               y ``=`` ``"y1"``,`\
`               model ``=`` ``"lm"``,`\
`               controls ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``"c1"``, ``"c2"``)``,`\
`               data_choices ``=`` `[`outlier_choices`](https://masurp.github.io/specr/reference/data_choices.md)`(``sd ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``2.5``, ``3``)``)``)`\
\
`results`` ``<-`` `[`specr`](https://masurp.github.io/specr/reference/specr.md)`(``specs``)`\
\
[`set.seed`](https://rdrr.io/r/base/Random.html)`(``42``)`\
`inference`` ``<-`` `[`infer_curve`](https://masurp.github.io/specr/reference/infer_curve.md)`(``results``, ``specs``, n_samples ``=`` ``200``)``  ``# better 1,000 or more`\
[`summary`](https://rdrr.io/r/base/summary.html)`(``inference``)`\
`#> ``# A tibble: 3 x 6`\
`#>   statistic                    estimate null_lower null_upper p.value n_specs`\
`#>   ``<chr>``                           ``<dbl>``      ``<dbl>``      ``<dbl>``   ``<dbl>``   ``<int>`\
`#> ``1`` median                          0.389    -``0.058``8``     0.059``2`` 0.004``98``      24`\
`#> ``2`` share significant (positive)   24         0         12      0.004``98``      24`\
`#> ``3`` aggregated z                   52.9      -``8.00``       8.33   0.004``98``      24`

For the joint tests (see
[`vignette("inferences")`](https://masurp.github.io/specr/articles/inferences.md)),
[`infer_curve()`](https://masurp.github.io/specr/reference/infer_curve.md)
resamples rows of the original data and refits each specification on the
rows that belong to its version of the data. The processed data
themselves are kept as they are: an outlier rule, for example, is not
applied anew within each bootstrap sample. This has two consequences.

First,
[`infer_curve()`](https://masurp.github.io/specr/reference/infer_curve.md)
needs to know which original row each processed row stems from. It
determines this by itself for functions that keep, remove, reorder or
change rows. It stops with an error for functions that duplicate,
aggregate or reshape rows, or that change all columns of the data
regardless of their names.
[`specr()`](https://masurp.github.io/specr/reference/specr.md) and all
plots work in these cases, too; only the joint tests are not available.

Second, the tests take the processed data as given and do not reflect
the uncertainty of the processing itself (e.g., which observations
happened to exceed a threshold). In simulations without any true effect
(1,000 simulated data sets per scenario, see `dev/sim_calibration.R` in
the package repository), the tests nevertheless rejected the null
hypothesis about as often as they should at a significance level of 5%:
in 4-5% of the data sets if outliers were excluded by different rules,
in 3-4% if they were winsorized, in 4-6% if missing values in a control
variable were imputed, and in 4-5% if outlier rules, imputation and a
transformation were combined. These results hold for the ready-made
choices in linear models; for your own, more complex functions, they are
not guaranteed.

## Things to keep in mind

- **Only include defensible options.** Ready-made choices make it easy
  to add options nobody would defend as a main analysis. They then
  dilute the curve and make results look less robust (or more robust)
  than they are. The same rule applies as for all other choices: each
  specification should be a reasonable way of testing the same
  hypothesis.
- **Functions have to give the same result whenever they are called**,
  because the data are processed again by
  [`specr()`](https://masurp.github.io/specr/reference/specr.md),
  [`infer_curve()`](https://masurp.github.io/specr/reference/infer_curve.md)
  and
  [`standardize_curve()`](https://masurp.github.io/specr/reference/standardize_curve.md).
  If a function involves randomness (e.g., a random imputation), set a
  seed within the function.
- **Identical versions are flagged.** If two options result in the same
  data, for example because no value exceeds either of two thresholds,
  [`setup()`](https://masurp.github.io/specr/reference/setup.md) warns
  that their specifications are duplicates and count twice in the curve.
- **Missing values.** By default,
  [`setup()`](https://masurp.github.io/specr/reference/setup.md) warns
  if specifications that use the same version of the data are based on
  different observations. With `complete_cases = TRUE`, rows with
  missing values in any variable of any formula are removed *after* the
  data have been processed, i.e., within each version. Imputed values
  are thus kept.
- **Memory.**
  [`specr()`](https://masurp.github.io/specr/reference/specr.md) keeps
  one copy of the data per version. With rules that depend on the
  specification, this is one version per rule and combination of
  independent and dependent variable, which can add up for very large
  data sets.
- **Reporting.**
  [`report_curve()`](https://masurp.github.io/specr/reference/report_curve.md)
  and
  [`report_choices()`](https://masurp.github.io/specr/reference/report_choices.md)
  list the data choices with their labels (see
  [`vignette("reporting")`](https://masurp.github.io/specr/articles/reporting.md)),
  so choose labels that readers understand.

## References

Steegen, S., Tuerlinckx, F., Gelman, A., & Vanpaemel, W. (2016).
Increasing transparency through a multiverse analysis. *Perspectives on
Psychological Science, 11*(5), 702-712.
<https://doi.org/10.1177/1745691616658637>

Simonsohn, U., Simmons, J. P., & Nelson, L. D. (2020). Specification
curve analysis. *Nature Human Behaviour, 4*, 1208-1214.
<https://doi.org/10.1038/s41562-020-0912-z>
