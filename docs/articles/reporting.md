# Reporting a specification curve analysis

A specification curve analysis summarizes many models at once. Readers
can only evaluate it if they know which analytical choices were
considered, how many specifications resulted from them, and what
happened to specifications that could not be estimated. `specr` includes
two functions that help to report this information:
[`report_choices()`](https://masurp.github.io/specr/reference/report_choices.md)
creates a table of all analytical choices, and
[`report_curve()`](https://masurp.github.io/specr/reference/report_curve.md)
writes a first draft of the methods and results paragraphs. This
vignette follows an analysis from the preregistration to the paper.

\
[`library`](https://rdrr.io/r/base/library.html)`(`[`specr`](https://masurp.github.io/specr/)`)`

## Before the analysis: Preregistration

The specifications can be defined before any model is fitted.
[`setup()`](https://masurp.github.io/specr/reference/setup.md) only
requires a data set that contains the variables, so a pilot or simulated
data set works as well.

\
`specs`` ``<-`` `[`setup`](https://masurp.github.io/specr/reference/setup.md)`(``data ``=`` ``example_data``,`\
`               x ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``"x1"``, ``"x2"``)``,`\
`               y ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``"y1"``, ``"y2"``)``,`\
`               model ``=`` ``"lm"``,`\
`               controls ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``"c1"``, ``"c2"``)``,`\
`               subsets ``=`` `[`list`](https://rdrr.io/r/base/list.html)`(``group2 ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``"female"``, ``"male"``)``)``)`

If it is given a setup,
[`report_curve()`](https://masurp.github.io/specr/reference/report_curve.md)
writes a methods paragraph in future tense:

\
[`report_curve`](https://masurp.github.io/specr/reference/report_curve.md)`(``specs``)`\
`#> Methods`\
`#> `\
`#> We will conduct a specification curve analysis (Simonsohn et al., 2020) with the R`\
`#> package specr (version 1.1.0.9000; Masur & Scharkow). The analysis will include 48`\
`#> specifications, resulting from the combination of 2 independent variables (x1 and`\
`#> x2), 2 dependent variables (y1 and y2), one type of model (lm), 4 different sets of`\
`#> control variables (based on c1 and c2, including a set without any control`\
`#> variables), and 3 subsets of the data (all, female, and male).`

With the argument `labels`, the names of the variables can be replaced
by descriptions that readers understand. The same labels can be used in
[`report_choices()`](https://masurp.github.io/specr/reference/report_choices.md)
and
[`explore_curve()`](https://masurp.github.io/specr/reference/explore_curve.md).

\
`labels`` ``<-`` `[`c`](https://rdrr.io/r/base/c.html)`(``x1 ``=`` ``"social media use"``, x2 ``=`` ``"messenger use"``,`\
`            y1 ``=`` ``"life satisfaction"``, y2 ``=`` ``"positive affect"``,`\
`            c1 ``=`` ``"age"``, c2 ``=`` ``"income"``)`\
\
[`report_curve`](https://masurp.github.io/specr/reference/report_curve.md)`(``specs``, labels ``=`` ``labels``)`\
`#> Methods`\
`#> `\
`#> We will conduct a specification curve analysis (Simonsohn et al., 2020) with the R`\
`#> package specr (version 1.1.0.9000; Masur & Scharkow). The analysis will include 48`\
`#> specifications, resulting from the combination of 2 independent variables (social`\
`#> media use and messenger use), 2 dependent variables (life satisfaction and positive`\
`#> affect), one type of model (lm), 4 different sets of control variables (based on age`\
`#> and income, including a set without any control variables), and 3 subsets of the`\
`#> data (all, female, and male).`

[`report_choices()`](https://masurp.github.io/specr/reference/report_choices.md)
lists every option and the number of specifications that include it.
Such a table is a good place to add a justification for each choice:

\
`choices`` ``<-`` `[`report_choices`](https://masurp.github.io/specr/reference/report_choices.md)`(``specs``, labels ``=`` ``labels``)`\
`choices``$``justification`` ``<-`` ``""``     ``# to be filled in`\
`knitr``::`[`kable`](https://rdrr.io/pkg/knitr/man/kable.html)`(``choices``)`

| choice               | option            | n_specs | justification |
|:---------------------|:------------------|--------:|:--------------|
| Independent variable | social media use  |      24 |               |
| Independent variable | messenger use     |      24 |               |
| Dependent variable   | life satisfaction |      24 |               |
| Dependent variable   | positive affect   |      24 |               |
| Model                | lm                |      48 |               |
| Controls             | no covariates     |      12 |               |
| Controls             | age               |      12 |               |
| Controls             | income            |      12 |               |
| Controls             | age + income      |      12 |               |
| Subsets              | all               |      16 |               |
| Subsets              | female            |      16 |               |
| Subsets              | male              |      16 |               |

## After the analysis: Methods and results

We run the analysis and, if it is part of the plan, the joint tests (see
[`vignette("inferences")`](https://masurp.github.io/specr/articles/inferences.md)
for when these are appropriate). At least 1,000 bootstrap samples should
be used for results that are reported.

\
`results`` ``<-`` `[`specr`](https://masurp.github.io/specr/reference/specr.md)`(``specs``)`\
\
[`set.seed`](https://rdrr.io/r/base/Random.html)`(``42``)`\
`inference`` ``<-`` `[`infer_curve`](https://masurp.github.io/specr/reference/infer_curve.md)`(``results``, ``specs``, n_samples ``=`` ``1000``)`

The report now includes a methods paragraph in past tense and a results
paragraph:

\
[`report_curve`](https://masurp.github.io/specr/reference/report_curve.md)`(``results``, ``inference``, labels ``=`` ``labels``)`\
`#> Methods`\
`#> `\
`#> We conducted a specification curve analysis (Simonsohn et al., 2020) with the R`\
`#> package specr (version 1.1.0.9000; Masur & Scharkow). The analysis included 48`\
`#> specifications, resulting from the combination of 2 independent variables (social`\
`#> media use and messenger use), 2 dependent variables (life satisfaction and positive`\
`#> affect), one type of model (lm), 4 different sets of control variables (based on age`\
`#> and income, including a set without any control variables), and 3 subsets of the`\
`#> data (all, female, and male). Sample sizes ranged from 500 to 1,000 observations. To`\
`#> test whether the curve as a whole was inconsistent with the null hypothesis of no`\
`#> effect in any specification, we compared it with curves from 1,000 bootstrap samples`\
`#> in which the null hypothesis was true by construction (two-sided tests).`\
`#> `\
`#> Results`\
`#> `\
`#> The median estimate across 48 specifications was 0.14 (interquartile range: -0.17 to`\
`#> 0.36; range: -0.37 to 0.63). At an alpha level of .05, 24 (50.0%) of the estimates`\
`#> were significantly positive, 16 (33.3%) significantly negative, and 8 (16.7%) not`\
`#> significant. The joint tests across all specifications yielded p < .001 for the`\
`#> median estimate, p < .001 for the number of significant specifications in the`\
`#> dominant direction, and p < .001 for the aggregated z-value (Stouffer's Z = 22.17).`

The joint tests are only reported if the result of
[`infer_curve()`](https://masurp.github.io/specr/reference/infer_curve.md)
is provided.
[`report_curve()`](https://masurp.github.io/specr/reference/report_curve.md)
checks whether it belongs to the same specifications. If the direction
of the effect was predicted in advance, use `direction = "greater"` or
`direction = "less"`.

[`report_choices()`](https://masurp.github.io/specr/reference/report_choices.md)
additionally summarizes the estimates for each option, including the
number of significant positive and negative estimates:

\
`knitr``::`[`kable`](https://rdrr.io/pkg/knitr/man/kable.html)`(`[`report_choices`](https://masurp.github.io/specr/reference/report_choices.md)`(``results``, labels ``=`` ``labels``)``, digits ``=`` ``2``)`

| choice | option | n_specs | median | min | max | n_positive | n_negative |
|:---|:---|---:|---:|---:|---:|---:|---:|
| Independent variable | social media use | 24 | 0.20 | -0.37 | 0.63 | 12 | 12 |
| Independent variable | messenger use | 24 | 0.14 | -0.16 | 0.28 | 12 | 4 |
| Dependent variable | life satisfaction | 24 | 0.44 | 0.20 | 0.63 | 24 | 0 |
| Dependent variable | positive affect | 24 | -0.18 | -0.37 | 0.08 | 0 | 16 |
| Model | lm | 48 | 0.14 | -0.37 | 0.63 | 24 | 16 |
| Controls | no covariates | 12 | 0.11 | -0.36 | 0.63 | 6 | 5 |
| Controls | age | 12 | 0.09 | -0.37 | 0.61 | 6 | 5 |
| Controls | income | 12 | 0.15 | -0.21 | 0.62 | 6 | 3 |
| Controls | age + income | 12 | 0.14 | -0.22 | 0.60 | 6 | 3 |
| Subsets | all | 16 | 0.14 | -0.34 | 0.62 | 8 | 6 |
| Subsets | female | 16 | 0.17 | -0.31 | 0.61 | 8 | 4 |
| Subsets | male | 16 | 0.12 | -0.37 | 0.63 | 8 | 6 |

The figure of the specification curve complements both (see
[`vignette("custom-plot")`](https://masurp.github.io/specr/articles/custom-plot.md)
for how to adapt it):

\
[`plot`](https://rdrr.io/r/graphics/plot.default.html)`(``results``)`

![](reporting_files/figure-html/unnamed-chunk-9-1.png)

## Using the text in a manuscript

The report is a character vector with the elements `methods` and
`results`. In Quarto or R Markdown, both can be included in the text
with inline code, so that they are updated whenever the analysis
changes:

```` default
```{r}
report <- report_curve(results, inference, labels = labels)
```

`r report[["methods"]]`

`r report[["results"]]`
````

For other word processors, the text can be saved to a file:

\
`report`` ``<-`` `[`report_curve`](https://masurp.github.io/specr/reference/report_curve.md)`(``results``, ``inference``, labels ``=`` ``labels``)`\
[`writeLines`](https://rdrr.io/r/base/writeLines.html)`(`[`paste`](https://rdrr.io/r/base/paste.html)`(``report``, collapse ``=`` ``"\n\n"``)``, ``"report.txt"``)`

Please treat the text as a draft. The function can describe which
specifications were included, but not why.

## Missing values, failed models, and effect sizes

Some decisions and problems that readers should know about are mentioned
automatically. In this example, 100 values of a control variable are
missing. We only use complete cases, and one type of model fails for
some of the specifications:

\
`d`` ``<-`` ``example_data`\
`d``$``c1``[``1``:``100``]`` ``<-`` ``NA`\
\
`# A model that cannot be fitted with c2 (for illustration)`\
`fragile`` ``<-`` ``function``(``formula``, ``data``)`` ``{`\
`  ``if`` ``(`[`grepl`](https://rdrr.io/r/base/grep.html)`(``"c2"``, ``formula``)``)`` `[`stop`](https://rdrr.io/r/base/stop.html)`(``"did not converge"``)`\
`  `[`lm`](https://rdrr.io/r/stats/lm.html)`(``formula``, data ``=`` ``data``)`\
`}`\
\
`specs_2`` ``<-`` `[`setup`](https://masurp.github.io/specr/reference/setup.md)`(``data ``=`` ``d``,`\
`                 x ``=`` ``"x1"``,`\
`                 y ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``"y1"``, ``"y2"``)``,`\
`                 model ``=`` `[`list`](https://rdrr.io/r/base/list.html)`(``ols ``=`` ``lm``, fragile ``=`` ``fragile``)``,`\
`                 controls ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``"c1"``, ``"c2"``)``,`\
`                 complete_cases ``=`` ``TRUE``)`\
`#> complete_cases = TRUE: 100 of 1000 rows with missing values are removed for all specifications.`\
\
`results_2`` ``<-`` `[`specr`](https://masurp.github.io/specr/reference/specr.md)`(``specs_2``)`\
`#> Warning: 4 of 16 specification(s) could not be fitted and were dropped. First error:`\
`` #> did not converge (fragile: y1 ~ x1 + c2). See `$failed` of the results for all ``\
`#> errors.`

The report contains the number of excluded observations and failed
specifications. If the estimates were standardized (see
[`vignette("standardization")`](https://masurp.github.io/specr/articles/standardization.md)),
the type of effect size is named as well:

\
[`report_curve`](https://masurp.github.io/specr/reference/report_curve.md)`(`[`standardize_curve`](https://masurp.github.io/specr/reference/standardize_curve.md)`(``results_2``, ``specs_2``)``)`\
`#> Methods`\
`#> `\
`#> We conducted a specification curve analysis (Simonsohn et al., 2020) with the R`\
`#> package specr (version 1.1.0.9000; Masur & Scharkow). The analysis included 16`\
`#> specifications, resulting from the combination of one independent variable (x1), 2`\
`#> dependent variables (y1 and y2), 2 types of models (ols and fragile), and 4`\
`#> different sets of control variables (based on c1 and c2, including a set without any`\
`#> control variables). 4 specifications could not be estimated and were excluded, so`\
`#> that the results are based on 12 specifications. 100 observations with missing`\
`#> values were excluded, so that all specifications were based on the same observations`\
`#> (apart from subsets). Each specification was based on 900 observations. Estimates`\
`#> were converted into standardized regression coefficients.`\
`#> `\
`#> Results`\
`#> `\
`#> The median standardized regression coefficient across 12 specifications was 0.14`\
`#> (interquartile range: -0.24 to 0.43; range: -0.25 to 0.44). At an alpha level of`\
`#> .05, 6 (50.0%) of the estimates were significantly positive, 6 (50.0%) significantly`\
`#> negative, and 0 (0.0%) not significant.`

Which specifications failed, and why, is listed in the results:

\
`results_2``$``failed``[`[`c`](https://rdrr.io/r/base/c.html)`(``"y"``, ``"model"``, ``"controls"``, ``"error"``)``]`\
`#> ``# A tibble: 4 x 4`\
`#>   y     model   controls error           `\
`#>   ``<chr>`` ``<chr>``   ``<chr>``    ``<chr>``           `\
`#> ``1`` y1    fragile c2       did not converge`\
`#> ``2`` y1    fragile c1 + c2  did not converge`\
`#> ``3`` y2    fragile c2       did not converge`\
`#> ``4`` y2    fragile c1 + c2  did not converge`

If models fail systematically, as here, the remaining curve is not a
neutral selection of all specifications. This should be discussed in the
paper.

## Checklist

A report of a specification curve analysis should answer the following
questions.

**Covered by
[`report_curve()`](https://masurp.github.io/specr/reference/report_curve.md)
and
[`report_choices()`](https://masurp.github.io/specr/reference/report_choices.md):**

- Which analytical choices were considered, and which options did each
  of them have?
- How many specifications were estimated?
- Did models fail, and how many observations were excluded with
  `complete_cases = TRUE`?
- What are the median and the range of the estimates?
- How many estimates were significant, and in which direction?

**To be added by hand:**

- Why are the options of each choice defensible alternatives?
- Which choices were held constant, and why?
- Was the set of specifications defined before the results were known
  (e.g., preregistered)?
- If possible combinations were left out or models failed: why?
- In which unit are the estimates, and how large are they in substantive
  terms?
- Which choices are responsible for the differences between the
  estimates? (`plot(results, type = "variance")` and
  [`report_choices()`](https://masurp.github.io/specr/reference/report_choices.md)
  help to describe this.)
- If joint tests are reported: are the specifications really equivalent
  alternatives (Del Giudice & Gangestad, 2021)?

## References

- Del Giudice, M., & Gangestad, S. W. (2021). A traveler’s guide to the
  multiverse: Promises, pitfalls, and a framework for the evaluation of
  analytic decisions. *Advances in Methods and Practices in
  Psychological Science, 4*(1).
  <https://doi.org/10.1177/2515245920954925>

- Simonsohn, U., Simmons, J.P. & Nelson, L.D. (2020). Specification
  curve analysis. *Nature Human Behaviour, 4*, 1208-1214.
  <https://doi.org/10.1038/s41562-020-0912-z>
