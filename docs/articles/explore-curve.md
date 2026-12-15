# Exploring the specification curve interactively

A specification curve shows *how much* the results vary across
analytical choices. The choice panel below the curve also hints at
*why*: it shows which options the specifications at either end of the
curve use. With many choices and options, however, these patterns are
hard to read from a static plot. Does the effect only turn significant
for one dependent variable? Does it disappear once a certain control
variable is added? Is one subset driving the results?

The function
[`explore_curve()`](https://masurp.github.io/specr/reference/explore_curve.md)
(available in the development version of specr) answers such questions
interactively. It writes the results of
[`specr()`](https://masurp.github.io/specr/reference/specr.md) to an
HTML page and opens it in the web browser. On this page, every option of
every analytical choice can be switched on and off. The curve then only
shows the specifications that use the selected options, and the summary
below the curve (number of specifications, median estimate, and the
share of positive, non-significant, and negative estimates) is updated
accordingly.

## Try it

The page below was created with
[`explore_curve()`](https://masurp.github.io/specr/reference/explore_curve.md)
from the 192 specifications of the [visualization
vignette](https://masurp.github.io/specr/articles/custom-plot.md).
Switch options on and off, shift-click (or double-click) an option to
keep only this option, and hover over the curve to see the details of
each specification. You can also [open the page in its own
window](https://masurp.github.io/specr/explore-curve-demo.md).

## Creating the page

We set up and run the specifications as usual.

\
[`library`](https://rdrr.io/r/base/library.html)`(`[`specr`](https://masurp.github.io/specr/)`)`\
\
`specs`` ``<-`` `[`setup`](https://masurp.github.io/specr/reference/setup.md)`(``data ``=`` ``example_data``,`\
`               y ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``"y1"``, ``"y2"``)``,`\
`               x ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``"x1"``, ``"x2"``)``,`\
`               model ``=`` ``"lm"``,`\
`               controls ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``"c1"``, ``"c2"``)``,`\
`               subsets ``=`` `[`list`](https://rdrr.io/r/base/list.html)`(``group1 ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``"young"``, ``"middle"``, ``"old"``)``,`\
`                              group2 ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``"female"``, ``"male"``)``)``)`\
\
`results`` ``<-`` `[`specr`](https://masurp.github.io/specr/reference/specr.md)`(``specs``)`

Then, a single call writes the page to a temporary file and opens it in
the browser.

\
[`explore_curve`](https://masurp.github.io/specr/reference/explore_curve.md)`(``results``)`

As with [`plot()`](https://rdrr.io/r/graphics/plot.default.html),
specifications whose confidence interval lies above the null value
(argument `null`, zero by default) are shown in blue, those whose
interval lies below in red, and all others in grey. The curve can be
sorted in descending order with `desc = TRUE`.

## Choosing and labelling the choices

By default, all analytical choices of
[`setup()`](https://masurp.github.io/specr/reference/setup.md) that have
more than one option can be switched on and off (`x`, `y`, `model`,
`controls`, and `subsets`). The argument `choices` selects others. For
example, instead of the combined subsets (e.g., “young & female”), we
can use the single subset variables:

\
[`explore_curve`](https://masurp.github.io/specr/reference/explore_curve.md)`(``results``, choices ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``"x"``, ``"y"``, ``"controls"``, ``"group1"``, ``"group2"``)``)`

Variable names are often not self-explanatory. The argument `labels`
gives labels for options and choices. Combinations of control variables
(e.g., “c1 + c2”) and subsets are labelled part by part.

\
[`explore_curve`](https://masurp.github.io/specr/reference/explore_curve.md)`(``results``,`\
`              labels ``=`` `[`c`](https://rdrr.io/r/base/c.html)`(``x1 ``=`` ``"Media use"``, x2 ``=`` ``"Social media use"``,`\
`                         c1 ``=`` ``"Age"``, c2 ``=`` ``"Education"``)``,`\
`              title ``=`` ``"Media use and well-being"``,`\
`              ylab ``=`` ``"Unstandardized estimate"``)`

## Saving and sharing the page

The page is a single file that contains the results and everything
needed to display them. It needs no internet connection and no R
session, so it can be sent to co-authors, added to the supplementary
materials of a paper, or shown in a presentation. To keep it, give a
file name:

\
[`explore_curve`](https://masurp.github.io/specr/reference/explore_curve.md)`(``results``, file ``=`` ``"specification-curve.html"``)`

The page can also be adapted through its address. For example,
`specification-curve.html?x=x1&controls=c1,c2` opens it with only these
options switched on, `?hl=12` highlights the 12th specification, `?dark`
and `?light` choose the background, and
[`?compact`](https://purrr.tidyverse.org/reference/keep.html) hides the
title and the footnote (e.g., to embed the page in slides).
