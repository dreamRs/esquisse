# esquisse

**Try online : <https://dreamrs.shinyapps.io/esquisse/>**

This addin allows you to interactively explore your data by visualizing
it with the [ggplot2](https://github.com/tidyverse/ggplot2) package. It
allows you to draw bar plots, curves, scatter plots, histograms, boxplot
and [sf](https://github.com/r-spatial/sf) objects, then export the graph
or retrieve the code to reproduce the graph.

See online documentation :
<https://dreamrs.github.io/esquisse/index.html>

Use esquisse online : <https://dreamrs.shinyapps.io/esquisse/>

If you find bugs, please open an
[issue](https://github.com/dreamRs/esquisse/issues)

## Installation

Install from [CRAN](https://CRAN.R-project.org/package=esquisse) with :

``` r

install.packages("esquisse")
```

Or install development version from
[GitHub](https://github.com/dreamRs/esquisse) :

``` r

remotes::install_github("dreamRs/esquisse")
```

Then launch the addin via the RStudio menu or with
[`esquisse::esquisser()`](https://dreamrs.github.io/esquisse/reference/esquisser.md).

## esquisse addin

``` r

esquisse::esquisser()
# or with your data:
esquisse::esquisser(palmerpenguins::penguins)
```

![](reference/figures/esquisse.gif)

Above gif was made with ❤️ by [@mfanny](https://github.com/mfanny) and
cannot be removed, but in the meantime {esquisse} has evolved, the
latest version now looks like:

![](reference/figures/esquisse.png)

### Internationalization

Currently you can use {esquisse} in the following language:
![](reference/figures/i18n/gb.svg) english (default),
![](reference/figures/i18n/fr.svg) french,
![](reference/figures/i18n/mk.svg) macedonian,
![](reference/figures/i18n/br.svg)![](reference/figures/i18n/pt.svg)
brazilian portuguese, ![](reference/figures/i18n/al.svg) albanian,
![](reference/figures/i18n/cn.svg) chinese,
![](reference/figures/i18n/es.svg) spanish,
![](reference/figures/i18n/tr.svg) turkish,
![](reference/figures/i18n/kr.svg) korean,
![](reference/figures/i18n/pl.svg) polish,
![](reference/figures/i18n/ja.svg) japanese,
![](reference/figures/i18n/de.svg) german.

``` r

library(esquisse)
set_i18n("fr")
esquisser()
```

If you want another language to be supported, you can submit a Pull
Request to add a CSV file like the one used for french (file is located
in `inst/i18n` folder in the package, you can see it [here on
GitHub](https://github.com/dreamRs/esquisse/blob/master/inst/i18n/fr.csv)).

See [{datamods}
vignette](https://dreamrs.github.io/datamods/articles/i18n.html) for
more on this topic.
