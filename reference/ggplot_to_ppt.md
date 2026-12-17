# Utility to export ggplot objects to PowerPoint

You can use the RStudio addin to interactively select ggplot objects, or
directly pass their names to the function.

## Usage

``` r
ggplot_to_ppt(gg = NULL)
```

## Arguments

- gg:

  character. Name(s) of ggplot object(s), if NULL, launch the Shiny
  gadget.

## Value

Path to the temporary PowerPoint file.

## Examples

``` r

# Shiny gadget
if (interactive()) {

ggplot_to_ppt()



# Or with an object's name
library(ggplot2)
p <- ggplot(iris) +
  geom_point(aes(Sepal.Length, Sepal.Width))

ggplot_to_ppt("p")

}
```
