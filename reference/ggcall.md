# Generate code to create a `ggplot2`

Generate code to create a `ggplot2`

## Usage

``` r
ggcall(
  data = NULL,
  mapping = NULL,
  geom = NULL,
  geom_args = list(),
  scales = NULL,
  scales_args = list(),
  coord = NULL,
  coord_args = list(),
  labs = list(),
  theme = NULL,
  theme_args = list(),
  facet = NULL,
  facet_row = NULL,
  facet_col = NULL,
  facet_args = list(),
  xlim = NULL,
  ylim = NULL
)
```

## Arguments

- data:

  Character. Name of the `data.frame`.

- mapping:

  List. Named list of aesthetics.

- geom:

  Character. Name of the geom to use (with or without "geom\_").

- geom_args:

  List. Arguments to use in the geom.

- scales:

  Character vector. Scale(s) to use (with or without "scale\_").

- scales_args:

  List. Arguments to use in scale(s), if `scales` is length \> 1, must
  be a named list with `scales` names.

- coord:

  Character. Coordinates to use (with or without "coord\_").

- coord_args:

  Arguments for coordinates function.

- labs:

  List. Named list of labels to use for title, subtitle, x & y axis,
  legends.

- theme:

  Character. Name of the theme to use (with or without "theme\_").

- theme_args:

  Named list. Arguments for
  [`ggplot2::theme()`](https://ggplot2.tidyverse.org/reference/theme.html).

- facet:

  Character vector. Names of variables to use in
  [ggplot2::facet_wrap](https://ggplot2.tidyverse.org/reference/facet_wrap.html).

- facet_row:

  Character vector. Names of row variables to use in
  [`ggplot2::facet_grid()`](https://ggplot2.tidyverse.org/reference/facet_grid.html).

- facet_col:

  Character vector. Names of col variables to use in
  [`ggplot2::facet_grid()`](https://ggplot2.tidyverse.org/reference/facet_grid.html).

- facet_args:

  Named list. Arguments for
  [`ggplot2::facet_wrap()`](https://ggplot2.tidyverse.org/reference/facet_wrap.html).

- xlim:

  A vector of length 2 representing limits on x-axis.

- ylim:

  A vector of length 2 representing limits on y-axis.

## Value

a `call` that can be evaluated with `eval`.

## Examples

``` r
# Default:
ggcall()
#> ggplot()

# With data and aes
ggcall("mtcars", list(x = "mpg", y = "wt"))
#> ggplot(mtcars) + aes(x = mpg, y = wt)

# Evaluate the call
library(ggplot2)
eval(ggcall("mtcars", list(x = "mpg", y = "wt")))



# With a geom:
ggcall(
  data = "mtcars",
  mapping = list(x = "mpg", y = "wt"),
  geom = "point"
)
#> ggplot(mtcars) + aes(x = mpg, y = wt) + geom_point()

# With options
ggcall(
  data = "mtcars",
  mapping = list(x = "hp", y = "cyl", fill = "color"),
  geom = "bar",
  coord = "flip",
  labs = list(title = "My title"),
  theme = "minimal",
  facet = c("gear", "carb"),
  theme_args = list(legend.position = "bottom")
)
#> ggplot(mtcars) + aes(x = hp, y = cyl, fill = color) + geom_bar() + 
#>     labs(title = "My title") + coord_flip() + theme_minimal() + 
#>     theme(legend.position = "bottom") + facet_wrap(vars(gear, 
#>     carb))

# Theme
ggcall(
  "mtcars", list(x = "mpg", y = "wt"),
  theme = "theme_minimal",
  theme_args = list(
    panel.ontop = TRUE,
    legend.title = rlang::expr(element_text(face = "bold"))
  )
)
#> ggplot(mtcars) + aes(x = mpg, y = wt) + theme_minimal() + theme(panel.ontop = TRUE, 
#>     legend.title = element_text(face = "bold"))

# Theme from other package than ggplot2
ggcall(
  "mtcars", list(x = "mpg", y = "wt"),
  theme = "ggthemes::theme_economist"
)
#> ggplot(mtcars) + aes(x = mpg, y = wt) + ggthemes::theme_economist()


# One scale
ggcall(
  data = "mtcars",
  mapping = list(x = "mpg", y = "wt", color = "qsec"),
  geom = "point",
  scales = "color_distiller",
  scales_args = list(palette = "Blues")
)
#> ggplot(mtcars) + aes(x = mpg, y = wt, color = qsec) + geom_point() + 
#>     scale_color_distiller(palette = "Blues")

# Two scales
ggcall(
  data = "mtcars",
  mapping = list(x = "mpg", y = "wt", color = "qsec", size = "qsec"),
  geom = "point",
  scales = c("color_distiller", "size_continuous"),
  scales_args = list(
    color_distiller = list(palette = "Greens"),
    size_continuous = list(range = c(1, 20))
  )
)
#> ggplot(mtcars) + aes(x = mpg, y = wt, color = qsec, size = qsec) + 
#>     geom_point() + scale_color_distiller(palette = "Greens") + 
#>     scale_size_continuous(range = c(1, 20))


# Coordinates
ggcall(
  data = "mtcars",
  mapping = list(x = "mpg", y = "wt"),
  geom = "point",
  coord = "fixed"
)
#> ggplot(mtcars) + aes(x = mpg, y = wt) + geom_point() + coord_fixed()
ggcall(
  data = "mtcars",
  mapping = list(x = "mpg", y = "wt"),
  geom = "point",
  coord = "fixed",
  coord_args = list(ratio = 5)
)
#> ggplot(mtcars) + aes(x = mpg, y = wt) + geom_point() + coord_fixed(ratio = 5)
```
