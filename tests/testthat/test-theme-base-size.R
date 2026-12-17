test_that("the theme controls include the base text size in the plot call", {
  shiny::testServer(controls_theme_server, {
    session$setInputs(theme = "theme_bw", base_size = 20)
    expect_equal(inputs_r()$base_size, 20)

    make_plot_call <- function() {
      ggcall(
        data = "mtcars", mapping = list(x = "mpg", y = "wt", colour = "cyl"),
        geom = "point", theme = inputs_r()$theme,
        theme_base_size = inputs_r()$base_size
      )
    }
    sized <- make_plot_call()
    expect_match(paste(deparse(sized), collapse = " "), "theme_bw(base_size = 20)", fixed = TRUE)
    plot <- eval(sized, envir = asNamespace("ggplot2"))
    axis_size <- ggplot2::calc_element("axis.text.x", plot$theme)$size
    legend_size <- ggplot2::calc_element("legend.text", plot$theme)$size

    session$setInputs(base_size = NA_real_)
    default <- make_plot_call()
    expect_match(paste(deparse(default), collapse = " "), "theme_bw()", fixed = TRUE)
    plot <- eval(default, envir = asNamespace("ggplot2"))
    expect_gt(axis_size, ggplot2::calc_element("axis.text.x", plot$theme)$size)
    expect_gt(legend_size, ggplot2::calc_element("legend.text", plot$theme)$size)
  })
})

test_that("base size respects theme constructors and theme overrides", {
  make_plot_call <- function(theme, size = NULL) {
    ggcall(
      data = "mtcars", mapping = list(x = "mpg", y = "wt"), geom = "point",
      theme = theme, theme_base_size = size,
      theme_args = list(axis.text.x = quote(element_text(size = 8)))
    )
  }
  supported <- make_plot_call("ggplot2::theme_gray", 24)
  plot <- eval(supported, envir = asNamespace("ggplot2"))
  expect_equal(plot$theme$text$size, 24)
  expect_equal(ggplot2::calc_element("axis.text.x", plot$theme)$size, 8)
  expect_identical(make_plot_call("ggplot2::theme_get", 24), make_plot_call("ggplot2::theme_get"))
  expect_identical(make_plot_call("bw", -1), make_plot_call("bw"))
})
