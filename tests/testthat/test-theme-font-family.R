test_that("the theme controls keep a selected font family in the plot call", {
  shiny::testServer(controls_theme_server, {
    expect_null(inputs_r()$text)

    session$setInputs(font_family = "Times New Roman")
    expect_identical(inputs_r()$text, quote(element_text(family = "Times New Roman")))

    plot_call <- ggcall(
      data = "mtcars",
      mapping = list(x = "mpg", y = "wt"),
      geom = "point",
      theme = "minimal",
      theme_args = list(text = inputs_r()$text)
    )
    plot <- eval(plot_call, envir = asNamespace("ggplot2"))
    expect_identical(plot$theme$text$family, "Times New Roman")

    session$setInputs(font_family = "")
    expect_null(inputs_r()$text)
  })
})
