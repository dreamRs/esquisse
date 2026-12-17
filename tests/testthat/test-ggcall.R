context("test-ggcall")

test_that("ggcall works", {
  
  expression <- ggcall(
    data = "mtcars",
    mapping = list(x = "mpg", y = "wt"),
    geom = "point"
  )
  gg <- eval(expression)
  
  expect_is(expression, "call")
  expect_is(gg, "ggplot")
})

test_that("ggcall args works", {
  
  expression <- ggcall(
    data = "mtcars", 
    mapping = list(x = "carat", fill = "cut"), 
    geom = "histogram",
    coord = "flip", 
    labs = list(title = "My title"),
    scales = "fill_brewer",
    scales_args = list(palette = "Blues"),
    theme = "minimal", 
    facet = c("clarity"),
    theme_args = list(legend.position = "bottom")
  )
  expression <- deparse(expression)
  
  expect_true(any(grepl("geom_histogram", expression)))
  expect_true(any(grepl("coord_flip", expression)))
  expect_true(any(grepl("scale_fill_brewer", expression)))
  expect_true(any(grepl("theme_minimal", expression)))
  expect_true(any(grepl("facet_wrap", expression)))
  expect_true(any(grepl("labs", expression)))
})



test_that("esquisser produces runnable plot code for piped data", {
  skip_if_not_installed("magrittr")
  local_mocked_bindings(
    runGadget = function(app, server, viewer) server(NULL, NULL, NULL),
    esquisse_server = function(id, data_rv, name, ...) list(data = data_rv, name = name)
  )
  local_mocked_bindings(isAvailable = function(...) TRUE, .package = "rstudioapi")
  `%>%` <- magrittr::`%>%`

  inputs <- list(Titanic %>% as.data.frame() %>% esquisse::esquisser())
  if (getRversion() >= "4.1.0") {
    inputs[[2L]] <- eval(parse(text = "Titanic |> as.data.frame() |> esquisse::esquisser()"))
  }
  for (input in inputs) {
    code <- ggcall(
      data = input$name,
      mapping = list(x = "Sex", y = "Freq", fill = "Class"),
      geom = "col"
    )
    plot <- eval(code, envir = asNamespace("esquisse"))
    expect_identical(plot$data, input$data)
    expect_no_error(ggplot2::ggplot_build(plot))
  }
})


test_that("plot preview uses the data already loaded by esquisser", {
  source_data <- as.data.frame(Titanic)
  code <- ggcall(
    data = quote(stop("the data expression should not run in the preview")),
    mapping = list(x = "Sex", y = "Freq", fill = "Class"),
    geom = "col"
  )

  preview <- safe_ggplot(
    expr = set_plot_data(code, quote(esquisse_data)),
    data = list(esquisse_data = source_data),
    show_notification = "never"
  )

  expect_identical(preview$plot$data, source_data)
})


test_that("filtered plot code retains the original data expression", {
  skip_if_not_installed("magrittr")
  skip_if_not_installed("dplyr")
  data_expr <- quote(as.data.frame(Titanic))
  plot_call <- ggcall(
    data = data_expr,
    mapping = list(x = "Sex", y = "Freq", fill = "Class"),
    geom = "col"
  )
  filter_call <- quote(`as.data.frame(Titanic)` %>% filter(Sex == "Female"))
  inserted <- NULL
  local_mocked_bindings(
    getSourceEditorContext = function() list(id = "script"),
    insertText = function(text, id) inserted <<- text,
    .package = "rstudioapi"
  )

  shiny::testServer(controls_code_server, args = list(
    ggplot_rv = shiny::reactiveValues(call = plot_call, data_expr = data_expr),
    output_filter = list(expr = function() quote(Sex == "Female"), code = function() filter_call)
  ), {
    session$setInputs(insert_code = 2L)
    expect_match(output$code$html, "as.data.frame", fixed = TRUE)
  })

  code <- parse(text = inserted)
  env <- new.env(parent = asNamespace("esquisse"))
  env$`%>%` <- magrittr::`%>%`
  env$filter <- dplyr::filter
  plot <- eval(code, envir = env)
  expect_true(all(plot$data$Sex == "Female"))
  expect_equal(nrow(plot$data), nrow(subset(as.data.frame(Titanic), Sex == "Female")))
})
