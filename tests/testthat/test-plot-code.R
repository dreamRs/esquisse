test_that("plot code applies variable updates before filters", {
  source_data <- iris
  updates <- list(
    quote(rename(length = Sepal.Length)),
    quote(rename(`sepal + length` = length) %>% select(`sepal + length`, Species))
  )
  filters <- quote(source_data %>% filter(`sepal + length` > 5) %>% filter(Species == "setosa"))
  plot_call <- ggcall("source_data", list(x = "sepal + length"), geom = "histogram")
  evaluation <- list2env(list(
    source_data = source_data,
    `%>%` = dplyr::`%>%`,
    filter = dplyr::filter,
    rename = dplyr::rename,
    select = dplyr::select
  ), parent = environment())

  updated_call <- plot_with_data_steps(plot_call, updates, filters)
  plot <- eval(parse(text = style_code(updated_call)), evaluation)
  expect_identical(names(plot$data), c("sepal + length", "Species"))
  selected <- source_data$Sepal.Length > 5 & source_data$Species == "setosa"
  expect_identical(plot$data[["sepal + length"]], source_data$Sepal.Length[selected])
  expect_error(ggplot2::ggplot_build(plot), NA)

  unfiltered <- eval(plot_with_data_steps(plot_call, updates), evaluation)
  expect_identical(unfiltered$data[["sepal + length"]], source_data$Sepal.Length)
  expect_identical(plot_with_data_steps(plot_call, list()), plot_call)
})

test_that("the code panel keeps consecutive variable updates for the current dataset", {
  skip_if_not_installed("shiny", minimum_version = "1.5.0")
  imported_data <- iris
  attr(imported_data, "code") <- quote(rename(Sepal.Length = length))
  source_data <- shiny::reactiveValues(data = imported_data, name = "iris")

  shiny::testServer(esquisse_server, args = list(data_rv = source_data, import_from = NULL), {
    session$flushReact()
    submit_names <- function(old, new, step) {
      fields <- data.frame(
        rowKey = seq_along(old),
        name = old,
        name_toset = new,
        class_toset = "Select new class"
      )
      session$setInputs(`update_variable-mod-table_data` = fields)
      session$setInputs(`update_variable-mod-validate` = step)
    }

    changed_names <- c("length", names(iris)[-1L])
    final_names <- c("sepal + length", names(iris)[-1L])
    submit_names(names(iris), names(iris), 1L)
    expect_length(data_chart$updates, 0L)
    submit_names(names(iris), changed_names, 2L)
    submit_names(changed_names, final_names, 3L)
    submit_names(final_names, final_names, 4L)
    expect_identical(names(data_chart$data), final_names)
    expect_length(data_chart$updates, 2L)

    ggplotCall$call <- ggcall("iris", list(x = "sepal + length"), geom = "histogram")
    session$flushReact()
    code <- as.character(output[["controls-code-code"]]$html)
    expect_match(code, "rename", fixed = TRUE)
    expect_match(code, "sepal + length", fixed = TRUE)

    source_data$name <- "mtcars"
    source_data$data <- mtcars
    session$flushReact()
    expect_identical(names(data_chart$data), names(mtcars))
    expect_length(data_chart$updates, 0L)
  })
})
