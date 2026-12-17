
#' Controls for showing code
#'
#'
#' @param id Module ID.
#'
#' @noRd
#'
controls_code_ui <- function(id, insert_code = FALSE) {

  ns <- NS(id)

  tagList(
    tags$b(i18n("Code:")),
    tags$button(
      class = "btn btn-link btn-xs pull-right float-end btn-copy-code p-0",
      ph("copy"), i18n("Copy to clipboard"),
      `data-clipboard-target` = paste0("#", ns("code"))
    ),
    tags$div(class = "clearfix"),
    tags$script("$(function() {new ClipboardJS('.btn-copy-code');});"),
    uiOutput(outputId = ns("code")),
    # tags$textarea(id = ns("holderCode"), style = "display: none;"),
    if (insert_code) {
      actionLink(
        inputId = ns("insert_code"),
        label = tagList(ph("arrow-circle-left"), i18n("Insert code in script"))
      )
    },
    tags$br()
  )
}



controls_code_server <- function(id, ggplot_rv, output_filter) {
  moduleServer(
    id = id,
    function(input, output, session) {

      filtered_plot_code <- function() {
        filter_call <- output_filter$code()
        if (is.call(ggplot_rv$data_expr)) {
          filter_call <- set_filter_data(filter_call, ggplot_rv$data_expr)
        }
        plot_call <- set_plot_data(req(ggplot_rv$call), NULL)
        paste(
          paste(deparse(filter_call, width.cutoff = 100L), collapse = "\n"),
          paste(deparse(plot_call, width.cutoff = 100L), collapse = "\n"),
          sep = " %>%\n"
        )
      }

      observeEvent(input$insert_code, {
        context <- rstudioapi::getSourceEditorContext()
        if (!is.null(output_filter$expr()) && !isTRUE(input$disable_filters)) {
          code <- filtered_plot_code()
          libraries <- "library(dplyr)\nlibrary(ggplot2)"
        } else {
          code <- ggplot_rv$code
          libraries <- "library(ggplot2)"
        }
        if (input$insert_code == 1) {
          code <- paste(libraries, code, sep = "\n\n")
        }
        rstudioapi::insertText(text = paste0("\n", code, "\n"), id = context$id)
      })

      output$code <- renderUI({
        code <- if (!is.null(output_filter$expr()) && !isTRUE(input$disable_filters)) {
          filtered_plot_code()
        } else if (is.call(ggplot_rv$data_expr)) {
          ggplot_rv$code
        } else {
          style_code(ggplot_rv$call %||% ggplot_rv$code)
        }
        HTML(downlit::highlight(code, pre_class = "esquisse-code", code = TRUE, classes = downlit::classes_pandoc()))
      })

    }
  )
}


set_plot_data <- function(plot_call, data) {
  if (is_call(plot_call, "+")) {
    plot_call[[2L]] <- set_plot_data(plot_call[[2L]], data)
  } else if (is.null(data)) {
    return(expr(ggplot()))
  } else {
    plot_call[[2L]] <- data
  }
  plot_call
}

set_filter_data <- function(filter_call, data) {
  if (!is_call(filter_call, "%>%")) {
    return(data)
  }
  filter_call[[2L]] <- set_filter_data(filter_call[[2L]], data)
  filter_call
}

