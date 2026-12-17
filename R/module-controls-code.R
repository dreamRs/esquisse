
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



controls_code_server <- function(id, ggplot_rv, output_filter, filters_enabled, data_updates) {
  moduleServer(
    id = id,
    function(input, output, session) {

      filters <- reactive({
        if (filters_enabled() && !is.null(output_filter$expr())) {
          output_filter$code()
        }
      })
      plot_code <- reactive({
        style_code(plot_with_data_steps(ggplot_rv$call, data_updates(), filters()))
      })

      observeEvent(input$insert_code, {
        context <- rstudioapi::getSourceEditorContext()
        code <- plot_code()
        if (input$insert_code == 1) {
          libraries <- "library(ggplot2)"
          if (length(data_updates()) || !is.null(filters())) {
            libraries <- c("library(dplyr)", libraries)
          }
          code <- paste(c(libraries, "", code), collapse = "\n")
        }
        rstudioapi::insertText(text = paste0("\n", code, "\n"), id = context$id)
      })

      output$code <- renderUI({
        HTML(downlit::highlight(plot_code(), pre_class = "esquisse-code", code = TRUE, classes = downlit::classes_pandoc()))
      })

    }
  )
}

# Datamods returns update steps without a data source and filter pipelines that
# start with the data source. Only the filter steps should follow the updates.
plot_with_data_steps <- function(plot_call, updates, filters = NULL) {
  if (is.null(plot_call) || (!length(updates) && is.null(filters))) {
    return(plot_call)
  }
  if (rlang::is_call(plot_call, "+")) {
    plot_call[[2L]] <- plot_with_data_steps(plot_call[[2L]], updates, filters)
    return(plot_call)
  }
  steps <- c(unlist(lapply(updates, data_pipe_steps), recursive = FALSE), data_pipe_steps(filters)[-1L])
  Reduce(function(data, step) expr(!!data %>% !!step), c(steps, list(expr(ggplot()))), init = plot_call[[2L]])
}

data_pipe_steps <- function(code) {
  if (rlang::is_call(code, "%>%")) {
    c(data_pipe_steps(code[[2L]]), list(code[[3L]]))
  } else {
    list(code)
  }
}


