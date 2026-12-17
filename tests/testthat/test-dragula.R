test_that("dragulaInput retains preselected choices when copying from the source", {
  skip_if(utils::packageVersion("htmltools") < "0.5.2")

  make_input <- function(...) {
    dragulaInput(
      inputId = "dad",
      sourceLabel = "Source",
      targetsLabels = c("First", "Second"),
      choices = c("Jan", "Feb"),
      selected = list(First = "Jan"),
      ...
    )
  }

  source_values <- function(input) {
    choices <- htmltools::tagQuery(input)$find("#dad-source .label-dragula")$selectedTags()
    vapply(choices, function(choice) choice$attribs[["data-value"]], character(1), USE.NAMES = FALSE)
  }

  expect_identical(source_values(make_input()), "Feb")
  expect_identical(source_values(make_input(copySource = FALSE)), "Feb")
  expect_identical(source_values(make_input(copySource = TRUE)), c("Jan", "Feb"))
  expect_identical(source_values(make_input(replace = TRUE)), c("Jan", "Feb"))
})
