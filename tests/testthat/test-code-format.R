
test_that("deparse2 puts one layer per line", {
  code <- deparse2(quote(ggplot(mtcars) + aes(x = mpg) + geom_point()))
  expect_identical(code, "ggplot(mtcars) +\n  aes(x = mpg) +\n  geom_point()")
})

test_that("deparse2 and style_code keep strings unchanged", {
  title <- "CA + marge, par region  et   trimestre %>% (un titre assez long)"
  gg_call <- ggcall(
    data = "mtcars",
    mapping = list(x = "mpg", y = "wt"),
    geom = "point",
    labs = list(title = title, x = "a + b")
  )
  expect_identical(rlang::parse_expr(deparse2(gg_call)), gg_call)
  expect_identical(rlang::parse_expr(style_code(gg_call)), gg_call)
  expect_identical(rlang::parse_expr(style_code(deparse2(gg_call))), gg_call)
  gg <- eval(rlang::parse_expr(deparse2(gg_call)))
  expect_identical(gg$labels$title, title)
})

test_that("operators inside arguments are not split", {
  code <- deparse2(quote(ggplot(d) + aes(x = a + b)))
  expect_identical(code, "ggplot(d) +\n  aes(x = a + b)")
})

test_that("deparse2 formats filter code", {
  filter_code <- quote(mtcars %>% filter(cyl == 4, name %in% c("a + b", "c, d")))
  code <- deparse2(filter_code)
  expect_identical(rlang::parse_expr(code), filter_code)
  expect_true(startsWith(code, "mtcars %>%\n  filter("))
})

test_that("style_code wraps long calls and keeps invalid code as is", {
  code <- style_code(quote(ggplot(d) + geom_point(size = 2, colour = "#112446", alpha = 0.5, shape = 21)))
  expect_identical(
    code,
    "ggplot(d) +\n  geom_point(\n    size = 2,\n    colour = \"#112446\",\n    alpha = 0.5,\n    shape = 21\n  )"
  )
  expect_identical(style_code("ggplot(x) + oops("), "ggplot(x) + oops(")
})
