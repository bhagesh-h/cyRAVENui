nasty <- c("a \"quoted\" \\ name", "50% of `x`", "\u00b5L", "line\nbreak", "it's", "$(x) #{y}")
test_that("names and text are quoted safely", {
  for (x in nasty) expect_identical(eval(parse(text = ns$lit(x))), x)
  v <- stats::setNames(nasty, rev(nasty))
  expect_identical(eval(parse(text = ns$lit(v))), v)
  for (x in nasty) { e <- new.env(); assign(x, 1, e); expect_equal(eval(parse(text = ns$q_name(x)), e), 1) }
  expect_identical(eval(parse(text = ns$lit(c(0.1, NA, 1e-9)))), c(0.1, NA, 1e-9))
})
test_that("style settings with any text give code that parses and applies", {
  s <- list(style.title = nasty[1], style.y = nasty[2], style.size = 14, style.font = "serif", style.legend = "bottom",
            style.grid = "none", style.ymin = 0, style.xangle = "45", style.point_size = 2, style.colour_aes = "colour",
            "colour.4" = "#ff0000", "colour.6" = "#00ff00", "colour.8" = "#0000ff")
  code <- ns$gen_style("p", s)
  expect_identical(code, ns$gen_style("p", s))
  library(ggplot2)
  p <- ggplot(mtcars, aes(wt, mpg, colour = factor(cyl))) + geom_point()
  eval(parse(text = code))
  expect_equal(p$labels$title, nasty[1])
  expect_equal(p$layers[[1]]$aes_params$size, 2)
  expect_no_error(ggplotGrob(p))
})
test_that("style works on a figure of several plots", {
  library(ggplot2); library(patchwork)
  one <- function() ggplot(mtcars, aes(wt, mpg)) + geom_point()
  p <- wrap_plots(one(), one()) + plot_annotation(title = "old", tag_levels = "A")
  s <- list(style.title = "new", style.size = 9, panel.2.y = "second", panel.1.ymax = 30, style.point_alpha = .5, style.letters = FALSE)
  eval(parse(text = ns$gen_style("p", s, TRUE)))
  expect_equal(p$patches$annotation$title, "new")
  expect_equal(p[[2]]$labels$y, "second")
  expect_equal(p[[1]]$layers[[1]]$aes_params$alpha, .5)
  expect_no_error(patchworkGrob(p))
})
