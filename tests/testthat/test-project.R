new_project <- function() {
  d <- tempfile(); dir.create(d)
  p <- ns$Project$new(d)
  p$blocks <- ns$parse_rmd(ns$new_rmd("t", "results", "samples.csv"))
  p$save(); p
}
map <- list(x = "umap_1", y = "umap_2", by = "population_label", colours = list(A = "#000000"))
test_that("a hand-edited chunk becomes a code step and can go back", {
  p <- new_project()
  id <- p$add_step("map", "All cells", map)
  expect_equal(id, "all-cells")
  expect_false(p$is_code_step(id))
  own <- p$code(id)
  p$set_step_code(id, "1 + 1")
  expect_true(p$is_code_step(id))
  q <- ns$Project$new(p$dir)                       # also after opening it again
  expect_true(q$is_code_step(id))
  q$back_to_controls(id)
  expect_false(q$is_code_step(id))
  expect_equal(q$code(id), own)
})
test_that("undo and redo go through the saved steps", {
  p <- new_project()
  a <- read_text0 <- ns$read_text(p$file)
  id <- p$add_step("map", "m", map)
  b <- ns$read_text(p$file)
  p$undo(); expect_identical(ns$read_text(p$file), a)
  p$undo(1L); expect_identical(ns$read_text(p$file), b)
  expect_false(p$undo(1L))
  p$undo(); p$add_step("map", "other", map)
  expect_false(p$can(1L))
})
test_that("fast changes of one control are one step back", {
  p <- new_project(); id <- p$add_step("map", "m", map); b <- ns$read_text(p$file)
  for (t in c("a", "ab", "abc")) p$update_step(id, c(map, style.title = t), key = "title")
  p$undo(); expect_identical(ns$read_text(p$file), b)
})
test_that("a file changed by another program is not overwritten", {
  p <- new_project()
  cat("\nmore text\n", file = p$file, append = TRUE)
  expect_true(p$changed_on_disk())
  expect_error(p$add_step("map", "m", map), class = "cy_conflict")
  expect_match(ns$read_text(p$file), "more text")
})
test_that("without session.json every chunk opens as code", {
  p <- new_project(); id <- p$add_step("map", "m", map)
  unlink(file.path(p$dir, ".cyravenui"), recursive = TRUE)
  expect_true(ns$Project$new(p$dir)$is_code_step(id))
})
