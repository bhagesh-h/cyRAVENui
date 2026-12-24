wait <- function(w, max = 120) { t <- Sys.time(); while (is.null(r <- w$poll())) { if (as.numeric(Sys.time() - t, units = "secs") > max) stop("too slow"); Sys.sleep(.02) }; r$value }
test_that("a chunk returns output, warnings, errors, tables and the plot", {
  w <- ns$Worker$new(tempdir(), tempdir(), list(results = "r")); on.exit(w$close())
  w$run("a", "x <- 41\nprint(params$results)\nwarning('careful')\nhead(mtcars)\nx + 1"); r <- wait(w)
  expect_equal(r$status, "done"); expect_match(r$output, "\"r\"|42", all = TRUE)
  expect_equal(r$notes, "Warning: careful"); expect_equal(r$tables[[1]]$n, 6)
  w$run("b", "x + 'a'"); expect_equal(wait(w)$status, "failed")
  w$run("c", "x +"); r <- wait(w); expect_match(r$error, "line")
  w$run("d", "library(ggplot2)\np <- ggplot(mtcars, aes(wt, mpg, colour = factor(cyl))) + geom_point() + labs(title = 'T')\np"); r <- wait(w)
  expect_true(file.exists(r$file)); expect_true(all(c("title", "panel", "xlab", "guide-box") %in% r$layout$part))
  expect_equal(r$scales$levels, c("4", "6", "8")); expect_equal(r$points, 32 + 3)
  w$run("e", "plot(1:3)"); expect_true(file.exists(wait(w)$file))
  # stopping keeps the data
  w$run("f", "Sys.sleep(60)"); Sys.sleep(.5); w$stop(); expect_equal(wait(w, 10)$status, "stopped")
  w$run("g", "x"); r <- wait(w); expect_match(r$output, "41")
})
