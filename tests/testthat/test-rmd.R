files <- list(
  plain = rmd("---", "title: x", "params:", "  results: \"r\"", "---", "", "text", "```{r setup, include=FALSE}", "library(stats)", "```", "", "end"),
  no_yaml = rmd("# Title", "", "```{r}", "1", "```", "```{r}", "2", "```"),
  windows = gsub("\n", "\r\n", rmd("---", "title: x", "---", "```{r a}", "x <- 1", "```", "", "b"), fixed = TRUE),
  no_last_newline = "text\n```{r a}\n1\n```",
  nested = rmd("````markdown", "```{r not-a-chunk}", "1", "```", "````", "~~~", "```{r nor-this}", "~~~", "```{r real}", "2", "```"),
  other = rmd("```{python p, echo=FALSE}", "x = 1", "```", "```r", "plain", "```", "``` {r spaced , fig.width = 5}", "3", "```"),
  unicode = rmd("---", "title: \"B-Zellen \u00b5L\"", "---", "```{r z\u00e4hlen}", "x <- \"\u00b5\"", "```"),
  empty_chunk = rmd("```{r e}", "```"), unclosed = "```{r u}\n1\n", empty = "", hash = rmd("```{r}", "#| label: from-hash", "#| fig-width: 4", "1", "```"))

test_that("a file is written back unchanged", {
  for (n in names(files)) expect_identical(ns$format_rmd(ns$parse_rmd(files[[n]])), files[[n]], info = n)
})
test_that("chunks are found, and examples inside longer fences are not", {
  expect_equal(ns$chunk_ids(ns$parse_rmd(files$nested)), "real")
  expect_equal(ns$chunk_ids(ns$parse_rmd(files$no_yaml)), c("unnamed", "unnamed-1"))
  expect_equal(ns$chunk_ids(ns$parse_rmd(files$hash)), "from-hash")
  b <- ns$parse_rmd(files$other)
  expect_equal(ns$chunk_ids(b), c("p", "spaced"))
  expect_equal(b[[ns$find_chunk(b, "spaced")]]$options$fig.width, 5)
})
test_that("changing one chunk changes no other byte", {
  for (n in c("plain", "windows")) {
    b <- ns$parse_rmd(files[[n]]); id <- ns$chunk_ids(b)[1]
    old <- ns$code_of(b[[ns$find_chunk(b, id)]])
    out <- ns$format_rmd(ns$set_code(b, id, "y <- 2\nz"))
    eol <- if (n == "windows") "\r\n" else "\n"
    expect_identical(out, sub(paste0(old, eol), paste0("y <- 2", eol, "z", eol), files[[n]], fixed = TRUE))
    expect_identical(ns$format_rmd(ns$set_code(ns$parse_rmd(out), id, old)), files[[n]])
  }
})
test_that("adding and removing a chunk gives the file back", {
  b <- ns$parse_rmd(ns$new_rmd("t", "results", "samples.csv"))
  for (after in list(NULL, "setup"))
    expect_identical(ns$format_rmd(ns$remove_chunk(ns$add_chunk(b, "new", "1 + 1", list(fig.width = 5), after), "new")), ns$format_rmd(b))
  b <- ns$add_chunk(b, "new", "1 + 1")
  expect_equal(ns$chunk_ids(b), c("setup", "new", "versions"))
  expect_equal(ns$rmd_params(b)$results, "results")
})
test_that("later chunks that use a changed variable are found", {
  b <- ns$parse_rmd(rmd("```{r a}", "x <- 1", "```", "```{r b}", "y <- x", "```", "```{r c}", "z <- 3", "```", "```{r d}", "y + 1", "```"))
  expect_equal(ns$dependents(b, "a"), c("b", "d"))
  expect_equal(ns$dependents(b, "c"), character())
  expect_equal(ns$requirements(b, "d"), c("a", "b"))
})
