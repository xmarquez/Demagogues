# hathiTools is only stood in for here: these tests never call Bookworm or HTRC.
source(here::here("R", "workset_functions.R"))
hits <- function(...) tibble::tibble(htid = c(...), title = "Title", url = "url")

test_that("a failed Bookworm query stops instead of returning an empty workset", {
  local_mocked_bindings(query_bookworm = function(...) stop("Error. Status code: 500"), .package = "hathiTools")
  expect_error(workset_builder_resilient("democracy", 1830:1839, method = "bookworm"),
               "Bookworm query failed for term `democracy` \\(1830-1839\\).*500")
})

test_that("one failed term stops a search for several", {
  local_mocked_bindings(query_bookworm = function(word, ...) if (word == "liberty") stop("down") else hits("a", "b"),
                        .package = "hathiTools")
  for (join in c("OR", "AND")) {
    expect_error(bookworm_workset_builder(c("democracy", "liberty"), 1830:1839, token_join = join), "`liberty`")
  }
})

test_that("auto stops when both services fail", {
  local_mocked_bindings(workset_builder = function(...) stop("503"), query_bookworm = function(...) stop("500"),
                        .package = "hathiTools")
  expect_error(suppressWarnings(workset_builder_resilient("democracy", 1830:1839, method = "auto")), "Bookworm query failed")
})

test_that("successful queries still work, including one that finds nothing", {
  local_mocked_bindings(query_bookworm = function(word, ...) switch(word, democracy = hits("a", "b"), liberty = hits("b", "c"), hits("a")[0, ]),
                        .package = "hathiTools")
  words <- c("democracy", "liberty")
  expect_setequal(bookworm_workset_builder(words, 1830:1839, token_join = "OR")$htid, c("a", "b", "c"))
  expect_equal(bookworm_workset_builder(words, 1830:1839, token_join = "AND")$htid, "b")
  expect_equal(nrow(bookworm_workset_builder("rareword", 1830:1839)), 0L)
})
