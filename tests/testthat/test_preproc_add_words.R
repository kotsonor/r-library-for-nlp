test_that("add_words() adds new words to the vector", {
  words <- c("apple", "banana", "cherry")
  add <- c("date", "elderberry")
  expect_equal(add_words(words, add), c(words, add))
})

test_that("add_words() returns the vector unchanged if no new elements are added", {
  words <- c("apple", "banana", "cherry")
  add <- c("apple", "banana")
  expect_equal(add_words(words, add), words)
})

test_that("add_words() returns the vector unchanged when 'add' is empty", {
  words <- c("apple", "banana", "cherry")
  add <- character(0)
  expect_equal(add_words(words, add), words)
})

test_that("add_words() works correctly with empty vectors", {
  words <- character(0)
  add <- character(0)
  expect_equal(add_words(words, add), character(0))
})

test_that("add_words() returns correct results when 'words' is empty and 'add' has elements", {
  words <- character(0)
  add <- c("date", "elderberry")
  expect_equal(add_words(words, add), add)
})

test_that("add_words() throws an error if 'words' is not a character vector", {
  words <- 1:3
  add <- c("apple")
  expect_error(add_words(words, add), "must be character vectors")
})

test_that("add_words() throws an error if 'add' is not a character vector", {
  words <- c("apple", "banana")
  add <- 1:3
  expect_error(add_words(words, add), "must be character vectors")
})
