test_that("delete_words() removes specified words from the vector", {
  words <- c("apple", "banana", "cherry", "date")
  delete <- c("banana", "date")
  expect_equal(delete_words(words, delete), c("apple", "cherry"))
})

test_that("delete_words() returns the vector unchanged if 'delete' is empty", {
  words <- c("apple", "banana", "cherry")
  delete <- character(0)
  expect_equal(delete_words(words, delete), words)
})

test_that("delete_words() returns an empty vector if all words are deleted", {
  words <- c("apple", "banana")
  delete <- c("apple", "banana")
  expect_equal(delete_words(words, delete), character(0))
})

test_that("delete_words() works correctly with empty 'words' vector", {
  words <- character(0)
  delete <- c("apple")
  expect_equal(delete_words(words, delete), character(0))
})

test_that("delete_words() returns the same vector if 'delete' has no matching elements", {
  words <- c("apple", "banana", "cherry")
  delete <- c("date", "elderberry")
  expect_equal(delete_words(words, delete), words)
})

test_that("delete_words() throws an error if 'words' is not a character vector", {
  words <- 1:3
  delete <- c("apple")
  expect_error(delete_words(words, delete), "must be character vectors")
})

test_that("delete_words() throws an error if 'delete' is not a character vector", {
  words <- c("apple", "banana")
  delete <- 1:3
  expect_error(delete_words(words, delete), "must be character vectors")
})
