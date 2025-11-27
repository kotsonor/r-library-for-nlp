test_that("find_words() runs without errors", {
  data <- c("some example words", "another example words")
  corpus <- Corpus(VectorSource(data))
  expect_no_error(find_words(corpus, frequency = 1))
})

test_that("find_words() returns correct words", {
  data <- c("some example words", "another example words")
  corpus <- Corpus(VectorSource(data))
  result <- find_words(corpus, frequency = 2)
  expect_true(all(result %in% c("example", "words")))
})

test_that("find_words() returns empty results", {
  data <- c("some example words", "another example words")
  corpus <- Corpus(VectorSource(data))
  result <- find_words(corpus, frequency = 5)
  expect_equal(length(result), 0)
})

test_that("find_words() error catching", {
  data <- c("some example words", "another example words")
  corpus <- Corpus(VectorSource(data))
  expect_error(find_words(1:10, 2))
  expect_error(find_words(corpus, -1))
  expect_error(find_words(corpus, 1:5))
  expect_error(find_words(corpus, c("bad argument")))
})

