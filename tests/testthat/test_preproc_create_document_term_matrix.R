test_that("create_document_term_matrix() runs without errors", {
  content <- c("This is a sample document.", "Another document for testing.")
  words <- c("sample", "another", "document")
  data_corpus <- create_corpus(content)
  expect_no_error(create_document_term_matrix(data_corpus, words))
})


test_that("create_document_term_matrix() returns correct result", {
  content <- c("This is a sample document.", "Another document for testing.")
  words <- c("sample", "another", "document")
  expected <- data.frame(c(1, 0), c(0, 1), c(1, 1))
  colnames(expected) <- words

  data_corpus <- create_corpus(content)
  result <- create_document_term_matrix(data_corpus, words)
  expect_true(all(names(result) %in% words))
  expect_equal(nrow(result), 2)
  expect_equal(ncol(result), 3)
})


test_that("create_document_term_matrix() returns correct number of rows and columns", {
  data_corpus <- c("This is the first document.", "Second document contains words.", 
                   "Third document for testing.", "Another document here.")
  data_corpus <- create_corpus(data_corpus)
  
  words <- c("document", "words", "testing")
  result <- create_document_term_matrix(data_corpus, words)
  expect_equal(nrow(result), length(data_corpus))
  expect_equal(ncol(result), length(words))
  expect_equal(colnames(result), words) 
})


test_that("create_document_term_matrix() has correct word counts", {
  data_corpus <- c("This is the first document.", "Second document contains words.", 
                   "Third document for testing.", "Another document here.")
  data_corpus <- create_corpus(data_corpus)
  
  words <- c("document", "words", "testing")
  result <- create_document_term_matrix(data_corpus, words)
  expect_equal(result$document, c(1, 1, 1, 1))
  expect_equal(result$words,    c(0, 1, 0, 0))
  expect_equal(result$testing,  c(0, 0, 1, 0))
})


