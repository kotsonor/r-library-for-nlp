library(tm)

test_that(
  "create_corpus() runs without errors and warnings", {
    data <- c("This is a sample document.", "Another document for testing.")
    expect_no_warning(create_corpus(data))
    expect_no_error(create_corpus(data))
  }
)

test_that(
  "create_corpus() handles empty input", {
    data <- character(0)
    expect_no_error(create_corpus(data))
  }
)

test_that(
  "create_corpus() processes text correctly", {
    data <- c("This is a Sample Document.", "Another Document for Testing.")
    corpus <- create_corpus(data)
    expected <- Corpus(VectorSource(c(" sample document", "another document testing")))
    expect_equal(as.character(corpus), as.character(expected))
  }
)

test_that(
  "create_corpus() throws an error with non-text input", {
    data <- 1:10
    expect_error(create_corpus(data))
  }
)

test_that(
  "create_corpus() handles HTML tags", {
    data <- c("<i>This is a Sample Document.</i>", "<sub>Another Document for Testing.</sub>")
    corpus <- create_corpus(data)
    expected <- Corpus(VectorSource(c(" sample document", "another document testing")))
    expect_equal(as.character(corpus), as.character(expected))
  }
)
