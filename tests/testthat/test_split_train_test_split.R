test_that("train_test_split() requires either train_size or test_size to be provided", {
  expect_error(train_test_split(x = c(1, 2, 3), y = c(4, 5, 6)), "Either `train_size` or `test_size` must be provided.")
})

test_that("`x` must be provided", {
  expect_error(train_test_split(y = c(1, 2, 3), train_size = 0.5))
})

test_that("`y` must be provided", {
  expect_error(train_test_split(x = c(1, 2, 3), train_size = 0.5))
})

test_that("Both `x` and `y` must be provided", {
  expect_error(train_test_split(train_size = 0.5))
})

test_that("train_test_split() validates train_size and test_size range", {
  expect_error(train_test_split(x = c(1, 2, 3), y = c(4, 5, 6), train_size = -0.1), "`train_size` must be numeric and between 0 and 1.")
  expect_error(train_test_split(x = c(1, 2, 3), y = c(4, 5, 6), train_size = 1+10^(-100)), "`train_size` must be numeric and between 0 and 1.")
  expect_error(train_test_split(x = c(1, 2, 3), y = c(4, 5, 6), test_size = 1.5), "`test_size` must be numeric and between 0 and 1.")
  expect_error(train_test_split(x = c(1, 2, 3), y = c(4, 5, 6), test_size = -0.1), "`test_size` must be numeric and between 0 and 1.")
})

test_that("train_test_split() validates train_size and test_size inputs", {
  expect_error(train_test_split(x = c(1, 2, 3), y = c(4, 5, 6), train_size = "error"), "`train_size` must be numeric and between 0 and 1.")
  expect_error(train_test_split(x = c(1, 2, 3), y = c(4, 5, 6), test_size = "error"), "`test_size` must be numeric and between 0 and 1.")
})

test_that("train_test_split() ensures train_size and test_size sum to 1", {
  expect_error(train_test_split(x = c(1, 2, 3), y = c(4, 5, 6), train_size = 0.6, test_size = 0.5), "The sum of `train_size` and `test_size` must equal 1.")
})

test_that("train_test_split() correctly splits data when train_size is provided", {
  result <- train_test_split(x = c(1, 2, 3, 4, 5), y = c("a", "b", "c", "d", "e"), train_size = 0.6)
  expect_length(result$x_train, 3)
  expect_length(result$x_test, 2)
  expect_length(result$y_train, 3)
  expect_length(result$y_test, 2)
})

test_that("train_test_split() correctly splits data when test_size is provided", {
  result <- train_test_split(x = c(1, 2, 3, 4, 5), y = c("a", "b", "c", "d", "e"), test_size = 0.4)
  expect_length(result$x_train, 3)
  expect_length(result$x_test, 2)
  expect_length(result$y_train, 3)
  expect_length(result$y_test, 2)
})

test_that("train_test_split() stratifies data correctly", {
  x <- 1:10
  y <- letters[1:10]
  stratify <- rep(c("A", "B"), each = 5)
  
  result <- train_test_split(x, y, train_size = 0.6, stratify = stratify)
  
  expect_equal(length(unique(stratify[result$x_train])), 2)
  expect_equal(length(unique(stratify[result$x_test])), 2)
  expect_length(result$x_train, 6)
  expect_length(result$x_test, 4)
})


test_that("train_test_split() checks that x has a length greater than 1", {
  expect_error(
    train_test_split(x = c(1), y = c("a"), train_size = 0.5),
    "`x` must have a length greater than 1 to perform splitting."
  )
})

test_that("train_test_split() checks that x and y have the same length", {
  expect_error(
    train_test_split(x = c(1, 2, 3), y = c("a", "b"), train_size = 0.5),
    "`x` and `y` must have the same length."
  )
})

test_that("train_test_split() checks that x, y, and stratify have the same length", {
  expect_error(
    train_test_split(
      x = c(1, 2, 3, 4),
      y = c("a", "b", "c", "d"),
      stratify = c(1, 2, 3),
      train_size = 0.5
    ),
    "`x`, `y`, and `stratify` must have the same length."
  )
})

test_that("train_test_split() works correctly when x, y, and stratify have the same length", {
  result <- train_test_split(
    x = c(1, 2, 3, 4),
    y = c("A", "A", "B", "B"),
    stratify = c("A", "A", "B", "B"),
    train_size = 0.5
  )
  
  expect_length(result$x_train, 2)
  expect_length(result$x_test, 2)
  expect_length(result$y_train, 2)
  expect_length(result$y_test, 2)
  
  train_stratify <- c("A", "B") %in% unique(result$y_train)
  test_stratify <- c("A", "B") %in% unique(result$y_test)
  expect_true(all(train_stratify))
  expect_true(all(test_stratify))
})


