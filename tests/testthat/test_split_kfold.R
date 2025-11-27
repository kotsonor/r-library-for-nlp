test_that("kfold() works with a vector input", {
  x <- 1:10
  folds <- kfold(x, n_splits = 3)
  
  expect_length(folds, 3) 
  expect_true(all(sapply(folds, function(f) all(c(f$test, f$train) %in% x)))) 
  expect_true(all(sapply(folds, function(f) length(intersect(f$test, f$train)) == 0))) 
})

test_that("kfold() works with a matrix input", {
  x <- matrix(1:12, nrow = 4, ncol = 3)
  folds <- kfold(x, n_splits = 2)
  
  expect_length(folds, 2) 
  n_samples <- nrow(x)
  expect_true(all(sapply(folds, function(f) {
    all(f$test %in% seq_len(n_samples)) && all(f$train %in% seq_len(n_samples))
  }))) 
})

test_that("kfold() works with n_splits equal to number of samples", {
  x <- 1:5
  folds <- kfold(x, n_splits = 5)
  
  expect_length(folds, 5)
  expect_true(all(sapply(folds, function(f) length(f$test) == 1))) 
  expect_true(all(sapply(folds, function(f) length(f$train) == 4))) 
})

test_that("kfold() throws an error for invalid inputs", {
  expect_error(kfold(1:5, n_splits = 0), "n_splits must be greater than 1")
})

test_that("kfold() splits data approximately equally", {
  x <- 1:20
  folds <- kfold(x, n_splits = 4)
  
  fold_sizes <- sapply(folds, function(f) length(f$test))
  expect_true(max(fold_sizes) - min(fold_sizes) <= 1) 
})


test_that("kfold() checks if n_splits is a single integer", {
  x <- 1:10
  expect_error(kfold(x, n_splits = 2.5), "n_splits must be a single integer")
  expect_error(kfold(x, n_splits = "3"), "n_splits must be a single integer")
  expect_error(kfold(x, n_splits = TRUE), "n_splits must be a single integer")
  expect_error(kfold(x, n_splits = rnorm(10)), "n_splits must be a single integer")
})

test_that("kfold() handles empty input explicitly", {
  expect_error(kfold(numeric(0), n_splits = 3), "x must contain at least one sample.")
  expect_error(kfold(matrix(numeric(0), nrow = 0, ncol = 0), n_splits = 3), "x must contain at least one sample.")
  expect_error(kfold(data.frame(), n_splits = 3), "x must contain at least one sample.")
})



