test_that("validate_shuffle_split works correctly", {
  expect_silent(validate_shuffle_split(x = seq_len(10), test_size = 0.2, n_splits = 5, random_state = 42))
  expect_silent(validate_shuffle_split(x = matrix(1:20, nrow = 10), test_size = 0.3, n_splits = 3, random_state = NULL))
  
  expect_error(validate_shuffle_split(x = NULL, test_size = 0.2, n_splits = 5, random_state = 42), 
               "`x` must be a vector, matrix, or data frame.")
  
  expect_error(validate_shuffle_split(x = seq_len(10), test_size = -0.1, n_splits = 5, random_state = 42), 
               "`test_size` must be a single numeric value between 0 and 1.")
  
  expect_error(validate_shuffle_split(x = seq_len(10), test_size = 1.5, n_splits = 5, random_state = 42), 
               "`test_size` must be a single numeric value between 0 and 1.")
  
  expect_error(validate_shuffle_split(x = seq_len(10), test_size = 0.2, n_splits = 0, random_state = 42), 
               "`n_splits` must be a single positive integer.")
  
  expect_error(validate_shuffle_split(x = seq_len(10), test_size = 0.2, n_splits = 3.5, random_state = 42), 
               "`n_splits` must be a single positive integer.")
  
  expect_error(validate_shuffle_split(x = seq_len(10), test_size = 0.2, n_splits = 5, random_state = "seed"), 
               "`random_state` must be NULL or a single integer.")
})

test_that("shuffle_split generates correct splits", {
  splits <- shuffle_split(x = seq_len(10), test_size = 0.2, n_splits = 5, random_state = 42)
  expect_equal(length(splits), 5)
  lapply(splits, function(split) {
    expect_true("train" %in% names(split))
    expect_true("test" %in% names(split))
  })
  lapply(splits, function(split) {
    expect_length(intersect(split$train, split$test), 0)
  })
  splits2 <- shuffle_split(x = seq_len(10), test_size = 0.2, n_splits = 5, random_state = 42)
  expect_equal(splits, splits2)
})

test_that("shuffle_split handles edge cases correctly", {
  splits <- shuffle_split(x = seq_len(3), test_size = 0.5, n_splits = 2, random_state = 42)
  expect_equal(length(splits), 2)
  lapply(splits, function(split) {
    expect_true(length(split$test) >= 1)
    expect_true(length(split$train) >= 1)
  })
  splits_no_seed <- shuffle_split(x = seq_len(10), test_size = 0.2, n_splits = 5)
  splits_no_seed2 <- shuffle_split(x = seq_len(10), test_size = 0.2, n_splits = 5)
  expect_false(identical(splits_no_seed, splits_no_seed2))
})
