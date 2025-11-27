test_that("stratified_kfold() returns the correct number of folds", {
  x <- matrix(rnorm(100), nrow = 10)
  y <- factor(c("A", "A", "B", "B", "C", "C", "A", "B", "C", "A"))
  n_splits <- 3
  
  folds <- stratified_kfold(x, y, n_splits)
  
  expect_length(folds, n_splits)
})

test_that("stratified_kfold() preserves class distribution in each fold", {
  x <- 1:10
  y <- rep(c(0, 1), each=5)
  n_splits <- 5

  folds <- stratified_kfold(x, y, n_splits)
  overall_proportions <- unname(prop.table(table(y)))

  for (fold in folds) {
    test_y <- y[fold$test]
    train_y <- y[fold$train]
    # Test and train sets should not overlap
    expect_false(any(fold$test %in% fold$train))

    test_proportions <- unname(prop.table(table(test_y)))
    train_proportions <- unname(prop.table(table(train_y)))

    # Expect proportions to match overall proportions
    expect_equal(test_proportions, overall_proportions, tolerance = 0.1)
    expect_equal(train_proportions, overall_proportions, tolerance = 0.1)
  }
})

test_that("stratified_kfold() handles binary numeric y correctly", {
  x <- matrix(rnorm(100), nrow = 10)
  y <- c(0, 1, 1, 0, 0, 1, 1, 0, 1, 0)
  n_splits <- 2

  folds <- stratified_kfold(x, y, n_splits)
  overall_proportions <- unname(prop.table(table(y)))

  for (fold in folds) {
    test_y <- y[fold$test]
    train_y <- y[fold$train]

    
    expect_false(any(fold$test %in% fold$train))

    test_proportions <- unname(prop.table(table(test_y)))
    train_proportions <- unname(prop.table(table(train_y)))


    expect_equal(test_proportions, overall_proportions, tolerance = 0.1)
    expect_equal(train_proportions, overall_proportions, tolerance = 0.1)
  }
})

test_that("stratified_kfold() throws error for mismatched x and y lengths", {
  x <- matrix(rnorm(100), nrow = 10)
  y <- c("A", "B", "C")
  
  expect_error(stratified_kfold(x, y, n_splits = 2),
               "The length of y must be equal to the number of samples in x.")
})

test_that("stratified_kfold() warns when length(which(y==class)) < n_splits", {
  x <- 1:11 
  y <- c(rep(c(0,1), each=5), 2)

  expect_warning(stratified_kfold(x, y, n_splits = 5))
                 
})

test_that("stratified_kfold() warns when there are more than 20 unique classes", {
  y <- rep(1:21, each=6)
  expect_warning(stratified_kfold(y, y, n_splits = 5))
})



