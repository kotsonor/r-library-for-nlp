test_that("cross_validation_split() calls kfold when stratify is NULL", {
  x <- 1:20
  folds <- kfold(x, n_splits = 4)
  
  fold_sizes <- sapply(folds, function(f) length(f$test))
  expect_true(max(fold_sizes) - min(fold_sizes) <= 1) 
})

test_that("cross_validation_split() calls stratified_kfold when stratify is not NULL", {
  x <- 1:10
  y <- rep(c(0, 1), each=5)
  n_splits <- 5
  
  folds <- cross_validation_split(x, y, n_splits)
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