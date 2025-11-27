test_that(
  "compute_precision() works correctly", {
    # 3tp, 1fp
    y_pred <- c(0, 1, 1, 0, 1, 1)
    y_true <- c(1, 1, 0, 0, 1, 1)
    expect_equal(compute_precision(y_pred, y_true), 3/4)
    
    # 2tp, 0fp
    y_pred <- c(1, 1, 0, 0)
    y_true <- c(1, 1, 0, 0)
    expect_equal(compute_precision(y_pred, y_true), 1)
    
    # 0tp, 3fp
    y_pred <- c(1, 1, 1)
    y_true <- c(0, 0, 0)
    expect_equal(compute_precision(y_pred, y_true), 0)
    
    # 0tp, 0fp, 0/0 gives NaN
    y_pred <- c(0, 0, 0)
    y_true <- c(1, 0, 1)
    expect_equal(compute_precision(y_pred, y_true), 0)
  }
)

test_that(
  "compute_precision() error catching", {
    # different lengths
    y_pred <- c(1, 0)
    y_true <- c(1, 0, 1)
    expect_error(compute_precision(y_pred, y_true))
    
    # wrong class
    y_pred <- c("a", "b", "c")
    y_true <- c(1, 0, 1)
    expect_error(compute_precision(y_pred, y_true))
  }
)