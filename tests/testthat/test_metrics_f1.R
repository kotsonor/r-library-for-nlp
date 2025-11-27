test_that(
  "compute_f1_score() works correctly", {
    # 3tp, 1fp, 1fn, 3/4recall, 3/4prec -> 6/(6+1+1) = 6/8 = 3/4 
    # f1 = 2tp / (2tp + fp + fn)
    y_pred <- c(0, 1, 1, 0, 1, 1)
    y_true <- c(1, 1, 0, 0, 1, 1)
    expect_equal(compute_f1_score(y_pred, y_true), 3/4)
    
    # 2tp, 0fp, 0fn, 1recall, 1prec
    y_pred <- c(1, 1, 0, 0)
    y_true <- c(1, 1, 0, 0)
    expect_equal(compute_f1_score(y_pred, y_true), 1)
    
    # 0tp, 3fp, 0recall, 0prec, NaN
    y_pred <- c(1, 1, 1)
    y_true <- c(0, 0, 0)
    expect_equal(compute_f1_score(y_pred, y_true), 0)
  }
)

test_that(
  "compute_f1_score() error catching", {
    # different lengths
    y_pred <- c(1, 0)
    y_true <- c(1, 0, 1)
    expect_error(compute_f1_score(y_pred, y_true))
    
    # wrong class
    y_pred <- c("a", "b", "c")
    y_true <- c(1, 0, 1)
    expect_error(compute_f1_score(y_pred, y_true))
  }
)
