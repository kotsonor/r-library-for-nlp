test_that(
  "Check correct behaviour of get_confusion_matrix()", {
    y_pred <- c(0, 1, 1, 0, 1, 1)
    y_true <- c(1, 1, 0, 0, 1, 1)

    conf_matrix = get_confusion_matrix(y_pred, y_true)

    expect_equal(
      conf_matrix,
      structure(c(1L, 1L, 1L, 3L), dim = c(2L, 2L), dimnames = list(
        Predicted = c("0", "1"), Actual = c("0", "1")), class = "table")
    )
  }
)
