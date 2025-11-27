test_that(
  "check proper compute_accuracy() value",{
    expect_equal(compute_accuracy(c(0, 1, 0, 0, 1), c(0, 1, 1, 0, 1)), 0.8)
  }
)

test_that(
  "check error catching", {
    expect_error(compute_accuracy(c(1, 0), c(0, 0)))
  }
)
