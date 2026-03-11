test_that("exact_ni_power returns valid probability for small samples", {
  result <- exact_ni_power(
    n1 = 7, n2 = 7,
    p1_true = 0.99, p2_true = 0.75,
    delta0 = -0.10, alpha = 0.025
  )
  expect_true(is.numeric(result))
  expect_true(result >= 0 && result <= 1)
})

test_that("exact_ni_power returns valid probability for n = 10", {
  result <- exact_ni_power(
    n1 = 10, n2 = 10,
    p1_true = 0.99, p2_true = 0.75,
    delta0 = -0.10, alpha = 0.025
  )
  expect_true(result >= 0 && result <= 1)
})

test_that("power increases with sample size", {
  pow_20 <- exact_ni_power(
    n1 = 20, n2 = 20,
    p1_true = 0.99, p2_true = 0.75,
    delta0 = -0.10, alpha = 0.025
  )
  pow_100 <- exact_ni_power(
    n1 = 100, n2 = 100,
    p1_true = 0.99, p2_true = 0.75,
    delta0 = -0.10, alpha = 0.025
  )
  expect_true(pow_100 > pow_20)
})

test_that("power is near 1 for very large effect / large n", {
  result <- exact_ni_power(
    n1 = 100, n2 = 100,
    p1_true = 0.99, p2_true = 0.75,
    delta0 = -0.10, alpha = 0.025
  )
  expect_true(result > 0.9)
})

test_that("input validation works", {
  expect_error(exact_ni_power(0, 10, 0.9, 0.7, -0.1), "positive integer")
  expect_error(exact_ni_power(10, 10, 0, 0.7, -0.1), "\\(0, 1\\)")
  expect_error(exact_ni_power(10, 10, 1, 0.7, -0.1), "\\(0, 1\\)")
  expect_error(exact_ni_power(10, 10, 0.9, 0.7, -0.1, alpha = 0), "\\(0, 1\\)")
  expect_error(exact_ni_power(10, 10, 0.9, 0.7, -0.1, alpha = 1), "\\(0, 1\\)")
})
