source(here::here("R", "coefficient_stability.R"))

test_that("positive mass combines POS variants after sign filtering", {
  beta <- c(left_nn = 2, left_vb = 1, left_jj = -3, right_nn = 1, other_nn = 0)
  expect_equal(coefficient_mass(beta), c(left = .75, right = .25))
  expect_equal(coefficient_mass(beta, FALSE), c(left_nn = .5, left_vb = .25, right_nn = .25))
  expect_equal(coefficient_mass(beta[1]), c(left = 1))
  expect_error(coefficient_mass(-abs(beta)))
  expect_error(coefficient_mass(c(a = 2, a = 1)))
})

test_that("divergence uses the full union and ignores zero mass", {
  a <- c(x = .75, y = .25)
  b <- c(z = .75, w = .25)
  expect_equal(coefficient_entropy(c(.5, .5, 0)), 1)
  expect_equal(coefficient_agreement(a, a, 2),
               data.frame(shared = 2L, rho = 1, cosine = 1, js_bits = 0))
  expect_equal(coefficient_agreement(a, b, 2)$js_bits, 1)
  expect_equal(coefficient_agreement(a, b, 2)$cosine, 0)
  d <- c(x = .75, z = .25)
  expect_equal(coefficient_agreement(a, d, 2), coefficient_agreement(d, a, 2))
  expect_equal(coefficient_agreement(a, d, 2)$js_bits, .25)
  expect_equal(coefficient_agreement(a, d, 2)$shared, 1L)
  expect_error(coefficient_agreement(a, b, 3))
})
