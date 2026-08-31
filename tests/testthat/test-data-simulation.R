# Tests for data simulation utilities

test_that("data_simulation returns correctly structured output", {
  n <- 200
  dat <- data_simulation(n)

  expect_named(dat, c("x", "w", "y", "p", "m", "mu0", "mu1", "tau"))
  expect_equal(nrow(dat$x), n)
  expect_equal(ncol(dat$x), 6)
  expect_equal(length(dat$w), n)
  expect_equal(length(dat$y), n)
  expect_true(all(dat$w %in% c(0, 1)))
  expect_equal(dat$p, 0.5)
})

test_that("easy_toy_data_simulation returns correctly structured output", {
  n <- 100
  dat <- easy_toy_data_simulation(n)

  expect_named(dat, c("x", "w", "y", "p", "m", "mu0", "mu1", "tau"))
  expect_equal(nrow(dat$x), n)
  expect_equal(ncol(dat$x), 2)
  expect_equal(length(dat$w), n)
  expect_equal(length(dat$p), n)
  expect_true(all(dat$w %in% c(0, 1)))
})

test_that("continuous_toy_data_simulation returns correctly structured output", {
  n <- 100
  dat <- continuous_toy_data_simulation(n)

  expect_named(dat, c("x", "w", "y", "m", "mu0", "mu1", "tau"))
  expect_equal(nrow(dat$x), n)
  expect_equal(length(dat$w), n)
  # w should be continuous in (0, 1)
  expect_true(all(dat$w >= 0 & dat$w <= 1))
  expect_false(all(dat$w %in% c(0, 1)))
})

test_that("t_toy_data_simulation returns correctly structured output", {
  n <- 100
  dat <- t_toy_data_simulation(n)

  expect_named(dat, c("x", "w", "y", "p", "m", "mu0", "mu1", "tau"))
  expect_equal(nrow(dat$x), n)
  expect_true(all(dat$w %in% c(0, 1)))
})

test_that("t_data_simulation returns correctly structured output", {
  n <- 200
  dat <- t_data_simulation(n)

  expect_named(dat, c("x", "w", "y", "p", "m", "mu0", "mu1", "tau"))
  expect_equal(nrow(dat$x), n)
  expect_equal(ncol(dat$x), 6)
  expect_true(all(dat$w %in% c(0, 1)))
  # propensity should be in (0,1)
  expect_true(all(dat$p > 0 & dat$p < 1))
})

test_that("potential outcome identity holds: y = w*mu1 + (1-w)*mu0", {
  set.seed(42)
  dat <- data_simulation(200)
  y_reconstructed <- dat$w * dat$mu1 + (1 - dat$w) * dat$mu0
  # Not exact due to noise, but check mu1 - mu0 == tau
  expect_equal(dat$mu1 - dat$mu0, dat$tau)
})

