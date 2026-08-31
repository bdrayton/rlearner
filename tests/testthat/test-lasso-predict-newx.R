# Tests for predict() with new data (newx) for all lasso learners.

make_split_lasso <- function(n = 80, p = 5, seed = 11) {
  set.seed(seed)
  dat <- easy_toy_data_simulation(n)
  idx_train <- seq_len(round(n * 2 / 3))
  list(
    x_train = dat$x[idx_train, ],
    w_train = dat$w[idx_train],
    y_train = dat$y[idx_train],
    x_test  = dat$x[-idx_train, ],
    n_test  = n - length(idx_train)
  )
}

test_that("predict.rlasso with newx returns correct length", {
  d <- make_split_lasso()
  fit  <- rlasso(d$x_train, d$w_train, d$y_train)
  pred <- predict(fit, newx = d$x_test)
  expect_true(is.numeric(pred))
  expect_equal(length(pred), d$n_test)
})

test_that("predict.rlasso (rs=TRUE) with newx returns correct length", {
  d <- make_split_lasso()
  fit  <- rlasso(d$x_train, d$w_train, d$y_train, rs = TRUE)
  pred <- predict(fit, newx = d$x_test)
  expect_true(is.numeric(pred))
  expect_equal(length(pred), d$n_test)
})

test_that("predict.slasso with newx returns correct length", {
  d <- make_split_lasso()
  fit  <- slasso(d$x_train, d$w_train, d$y_train)
  pred <- predict(fit, newx = d$x_test)
  expect_true(is.numeric(pred))
  expect_equal(length(pred), d$n_test)
})

test_that("predict.tlasso with newx returns correct length", {
  d <- make_split_lasso()
  fit  <- tlasso(d$x_train, d$w_train, d$y_train)
  pred <- predict(fit, newx = d$x_test)
  expect_true(is.numeric(pred))
  expect_equal(length(pred), d$n_test)
})

test_that("predict.ulasso with newx returns correct length", {
  d <- make_split_lasso()
  fit  <- ulasso(d$x_train, d$w_train, d$y_train)
  pred <- predict(fit, newx = d$x_test)
  expect_true(is.numeric(pred))
  expect_equal(length(pred), d$n_test)
})

test_that("predict.xlasso with newx returns correct length", {
  d <- make_split_lasso()
  fit  <- xlasso(d$x_train, d$w_train, d$y_train)
  pred <- predict(fit, newx = d$x_test)
  expect_true(is.numeric(pred))
  expect_equal(length(pred), d$n_test)
})

test_that("lasso predict with continuous treatment returns correct length", {
  set.seed(13)
  dat <- continuous_toy_data_simulation(80)
  idx_train <- 1:54
  x_train <- dat$x[idx_train, ]
  w_train <- dat$w[idx_train]
  y_train <- dat$y[idx_train]
  x_test  <- dat$x[-idx_train, ]
  n_test  <- 80 - 54

  r_fit <- rlasso(x_train, w_train, y_train, rs = FALSE)
  s_fit <- slasso(x_train, w_train, y_train)

  expect_equal(length(predict(r_fit, newx = x_test)), n_test)
  expect_equal(length(predict(s_fit, newx = x_test)), n_test)
})

