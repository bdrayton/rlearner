# Tests for predict() with new data (newx) for all boost learners.
# Uses small n and few xgboost rounds for speed.

xgb_fast <- list(ntrees_max = 10, num_search_rounds = 1,
                  early_stopping_rounds = 2, print_every_n = 100)

make_split <- function(n = 60, p = 5, seed = 7) {
  set.seed(seed)
  dat <- easy_toy_data_simulation(n)
  idx_train <- seq_len(n * 2 / 3)
  list(
    x_train = dat$x[idx_train, ],
    w_train = dat$w[idx_train],
    y_train = dat$y[idx_train],
    x_test  = dat$x[-idx_train, ],
    n_test  = n - length(idx_train)
  )
}

test_that("predict.rboost with newx returns correct length", {
  d <- make_split()
  fit  <- do.call(rboost, c(list(d$x_train, d$w_train, d$y_train), xgb_fast))
  pred <- predict(fit, newx = d$x_test)
  expect_true(is.numeric(pred))
  expect_equal(length(pred), d$n_test)
})

test_that("predict.rboost with tau_only=FALSE returns named list", {
  d <- make_split()
  fit  <- do.call(rboost, c(list(d$x_train, d$w_train, d$y_train), xgb_fast))
  pred <- predict(fit, newx = d$x_test, tau_only = FALSE)
  expect_true(is.list(pred))
  expect_named(pred, c("tau", "e", "m", "mu1", "mu0"))
  expect_equal(length(pred$tau), d$n_test)
})

test_that("predict.sboost with newx returns correct length", {
  d <- make_split()
  fit  <- do.call(sboost, c(list(d$x_train, d$w_train, d$y_train), xgb_fast))
  pred <- predict(fit, newx = d$x_test)
  expect_true(is.numeric(pred))
  expect_equal(length(pred), d$n_test)
})

test_that("predict.tboost with newx returns correct length", {
  d <- make_split()
  fit  <- do.call(tboost, c(list(d$x_train, d$w_train, d$y_train), xgb_fast))
  pred <- predict(fit, newx = d$x_test)
  expect_true(is.numeric(pred))
  expect_equal(length(pred), d$n_test)
})

test_that("predict.uboost with newx returns correct length", {
  d <- make_split()
  fit  <- do.call(uboost, c(list(d$x_train, d$w_train, d$y_train), xgb_fast))
  pred <- predict(fit, newx = d$x_test)
  expect_true(is.numeric(pred))
  expect_equal(length(pred), d$n_test)
})

test_that("predict.xboost with newx returns correct length", {
  d <- make_split()
  fit  <- do.call(xboost, c(list(d$x_train, d$w_train, d$y_train), xgb_fast))
  pred <- predict(fit, newx = d$x_test)
  expect_true(is.numeric(pred))
  expect_equal(length(pred), d$n_test)
})

