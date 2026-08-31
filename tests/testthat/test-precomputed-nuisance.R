# Tests that learners correctly accept pre-computed nuisance estimates.

xgb_fast <- list(ntrees_max = 10, num_search_rounds = 1,
                  early_stopping_rounds = 2, print_every_n = 100)

test_that("rboost accepts pre-computed p_hat and m_hat", {
  set.seed(5)
  dat <- easy_toy_data_simulation(60)
  x <- dat$x; w <- dat$w; y <- dat$y

  # Use true propensity and a simple m_hat
  p_hat <- dat$p
  m_hat <- rep(mean(y), length(y))

  fit <- do.call(rboost, c(list(x, w, y, p_hat = p_hat, m_hat = m_hat), xgb_fast))
  pred <- predict(fit)

  expect_null(fit$w_fit)
  expect_null(fit$y_fit)
  expect_equal(fit$p_hat, p_hat)
  expect_equal(fit$m_hat, m_hat)
  expect_true(is.numeric(pred))
  expect_equal(length(pred), length(y))
})

test_that("uboost accepts pre-computed p_hat and m_hat", {
  set.seed(6)
  dat <- easy_toy_data_simulation(60)
  x <- dat$x; w <- dat$w; y <- dat$y

  p_hat <- dat$p
  m_hat <- rep(mean(y), length(y))

  fit <- do.call(uboost, c(list(x, w, y, p_hat = p_hat, m_hat = m_hat), xgb_fast))
  pred <- predict(fit)

  expect_null(fit$w_fit)
  expect_null(fit$y_fit)
  expect_true(is.numeric(pred))
  expect_equal(length(pred), length(y))
})

test_that("rlasso accepts pre-computed p_hat and m_hat", {
  set.seed(7)
  dat <- easy_toy_data_simulation(80)
  x <- dat$x; w <- dat$w; y <- dat$y

  p_hat <- dat$p
  m_hat <- rep(mean(y), length(y))

  fit <- rlasso(x, w, y, p_hat = p_hat, m_hat = m_hat)
  pred <- predict(fit)

  expect_null(fit$w_fit)
  expect_null(fit$y_fit)
  expect_equal(as.numeric(fit$p_hat), as.numeric(p_hat))
  expect_true(is.numeric(pred))
  expect_equal(length(pred), length(y))
})

test_that("xboost accepts pre-computed mu0_hat, mu1_hat, and p_hat", {
  set.seed(8)
  dat <- easy_toy_data_simulation(80)
  x <- dat$x; w <- dat$w; y <- dat$y

  mu0_hat <- dat$mu0
  mu1_hat <- dat$mu1
  p_hat   <- dat$p

  fit <- do.call(xboost, c(
    list(x, w, y, mu0_hat = mu0_hat, mu1_hat = mu1_hat, p_hat = p_hat),
    xgb_fast
  ))
  pred <- predict(fit)

  expect_null(fit$t_0_fit)
  expect_null(fit$t_1_fit)
  expect_null(fit$w_fit)
  expect_true(is.numeric(pred))
  expect_equal(length(pred), length(y))
})

