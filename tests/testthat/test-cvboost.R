# Tests for cvboost() as a standalone function

xgb_fast <- list(ntrees_max = 10, num_search_rounds = 1,
                  early_stopping_rounds = 2, print_every_n = 100)

test_that("cvboost returns a cvboost object for regression", {
  set.seed(1)
  n <- 40; p <- 5
  x <- matrix(rnorm(n * p), n, p)
  y <- rnorm(n)

  fit <- do.call(cvboost, c(list(x = x, y = y, objective = "reg:squarederror"), xgb_fast))

  expect_s3_class(fit, "cvboost")
  expect_true(!is.null(fit$xgb_fit))
  expect_true(!is.null(fit$best_nrounds))
})

test_that("cvboost returns a cvboost object for binary classification", {
  set.seed(1)
  n <- 40; p <- 5
  x <- matrix(rnorm(n * p), n, p)
  y <- rbinom(n, 1, 0.5)

  fit <- do.call(cvboost, c(list(x = x, y = y, objective = "binary:logistic"), xgb_fast))

  expect_s3_class(fit, "cvboost")
})

test_that("predict.cvboost with no newx returns training predictions", {
  set.seed(2)
  n <- 40; p <- 5
  x <- matrix(rnorm(n * p), n, p)
  y <- rnorm(n)

  fit <- do.call(cvboost, c(list(x = x, y = y, objective = "reg:squarederror"), xgb_fast))
  pred <- predict(fit)

  expect_true(is.numeric(pred))
  expect_equal(length(pred), n)
})

test_that("predict.cvboost with newx returns predictions of the right length", {
  set.seed(3)
  n <- 40; p <- 5
  x_train <- matrix(rnorm(n * p), n, p)
  y_train  <- rnorm(n)
  x_test   <- matrix(rnorm(20 * p), 20, p)

  fit  <- do.call(cvboost, c(list(x = x_train, y = y_train, objective = "reg:squarederror"), xgb_fast))
  pred <- predict(fit, newx = x_test)

  expect_true(is.numeric(pred))
  expect_equal(length(pred), 20)
})

test_that("cvboost accepts weights", {
  set.seed(4)
  n <- 40; p <- 5
  x <- matrix(rnorm(n * p), n, p)
  y <- rnorm(n)
  w <- runif(n)

  fit <- do.call(cvboost, c(list(x = x, y = y, weights = w, objective = "reg:squarederror"), xgb_fast))

  expect_s3_class(fit, "cvboost")
  pred <- predict(fit)
  expect_equal(length(pred), n)
})

